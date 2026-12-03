;;; eml-view.el --- Minimal .eml viewer with UTF-8 support and attachment metadata -*- lexical-binding: t; -*-

(require 'mail-parse)
(require 'shr)
(require 'button)

(defgroup eml-view nil
  "Simple .eml viewer."
  :group 'mail)

(defcustom eml-view-kill-original-buffer t
  "If non-nil, kill original visiting buffer (when unmodified) after creating view."
  :type 'boolean
  :group 'eml-view)

(defcustom eml-view-debug-attachments nil
  "When non-nil, print base64 content to *Messages* before decoding attachments."
  :type 'boolean
  :group 'eml-view)

(defvar-local eml-view--source-buffer nil)
(defvar-local eml-view--raw-mode nil)
(defvar-local eml-view--attachments nil)
(defvar-local eml-view--boundary nil)

;; Extract headers safely
(defun eml-view--header (field buf)
  "Get FIELD header from BUF safely."
  (with-current-buffer buf
    (goto-char (point-min))
    (condition-case nil
        (let ((val (mail-fetch-field field)))
          (and val (string-trim val)))
      (error nil))))

;; Extract top-level boundary marker
(defun eml-view--extract-boundary (buf)
  "Extract boundary string from Content-Type header in BUF."
  (with-current-buffer buf
    (goto-char (point-min))
    (when (re-search-forward "^Content-Type:.*boundary=\"?\\([-a-zA-Z0-9]+\\)" nil t)
      (match-string 1))))

;; Decode base64 with UTF-8 support
(defun eml-view--decode-base64-content (b64-str)
  "Decode BASE64-STR and interpret as UTF-8 text."
  (condition-case nil
      (decode-coding-string
       (base64-decode-string (replace-regexp-in-string "[[:space:]]+" "" b64-str))
       'utf-8)
    (error
     ;; Fallback for binary content
     (condition-case nil
         (base64-decode-string (replace-regexp-in-string "[[:space:]]+" "" b64-str))
       (error b64-str)))))

;; Extract first base64 part (preserves working logic)
(defun eml-view--extract-first-base64-part (buf)
  "Extract and decode first base64 part from BUF."
  (with-current-buffer buf
    (goto-char (point-min))
    (when (re-search-forward "^Content-Transfer-Encoding:[ \t]*base64" nil t)
      (forward-line 1)
      (while (and (not (eobp)) (looking-at "^[ \t]*$"))
        (forward-line 1))
      (let ((start (point))
            (end (save-excursion
                   (re-search-forward "^--" nil t)
                   (match-beginning 0))))
        (when (and start end (> end start))
          (let ((b64 (buffer-substring-no-properties start end)))
            (condition-case nil
                (eml-view--decode-base64-content b64)
              (error nil))))))))

;; Safe attachment detection (deduplicated + reliable metadata)
(defun eml-view--collect-attachments (buf boundary)
  "Safely collect deduplicated attachment info using BOUNDARY.
Returns list of plists with :filename, :content-type, and position info."
  (condition-case nil
      (with-current-buffer buf
        (goto-char (point-min))
        (let ((attachments '())
              (seen-filenames '()))
          
          ;; Scan ONLY for Content-Disposition attachments (authoritative source)
          ;; Ignores X-Attached to avoid duplicates with missing metadata
          (while (re-search-forward "Content-Disposition:[ \t]*attachment;[ \t]*filename=\"\\([^\"]+\\)\"" nil t)
            (let* ((fname (match-string 1))
                   (ctype "unknown")
                   (start-pos (line-beginning-position 0))  ; Start of part headers
                   (end-pos nil))
              
              ;; CRITICAL FIX: Scan UPWARDS (up to 10 lines) for Content-Type header
              (save-excursion
                (goto-char (match-beginning 0))
                (let ((lines-checked 0))
                  (while (and (< lines-checked 10) (not (bobp)))
                    (forward-line -1)
                    (setq lines-checked (1+ lines-checked))
                    (when (looking-at "^Content-Type:[ \t]*\\([^;\r\n]+\\)")
                      (setq ctype (match-string 1))
                      (setq lines-checked 10)))))  ; Exit loop on match
              
              ;; Find end of this part (next boundary)
              (save-excursion
                (goto-char (match-end 0))
                (when (re-search-forward (format "^--%s" (regexp-quote boundary)) nil t)
                  (setq end-pos (match-beginning 0))))
              
              ;; Deduplicate by filename (keep first occurrence with best metadata)
              (unless (member fname seen-filenames)
                (push fname seen-filenames)
                (push `(:filename ,fname
                          :content-type ,ctype
                          :start-pos ,start-pos
                          :end-pos ,end-pos
                          :boundary ,boundary)
                      attachments))))
          
          (nreverse attachments)))
    (error nil)))  ; Never break rendering

;; Extract attachment content using boundary markers
(defun eml-view--extract-attachment-content (buf attachment)
  "Extract decoded content of ATTACHMENT from BUF using boundary markers."
  (condition-case err
      (let* ((start-pos (plist-get attachment :start-pos))
             (end-pos (plist-get attachment :end-pos))
             (b64-str nil))
        
        ;; Find actual base64 content start (after blank line following headers)
        (with-current-buffer buf
          (goto-char start-pos)
          ;; Skip part headers to find blank line separator (RFC 2822)
          (when (re-search-forward "^\r?\n" end-pos t)
            (setq start-pos (match-end 0)))
          
          ;; Extract base64 content between header-end and next boundary
          (when (and start-pos end-pos (> end-pos start-pos))
            (setq b64-str (buffer-substring-no-properties start-pos end-pos))))
        
        ;; Debug output
        (when (and eml-view-debug-attachments b64-str)
          (message "DEBUG: Base64 for %s (first 100 chars):\n%S" 
                   (plist-get attachment :filename)
                   (substring b64-str 0 (min 100 (length b64-str)))))
        
        ;; Decode base64
        (when b64-str
          (base64-decode-string (replace-regexp-in-string "[[:space:]]+" "" b64-str))))
    (error (progn
             (message "Attachment extraction failed: %S" err)
             nil))))

;; Open attachment natively in Emacs
(defun eml-view--open-attachment (attachment)
  "Save ATTACHMENT to temp file and open natively in Emacs."
  (interactive)
  (let ((buf eml-view--source-buffer)
        (fname (plist-get attachment :filename))
        (ctype (plist-get attachment :content-type))
        (content (eml-view--extract-attachment-content eml-view--source-buffer attachment)))
    (if (not content)
        (message "Could not extract attachment content: %s" fname)
      ;; Determine file extension and coding system
      (let* ((ext (or (file-name-extension fname)
                      (cond ((string-match-p "^image/jpeg" ctype) "jpg")
                            ((string-match-p "^image/png" ctype) "png")
                            ((string-match-p "^image/gif" ctype) "gif")
                            ((string-match-p "^text/" ctype) "txt")
                            (t "bin"))))
             (temp (make-temp-file "eml-att-" nil (concat "." ext)))
             (coding (if (string-match-p "^text/" ctype) 'utf-8 'binary)))
        
        ;; Write content to temp file
        (with-temp-file temp
          (setq buffer-file-coding-system coding)
          (insert content))
        
        ;; Open natively in Emacs
	;;TODO: actually check if emacs has registered mode for type, only use external program if nothing registered or if called with prefix.
        (cond
         ;; Images: open in image-mode (inline display)
         ((string-match-p "^image/" ctype)
          (find-file temp)
          (image-mode)
          (message "Opened image: %s" fname))
         ;; Text files: open normally
         ((string-match-p "^text/" ctype)
          (find-file temp)
          (message "Opened text file: %s" fname))
         ;; PDFs: try pdf-view-mode if available
         ((string-match-p "pdf" ctype)
          (if (fboundp 'pdf-view-mode)
              (progn
                (find-file temp)
                (pdf-view-mode)
                (message "Opened PDF: %s" fname))
            (browse-url-of-file temp)
            (message "Opened PDF externally: %s" fname)))
         ;; Everything else: external viewer as fallback
         (t
          (browse-url-of-file temp)
          (message "Opened attachment externally: %s" fname)))
        
        ;; Optional: auto-delete temp files on buffer kill (future enhancement)
        ))))

;; Render HTML if needed
(defun eml-view--maybe-render-html (str)
  "Render STR as HTML if it contains HTML tags."
  (if (and str (string-match-p "<\\(html\\|div\\|p\\|br\\|span\\|body\\)" str))
      (condition-case nil
          (with-temp-buffer
            (insert str)
            (shr-render-region (point-min) (point-max))
            (buffer-string))
        (error str))
    str))

;; Insert clickable attachment list
(defun eml-view--insert-attachments-list (attachments)
  "Insert ATTACHMENTS list with clickable buttons."
  (insert "\n\nAttachments:\n")
  (if (and attachments (> (length attachments) 0))
      (dolist (att attachments)
        (let ((fname (plist-get att :filename))
              (ctype (plist-get att :content-type)))
          (insert "  ")
          (insert-text-button fname
                              'face 'link
                              'follow-link t
                              'action `(lambda (_) 
                                         (eml-view--open-attachment ',att))
                              'help-echo (format "Click to open %s (%s)" fname ctype))
          (insert (if (and ctype (not (string= ctype "unknown")))
                      (format " (%s)" ctype)
                    ""))
          (insert "\n")))
    (insert "  None detected\n")))

;; Core rendering (incremental: content first, attachments second)
(defun eml-view--render-from-source ()
  "Render message from hidden source buffer."
  (let ((inhibit-read-only t)
        (src eml-view--source-buffer))
    (erase-buffer)
    
    ;; Headers (always works)
    (let ((from (eml-view--header "From" src))
          (to (eml-view--header "To" src))
          (cc (eml-view--header "Cc" src))
          (date (eml-view--header "Date" src))
          (subject (eml-view--header "Subject" src)))
      (insert (format "From:    %s\n" (or from "")))
      (insert (format "To:      %s\n" (or to "")))
      (when (and cc (not (string-empty-p cc))) (insert (format "Cc:      %s\n" cc)))
      (insert (format "Date:    %s\n" (or date "")))
      (insert (format "Subject: %s\n\n" (or subject ""))))
    
    ;; Content extraction (preserved working logic + UTF-8 fix)
    (let ((decoded (eml-view--extract-first-base64-part src)))
      (if decoded
          (insert (eml-view--maybe-render-html decoded) "\n")
        ;; Fallback: show raw body section
        (insert "[Content extraction failed - showing raw body section]\n\n")
        (with-current-buffer src
          (goto-char (point-min))
          (when (re-search-forward "^--\\[--a-zA-Z0-9]" nil t)
            (goto-char (match-beginning 0)))
          (insert-buffer-substring src (point) (min (+ (point) 500) (point-max)))
          (insert "...\n"))))
    
    ;; Attachment listing (NON-FATAL - won't break rendering if it fails)
    (let* ((boundary (eml-view--extract-boundary src))
           (attachments (and boundary (eml-view--collect-attachments src boundary))))
      (setq eml-view--boundary boundary)
      (setq eml-view--attachments attachments)
      (eml-view--insert-attachments-list attachments))
    
    (goto-char (point-min))
    (setq eml-view--raw-mode nil)
    (setq buffer-read-only t)
    (message "Showing rendered view. Press 'r' to toggle raw contents.")))

;; Raw/render toggle
(defun eml-view-toggle-raw ()
  "Toggle between raw .eml source and rendered view."
  (interactive)
  (if eml-view--raw-mode
      (eml-view--render-from-source)
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert-buffer-substring eml-view--source-buffer)
      (goto-char (point-min))
      (setq eml-view--raw-mode t)
      (setq buffer-read-only t)
      (message "Showing raw .eml contents. Press 'r' to toggle rendered view."))))

;;;###autoload
(defun eml-view-open-file ()
  "Open current .eml file in a separate read-only view buffer."
  (interactive)
  (let* ((orig-buf (current-buffer))
         (orig-name (buffer-name orig-buf))
         (raw (buffer-substring-no-properties (point-min) (point-max)))
         (src (generate-new-buffer (format " *eml-src: %s*" orig-name)))
         (view (get-buffer-create (format "*EML View: %s*" orig-name))))
    (with-current-buffer src (insert raw))
    (with-current-buffer view
      (eml-view-mode)
      (setq-local eml-view--source-buffer src)
      (setq-local eml-view--attachments nil)
      (setq-local eml-view--boundary nil)
      (eml-view--render-from-source))
    (when (and eml-view-kill-original-buffer
               (buffer-live-p orig-buf)
               (not (buffer-modified-p orig-buf))
               (not (eq orig-buf src)))
      (kill-buffer orig-buf))
    (pop-to-buffer view)
    (message "EML view ready. 'r'=raw/rendered toggle, 'q'=quit. Click attachments to open.")))

(define-derived-mode eml-view-mode special-mode "EML-View"
  "Major mode for viewing .eml files."
  (let ((m (make-sparse-keymap)))
    (define-key m (kbd "r") #'eml-view-toggle-raw)
    (define-key m (kbd "q") (lambda ()
                              (interactive)
                              (when (buffer-live-p eml-view--source-buffer)
                                (kill-buffer eml-view--source-buffer))
                              (kill-buffer (current-buffer))))
    (use-local-map m))
  (setq buffer-read-only t)
  (setq buffer-file-name nil)
  (setq-local buffer-offer-save nil))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.eml\\'" . eml-view-open-file))

(provide 'eml-view)
;;; eml-view.el ends here
