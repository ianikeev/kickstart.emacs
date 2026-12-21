;;; mynotmuch-local.el --- Read-only Notmuch backend for Gnus -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'gnus)
(require 'json)
(require 'nnoo)
(require 'nnheader)

(nnoo-declare mynotmuch)

(defvoo mynotmuch-program "notmuch")

(defvoo mynotmuch-groups
    '(("inbox" . "tag:inbox")
      ("unread" . "tag:unread")
      ("sent" . "tag:sent")
      ("archive" . "tag:archive")))

(defvoo mynotmuch-group nil)
(defvoo mynotmuch-articles nil)
(defvoo mynotmuch-article-max 0)

(nnoo-define-basics mynotmuch)

(deffoo mynotmuch-request-list-newsgroups (&optional _server)
  (with-current-buffer nntp-server-buffer
    (erase-buffer)
    (dolist (group mynotmuch-groups)
      (insert (car group) "\t"
              "Notmuch: " (cdr group) "\n")))
  t)

(defun mynotmuch--search-message-ids (query)
  "Return message IDs matching Notmuch QUERY, newest first."
  (with-temp-buffer
    (let ((status
           (call-process mynotmuch-program nil t nil
                         "search"
                         "--format=json"
                         "--output=messages"
                         "--sort=newest-first"
                         query)))
      (unless (and (integerp status) (zerop status))
        (error "Notmuch search failed (exit status: %s)" status))
      (goto-char (point-min))
      (let ((ids (json-parse-buffer :array-type 'list)))
        (unless (and (listp ids) (cl-every #'stringp ids))
          (error "Unexpected Notmuch search result"))
        ids))))

(deffoo mynotmuch-request-group (group &optional server dont-check _info)
  (when (and server
             (not (mynotmuch-server-opened server)))
    (mynotmuch-open-server server))
  (let ((query (cdr (assoc-string group mynotmuch-groups))))
    (unless query
      (error "Unknown Notmuch group: %s" group))
    (when (or (not (equal group mynotmuch-group))
              (not dont-check))
      (let* ((ids (mynotmuch--search-message-ids query))
             (articles (reverse ids)))
        (setq mynotmuch-articles
              (vconcat (cons nil articles))
              mynotmuch-article-max (length articles)
              mynotmuch-group group)))
    (if dont-check
        t
      (nnheader-report 'mynotmuch "Opened group %s" group)
      (nnheader-insert
       "211 %d %d %d %s\n"
       mynotmuch-article-max
       (if (> mynotmuch-article-max 0) 1 0)
       mynotmuch-article-max
       (prin1-to-string group)
       t))))

(defun mynotmuch--extract-messages (data)
  "Extract message objects from nested Notmuch JSON DATA."
  (cond
   ((hash-table-p data)
    (if (gethash "headers" data)
        (list data)
      (let (result)
        (maphash
         (lambda (_key value)
           (setq result
                 (nconc result
                        (mynotmuch--extract-messages value))))
         data)
        result)))
   ((consp data)
    (apply #'append
           (mapcar #'mynotmuch--extract-messages data)))
   (t nil)))

(defun mynotmuch--header-value (name headers)
  "Return header NAME from HEADERS, or an empty string."
  (if (hash-table-p headers)
      (or (gethash name headers) "")
    (or (alist-get name headers nil nil #'equal) "")))

(defun mynotmuch--nov-field (value)
  "Make VALUE safe for a tab-separated NOV field."
  (replace-regexp-in-string
   "[\t\n\r]+" " " (or value "")))

(deffoo mynotmuch-retrieve-headers (articles &optional group server _fetch-old)
  (when (and server
             (not (mynotmuch-server-opened server)))
    (mynotmuch-open-server server))
  (unless (equal group mynotmuch-group)
    (mynotmuch-request-group group server))
  (let* ((ids
          (mapcar
           (lambda (article)
             (or (and (integerp article)
                      (> article 0)
                      (< article (length mynotmuch-articles))
                      (aref mynotmuch-articles article))
                 (error "Unknown Notmuch article: %s" article)))
           articles))
         (messages
          (if ids
              (let ((query
                     (mapconcat
                      (lambda (id) (concat "id:" id))
                      ids " OR ")))
                (with-temp-buffer
                  (let ((status
                         (call-process mynotmuch-program nil t nil
                                       "show"
                                       "--format=json"
                                       "--body=false"
                                       "--entire-thread=false"
                                       (concat "(" query ")"))))
                    (unless (and (integerp status) (zerop status))
                      (error "Notmuch header retrieval failed: %s" status))
                    (goto-char (point-min))
                    (mynotmuch--extract-messages
                     (json-parse-buffer :array-type 'list)))))
            nil))
         (by-id (make-hash-table :test 'equal)))
    (dolist (message messages)
      (puthash (gethash "id" message)
               (gethash "headers" message)
               by-id))
    (with-current-buffer nntp-server-buffer
      (erase-buffer)
      (dolist (article articles)
        (let* ((id (aref mynotmuch-articles article))
               (headers (gethash id by-id)))
          (when headers
            (let ((from (mynotmuch--header-value "From" headers)))
              (insert
               (number-to-string article) "\t"
               (mynotmuch--nov-field
                (mynotmuch--header-value "Subject" headers)) "\t"
               (mynotmuch--nov-field
                (if (equal from "") "(nobody)" from)) "\t"
               (mynotmuch--nov-field
                (mynotmuch--header-value "Date" headers)) "\t"
               (concat "<" id ">") "\t"
               (mynotmuch--nov-field
                (mynotmuch--header-value "References" headers)) "\t"
               "-1\t-1\t\n"))))))
    'nov))

(deffoo mynotmuch-request-article (article &optional group server buffer)
  (let ((group (or group mynotmuch-group)))
    (unless group
      (error "No Notmuch group selected"))
    (when (and server
               (not (mynotmuch-server-opened server)))
      (mynotmuch-open-server server))
    (unless (equal group mynotmuch-group)
      (mynotmuch-request-group group server))
    (let* ((id
            (cond
             ((integerp article)
              (or (and (> article 0)
                       (< article (length mynotmuch-articles))
                       (aref mynotmuch-articles article))
                  (error "Unknown Notmuch article: %s" article)))
             ((stringp article)
              (if (string-match "\\`<\\(.*\\)>\\'" article)
                  (match-string 1 article)
                article))
             (t
              (error "Invalid Notmuch article: %s" article))))
           (raw
            (with-temp-buffer
              (let ((status
                     (call-process mynotmuch-program nil t nil
                                   "show"
                                   "--format=raw"
                                   "--part=0"
                                   (concat "id:" id))))
                (unless (and (integerp status) (zerop status))
                  (error "Notmuch article retrieval failed: %s" status))
                (buffer-string))))
           (target (or buffer nntp-server-buffer)))
      (unless (buffer-live-p target)
        (error "No valid destination buffer for Notmuch article"))
      (with-current-buffer target
        (erase-buffer)
        (insert raw))
      (cons group article))))

(provide 'mynotmuch-local)

;;; mynotmuch-local.el ends here
