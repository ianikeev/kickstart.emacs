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

(deffoo mynotmuch-request-list (&optional server)
  (when (and server
             (not (mynotmuch-server-opened server)))
    (mynotmuch-open-server server))
  (with-current-buffer nntp-server-buffer
    (erase-buffer)
    (dolist (group mynotmuch-groups)
      (let ((count
             (length
              (mynotmuch--search-message-ids (cdr group)))))
        (insert
         (format "%s %d 1 y\n"
                 (car group)
                 count))))
    t))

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

(defun mynotmuch--retrieve-headers (ids)
  "Retrieve Notmuch headers for IDS in batches of 200."
  (let (messages)
    (while ids
      (let* ((batch
              (seq-take ids 200))
             (query
              (mapconcat
               (lambda (id)
                 (concat "id:" id))
               batch " OR "))
             (batch-messages
              (with-temp-buffer
                (let ((status
                       (call-process mynotmuch-program nil t nil
                                     "show"
                                     "--format=json"
                                     "--body=false"
                                     "--entire-thread=false"                                     (concat "(" query ")"))))
                  (unless (and (integerp status)
                               (zerop status))
                    (error "Notmuch header retrieval failed: %s"
                           status))
                  (goto-char (point-min))
                  (mynotmuch--extract-messages
                   (json-parse-buffer :array-type 'list))))))
        (setq messages (nconc messages batch-messages)
              ids (nthcdr (length batch) ids))))
    messages))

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
         (messages (mynotmuch--retrieve-headers ids))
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

(deffoo mynotmuch-close-group (_group &optional _server)
  t)

(defun mynotmuch--tag-message (id &optional add remove)
  "Add ADD tags and remove REMOVE tags from Notmuch message ID."
  (unless (and (stringp id) (not (string-empty-p id)))
    (error "Invalid Notmuch message ID: %S" id))
  (dolist (tag (append add remove))
    (unless (and (stringp tag)
                 (string-match-p "\\`[[:alnum:]_-]+\\'" tag))
      (error "Invalid Notmuch tag: %S" tag)))
  (let ((arguments
         (append
          '("tag")
          (mapcar (lambda (tag) (concat "+" tag)) add)
          (mapcar (lambda (tag) (concat "-" tag)) remove)
          (list "--" (concat "id:" id)))))
    (with-temp-buffer
      (let ((status
             (apply #'call-process
                    mynotmuch-program nil t nil arguments)))
        (unless (and (integerp status) (zerop status))
          (error "Notmuch tagging failed (exit status: %s): %s"
                 status (buffer-string)))))
    t))

(defun mynotmuch-mark-read (id)
  "Remove the unread tag from message ID."
  (mynotmuch--tag-message id nil '("unread")))

(defun mynotmuch-mark-unread (id)
  "Add the unread tag to message ID."
  (mynotmuch--tag-message id '("unread")))

(defun mynotmuch-archive (id)
  "Archive message ID."
  (mynotmuch--tag-message id '("archive") '("inbox")))

(defun mynotmuch-move-to-inbox (id)
  "Move message ID to the inbox."
  (mynotmuch--tag-message
   id '("inbox") '("archive" "spam" "trash")))

(defun mynotmuch-mark-spam (id)
  "Mark message ID as spam."
  (mynotmuch--tag-message
   id '("spam") '("inbox" "archive" "trash")))

(defun mynotmuch-move-to-trash (id)
  "Move message ID to trash."
  (mynotmuch--tag-message
   id '("trash") '("inbox" "archive" "spam")))

(defun mynotmuch--current-message-id ()
  "Return the Notmuch message ID for the current Gnus article."
  (let* ((article-current
          (if (derived-mode-p 'gnus-article-mode)
              gnus-article-current
            (cons gnus-newsgroup-name
                  (gnus-summary-article-number))))
         (group (car article-current))
         (article (cdr article-current)))
    (unless (and (equal group mynotmuch-group)
                 (integerp article)
                 (> article 0)
                 (< article (length mynotmuch-articles)))
      (error "No current Notmuch article"))
    (or (aref mynotmuch-articles article)
        (error "No Notmuch message ID for article %s" article))))

(defun mynotmuch-mark-read-current ()
  "Mark the current Gnus article as read in Notmuch."
  (interactive)
  (mynotmuch-mark-read (mynotmuch--current-message-id))
  (message "Marked read"))

(defun mynotmuch-mark-unread-current ()
  "Mark the current Gnus article as unread in Notmuch."
  (interactive)
  (mynotmuch-mark-unread (mynotmuch--current-message-id))
  (message "Marked unread"))

(defun mynotmuch-archive-current ()
  "Archive the current Gnus article."
  (interactive)
  (mynotmuch-archive (mynotmuch--current-message-id))
  (message "Archived"))

(defun mynotmuch-inbox-current ()
  "Move the current Gnus article to the inbox."
  (interactive)
  (mynotmuch-move-to-inbox (mynotmuch--current-message-id))
  (message "Moved to inbox"))

(defun mynotmuch-spam-current ()
  "Mark the current Gnus article as spam."
  (interactive)
  (mynotmuch-mark-spam (mynotmuch--current-message-id))
  (message "Marked spam"))

(defun mynotmuch-trash-current ()
  "Move the current Gnus article to trash."
  (interactive)
  (mynotmuch-move-to-trash (mynotmuch--current-message-id))
  (message "Moved to trash"))

(provide 'mynotmuch)
(provide 'mynotmuch-local)

;;; mynotmuch-local.el ends here
