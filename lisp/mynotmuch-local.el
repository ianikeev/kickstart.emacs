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
      ("archive" . "tag:archive")
      ("spam" . "tag:spam")
      ("trash" . "tag:trash")))

(defvoo mynotmuch-saved-queries nil)

(defvoo mynotmuch-saved-queries nil
  "Alist of saved Notmuch groups and their queries.")

(defun mynotmuch--group-query (group)
  "Return the Notmuch query associated with GROUP, or nil."
  (or (cdr (assoc-string group mynotmuch-groups))
      (cdr (assoc-string group mynotmuch-saved-queries))))

(defvoo mynotmuch-group nil)
(defvoo mynotmuch-articles nil)
(defvoo mynotmuch-article-max 0)
(defvoo mynotmuch-article-min 0)
(defvoo mynotmuch-article-count 0)

(defvoo mynotmuch-map-file
    (expand-file-name "mynotmuch/local.map" user-emacs-directory))

(defvoo mynotmuch-id-to-number
    (make-hash-table :test 'equal))

(defvoo mynotmuch-number-to-id
    (make-hash-table :test 'eql))

(defvoo mynotmuch-next-number 1)
(defvoo mynotmuch-map-loaded nil)

(defun mynotmuch--load-map ()
  "Load the persistent Notmuch article-number map."
  (unless mynotmuch-map-loaded
    (let ((file mynotmuch-map-file))
      (when (file-exists-p file)
        (with-temp-buffer
          (insert-file-contents file)
          (let* ((data (read (current-buffer)))
                 (version (plist-get data :version))
                 (next-number (plist-get data :next-number))
                 (entries (plist-get data :entries)))
            (unless (and (equal version 1)
                         (integerp next-number)
                         (> next-number 0)
                         (listp entries))
              (error "Invalid Notmuch article map: %s" file))
            (clrhash mynotmuch-id-to-number)
            (clrhash mynotmuch-number-to-id)
            (dolist (entry entries)
              (let ((id (car entry))
                    (number (cdr entry)))
                (unless (and (stringp id)
                             (integerp number)
                             (> number 0)
                             (not (gethash id mynotmuch-id-to-number))
                             (not (gethash number
                                           mynotmuch-number-to-id)))
                  (error "Invalid entry in Notmuch article map: %S"
                         entry))
                (puthash id number mynotmuch-id-to-number)
                (puthash number id mynotmuch-number-to-id)))
            (when (<= next-number
                      (or (car (sort
                                (let (numbers)
                                  (maphash
                                   (lambda (number _id)
                                     (push number numbers))
                                   mynotmuch-number-to-id)
                                  numbers)
                                #'>))
                          0))
              (error "Invalid next article number in map: %s" file))
            (setq mynotmuch-next-number next-number))))
      (setq mynotmuch-map-loaded t))))

(defun mynotmuch--save-map ()
  "Atomically save the persistent Notmuch article-number map."
  (let ((file mynotmuch-map-file)
        entries)
    (make-directory (file-name-directory mynotmuch-map-file) t)
    (maphash
     (lambda (id number)
       (push (cons id number) entries))
     mynotmuch-id-to-number)
    (let ((temporary-file
           (make-temp-file
            (expand-file-name ".local.map-"
                              (file-name-directory file)))))
      (unwind-protect
          (progn
            (with-temp-file temporary-file
              (let ((print-length nil)
                    (print-level nil))
                (prin1
                 (list :version 1
                       :next-number mynotmuch-next-number
                       :entries (nreverse entries))
                 (current-buffer))
                (insert "\n")))
            (rename-file temporary-file file t))
        (when (file-exists-p temporary-file)
          (delete-file temporary-file))))))

(defun mynotmuch--number-for-id (id)
  "Return the stable article number for message ID, assigning one if new."
  (mynotmuch--load-map)
  (or (gethash id mynotmuch-id-to-number)
      (let ((number mynotmuch-next-number))
        (puthash id number mynotmuch-id-to-number)
        (puthash number id mynotmuch-number-to-id)
        (setq mynotmuch-next-number (1+ number))
        number)))

(defun mynotmuch--numbers-for-ids (ids)
  "Return stable article numbers for IDS, saving the map once if changed."
  (mynotmuch--load-map)
  (let ((changed nil)
        numbers)
    (dolist (id ids)
      (let ((number (gethash id mynotmuch-id-to-number)))
        (unless number
          (setq number (mynotmuch--number-for-id id)
                changed t))
        (push number numbers)))
    (when changed
      (mynotmuch--save-map))
    (nreverse numbers)))

(defun mynotmuch--id-for-number (number)
  "Return the message ID assigned to article NUMBER."
  (mynotmuch--load-map)
  (or (gethash number mynotmuch-number-to-id)
      (error "Unknown Notmuch article number: %s" number)))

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
      (let* ((ids (mynotmuch--search-message-ids (cdr group)))
             (numbers
              (sort (mynotmuch--numbers-for-ids ids) #'<)))
        (when numbers
          (insert
           (format "%s %d %d y\n"
                   (car group)
                   (car (last numbers))
                   (car numbers))))))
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

(deffoo mynotmuch-request-group (group &optional server dont-check info)
  (when (and server
             (not (mynotmuch-server-opened server)))
    (mynotmuch-open-server server))
  (let ((query (cdr (assoc-string group mynotmuch-groups))))
    (unless query
      (error "Unknown Notmuch group: %s" group))
    (let* ((ids (mynotmuch--search-message-ids query))
           (numbers (mynotmuch--numbers-for-ids ids))
           (articles (sort numbers #'<)))
      (setq mynotmuch-articles (vconcat articles)
            mynotmuch-article-count (length articles)
            mynotmuch-article-min
            (if articles (car articles) 0)
            mynotmuch-article-max
            (if articles (car (last articles)) 0)
            mynotmuch-group group)
      (mynotmuch--update-unexist
       group articles
       (or info (gnus-get-info group))))
    (if dont-check
        t
      (nnheader-report 'mynotmuch "Opened group %s" group)
      (nnheader-insert
       "211 %d %d %d %s\n"
       mynotmuch-article-count
       mynotmuch-article-min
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
  (let* ((ids (mapcar #'mynotmuch--id-for-number articles))
         (messages (mynotmuch--retrieve-headers ids))
         (by-id (make-hash-table :test 'equal)))
    (dolist (message messages)
      (puthash (gethash "id" message)
               (gethash "headers" message)
               by-id))
    (with-current-buffer nntp-server-buffer
      (erase-buffer)
      (dolist (article articles)
        (let* ((id (mynotmuch--id-for-number article))
               (headers (gethash id by-id))
               (from (mynotmuch--header-value "From" headers))
               (subject (mynotmuch--header-value "Subject" headers))
               (date (mynotmuch--header-value "Date" headers))
               (references
                (mynotmuch--header-value "References" headers)))
          (insert
           (number-to-string article) "\t"
           (mynotmuch--nov-field
            (if (equal subject "") "(header unavailable)" subject))
           "\t"
           (mynotmuch--nov-field
            (if (equal from "") "(nobody)" from))
           "\t"
           (mynotmuch--nov-field date) "\t"
           (concat "<" id ">") "\t"
           (mynotmuch--nov-field references) "\t"
           "-1\t-1\t\n"))))
    'nov))

(deffoo mynotmuch-request-article (article &optional group server buffer)
  (when (and server
             (not (mynotmuch-server-opened server)))
    (mynotmuch-open-server server))
  (let* ((id
          (cond
           ((integerp article)
            (mynotmuch--id-for-number article))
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
                (error "Notmuch article retrieval failed (status: %s)"
                       status))
              (buffer-string))))
         (target (or buffer nntp-server-buffer)))
    (unless (buffer-live-p target)
      (error "No valid destination buffer for Notmuch article"))
    (with-current-buffer target
      (erase-buffer)
      (insert raw))
    (cons (or group mynotmuch-group) article)))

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
    (unless (and (or (equal group mynotmuch-group)
                     (equal group
                            (concat "mynotmuch:" mynotmuch-group)))
                 (integerp article)
                 (> article 0))
      (error "No current Notmuch article"))
    (mynotmuch--id-for-number article)))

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
  (message "Moved to "))

(defun mynotmuch--update-unexist (group existing &optional info)
  "Update GROUP's Gnus unexist marks from EXISTING article numbers.
EXISTING must be the complete set of article numbers in the group."
  (let ((info (or info (gnus-get-info group))))
    (when info
      (let* ((marks (gnus-info-marks info))
             (old (assq 'unexist marks))
             (new-ranges
              (range-difference
               (gnus-active (concat "mynotmuch:" group))
               (gnus-compress-sequence existing))))
        (unless (equal (cdr old) new-ranges)
          (gnus-info-set-marks
           info
           (cons (cons 'unexist new-ranges)
                 (assq-delete-all 'unexist (copy-tree marks)))
           t)
          (gnus-save-newsrc-file t)
          t)))))

(provide 'mynotmuch)
(provide 'mynotmuch-local)

;;; mynotmuch-local.el ends here
