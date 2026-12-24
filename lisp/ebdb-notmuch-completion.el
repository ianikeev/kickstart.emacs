;;; ebdb-notmuch-completion.el --- EBDB-first address completion with live notmuch fallback -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Igor Anikeev
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; TAB completion in mail headers, chained in two stages:
;;
;;   1. EBDB first: if EBDB has any record matching the word at point,
;;      the stock `ebdb-complete' chooser window pops -- identical to
;;      the behaviour you have now (same word-grabbing, same search
;;      clause set as `ebdb').
;;
;;   2. If EBDB has nothing, run a LIVE `notmuch address' query over
;;      the whole index (senders matching from:FRAG*, recipients
;;      matching to:FRAG*), offer the candidates with
;;      `completing-read' (vertico pops up automatically), and insert
;;      the chosen address.  Nothing is cached: every fallback TAB
;;      sees the state of the index right now, including mail that
;;      arrived after the last `notmuch new'.
;;
;;   C-u TAB skips EBDB and queries the index directly.
;;
;; Installation:
;;
;;   1. DELETE the (ebdb-complete-enable) call from your config.
;;   2. KEEP (setq notmuch-address-command 'as-is), set before notmuch
;;      loads, so notmuch never installs its own dispatcher.
;;   3. Put this file on your `load-path' and load it:
;;        (with-eval-after-load 'notmuch
;;          (require 'ebdb-notmuch-completion))
;;      (Loading it earlier also works; registration is deferred to
;;      when message.el is up.)

;;; Code:

(require 'subr-x)

(defcustom my/nm-completion-headers-regexp
  "^\\(Resent-\\)?\\(To\\|B?Cc\\|Reply-To\\|From\\|Mail-Followup-To\\|Mail-Copies-To\\):"
  "Headers in which TAB completes addresses.
Same default as `notmuch-address-completion-headers-regexp'."

  :type 'regexp)

(defcustom my/nm-address-append-comma t
  "If non-nil, append \", \" after inserting an address at end of line.
Mirrors the behaviour of `ebdb-complete-push-mail'."
  :type 'boolean)

(defcustom my/nm-address-me-filter nil
  "Optional extra notmuch query terms ANDed with the fallback queries.
For example, to restrict the index search to your own
correspondence, set this to a string like
\"(to:you@fastmail.com or to:you@gmail.com or from:you@fastmail.com ...)\".
When nil (the default) the whole index is searched."
  :type '(choice string (const :tag "Whole index" nil)))

(defvar my/nm-address-history nil
  "Minibuffer history for the notmuch fallback prompt.")

(defun my/nm--address-bounds ()
  "Return (BEG END) of the address fragment before point.
The fragment stops at whitespace, commas, semicolons, quotes,
angle brackets or beginning of line, so it keeps @ and dots in
partial addresses like \"john.smith@ex\"."
  (let ((end (point)))
    (save-excursion
      (skip-chars-backward "^ \t,;\"<>\n")
      (list (point) end))))

(defun my/nm--one-query (prefix direction)
  "Run one live `notmuch address' query for PREFIX.
DIRECTION is `from' (senders) or `to' (recipients).  Return the
raw candidate lines, or nil if notmuch is unavailable or errors."
  (ignore-errors
    (apply #'process-lines "notmuch" "address"
           (append
            (list (if (eq direction 'to)
                      "--output=recipients"
                    "--output=sender")
                  "--deduplicate=address")
            (when my/nm-address-me-filter
              (list my/nm-address-me-filter))
            (list (format "%s:%s*"
                          (if (eq direction 'to) "to" "from")
                          prefix))))))

(defun my/nm-address-candidates (frag)
  "Collect whole-index candidates for the address fragment FRAG.
If the full fragment (which may contain an @) yields nothing, a
second attempt is made with only the local part before the @."
  (let* ((frag (string-trim frag))
         (cands (delete-dups
                 (append (my/nm--one-query frag 'from)
                         (my/nm--one-query frag 'to)))))
    (when (and (null cands)
               (string-match "^\\([^@]+\\)@" frag))
      (setq cands (delete-dups
                   (append (my/nm--one-query (match-string 1 frag) 'from)
                           (my/nm--one-query (match-string 1 frag) 'to)))))
    cands))

(defun my/nm-ebdb-matches-p (frag)
  "Return non-nil if the EBDB chooser would display matches for FRAG.
Uses the same clause set as `ebdb' (the command that backs
`ebdb-complete') over all records, so this answers exactly the
question \"will the chooser find anything?\"."
  (and (stringp frag)
       (not (string-empty-p frag))
       (ebdb-search
        (ebdb-records)
        `((ebdb-field-name ,frag)
          (organization ,frag)
          (ebdb-field-mail ,frag)
          (ebdb-field-notes ,frag)
          (ebdb-field-user ,frag)
          (ebdb-field-phone ,frag)
          (ebdb-field-address ,frag)))))

(defun my/nm--insert-address (beg end address)
  "Replace region BEG..END with ADDRESS and tidy up the header.
If the fragment sits inside angle brackets, insert only the bare
address.  Return t when an address was inserted."
  (let ((inside-bracket (eq (char-before beg) ?<)))
    (delete-region beg end)
    (if (and inside-bracket
             (string-match "[^ <>\t]+@[^ <>\t]+" address))
        (insert (match-string 0 address))
      (insert address))
    (when (and my/nm-address-append-comma (eolp)
               (not (save-excursion
                      (goto-char (line-beginning-position))
                      (looking-at-p "^\\(Resent-\\)?\\(From\\|Reply-To\\):")))
               (save-excursion
                 (let* ((e (point))
                        (b (line-beginning-position))
                        (s (buffer-substring-no-properties b e)))
                   (and (string-match-p "@" s)
                        (not (string-match-p ", *$" s))))))
      (insert ", "))
    t))

(defun my/nm-address-complete (beg end frag)
  "Offer whole-index completions for fragment FRAG at BEG..END.
Return t when an address was inserted."
  (let* ((cands (my/nm-address-candidates frag))
         (choice (and cands
                      (completing-read "Address: " cands
                                       nil nil nil
                                       'my/nm-address-history))))
    (when choice
      (my/nm--insert-address beg end choice)
      t)))

(defun my/ebdb-then-notmuch-complete ()
  "Complete the mail address at point, EBDB first, notmuch index as fallback.
With \\[universal-argument], skip EBDB and query the index directly."
  (interactive)
  (let ((arg current-prefix-arg))
    ;; Load the EBDB stack (and the chooser) on first use, like
    ;; `ebdb-complete-enable' would, but lazily.
    (require 'ebdb-complete)
    (cond
     ;; Nothing typed yet: hand over to the stock chooser, which
     ;; handles its two special cases (cycling an already-inserted
     ;; address, or listing all records).
     ((string-empty-p (ebdb-complete-grab-word))
      (ebdb-complete))
     (t
      (let* ((bounds (my/nm--address-bounds))
             (frag (buffer-substring-no-properties
                    (nth 0 bounds) (nth 1 bounds))))
        (if (and (not arg)
                 (my/nm-ebdb-matches-p (ebdb-complete-grab-word)))
            ;; Stage 1: EBDB knows this word -- stock chooser, exactly
            ;; the behaviour you have today.
            (ebdb-complete)
          ;; Stage 2: live index fallback, fragment left untouched
          ;; until a candidate is actually chosen.
          (or (my/nm-address-complete (nth 0 bounds) (nth 1 bounds) frag)
              (message "No EBDB or notmuch match for %S" frag))))))))

(defun my/notmuch-address-complete ()
  "Query the notmuch index for the address fragment at point and insert it.
Standalone command, useful bound to a key or called via M-x when
you want to bypass EBDB without C-u."
  (interactive)
  (if (derived-mode-p 'message-mode)
      (let* ((bounds (my/nm--address-bounds))
             (frag (buffer-substring-no-properties
                    (nth 0 bounds) (nth 1 bounds))))
        (or (my/nm-address-complete (nth 0 bounds) (nth 1 bounds) frag)
            (message "No notmuch match for %S" frag)))
    (user-error "Not in a message buffer")))

(defun my/nm-setup-completion ()
  "Install `my/ebdb-then-notmuch-complete' into `message-completion-alist'."
  (add-to-list 'message-completion-alist
               (cons my/nm-completion-headers-regexp
                     #'my/ebdb-then-notmuch-complete)))

(with-eval-after-load 'message
  (my/nm-setup-completion))

(provide 'ebdb-notmuch-completion)

;;; ebdb-notmuch-completion.el ends here
