;;; config-org-test.el --- Tests for lisp/config-org.el -*- lexical-binding: t; -*-
;; Run: emacs --batch -l test/config-org-test.el -f ert-run-tests-batch-and-exit

(require 'ert)
(require 'package)
(package-initialize)
(add-to-list 'load-path (expand-file-name "../lisp" (file-name-directory
                                                     (or load-file-name buffer-file-name))))
(require 'config-org)
(require 'org-archive)

(defun config-org-test--time (s)
  (org-time-string-to-time s))

(defmacro config-org-test--with-gtd (content &rest body)
  "Run BODY with gtd.org holding CONTENT in a temp dir as the only agenda file."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "org-test" t))
          (file (expand-file-name "gtd.org" dir))
          (org-agenda-files (list file)))
     (unwind-protect
         (progn
           (with-temp-file file (insert ,content))
           (with-current-buffer (find-file-noselect file)
             ,@body))
       (dolist (b (buffer-list))
         (when (string-prefix-p dir (or (buffer-file-name b) ""))
           (with-current-buffer b (set-buffer-modified-p nil))
           (kill-buffer b)))
       (delete-directory dir t))))

(ert-deftest config-org-week-start ()
  (dolist (day '("2025-06-09 Mon 00:00" "2025-06-12 Thu 10:30" "2025-06-15 Sun 23:59"))
    (should (equal (format-time-string "%F %T" (my/org-week-start (config-org-test--time day)))
                   "2025-06-09 00:00:00"))))

(ert-deftest config-org-points-label ()
  (with-temp-buffer
    (org-mode)
    (insert "* A\n:PROPERTIES:\n:POINTS: 34\n:END:\n* B\n:PROPERTIES:\n:POINTS: 5\n:END:\n* C\n")
    (goto-char (point-min))
    (should (equal (string-trim (my/org-points-label)) "[34 M]"))
    (outline-next-heading)
    (should (equal (string-trim (my/org-points-label)) "[5]"))
    (outline-next-heading)
    (should (equal (string-trim (my/org-points-label)) ""))))

(ert-deftest config-org-gh-link ()
  (should (equal (org-link-expand-abbrev "gh:canonical/foo#88")
                 "https://github.com/canonical/foo/issues/88"))
  (should (equal (org-link-expand-abbrev "jira:OEM-1234")
                 "https://warthogs.atlassian.net/browse/OEM-1234")))

(ert-deftest config-org-logbook-since ()
  (with-temp-buffer
    (org-mode)
    (insert "* ACTIVE Fix race
:LOGBOOK:
- Note taken on [2025-06-12 Thu 15:10] \\\\
  PR up for review
- State \"ACTIVE\"     from \"WAITING\"    [2025-06-11 Wed 10:02]
- State \"WAITING\"    from \"ACTIVE\"     [2025-06-06 Fri 17:40] \\\\
  waiting on X
:END:
** TODO Child
")
    (goto-char (point-min))
    (should (equal (my/org--logbook-since (config-org-test--time "2025-06-09 Mon 00:00"))
                   '("State \"ACTIVE\"     from \"WAITING\"    [2025-06-11 Wed 10:02]"
                     "Note taken on [2025-06-12 Thu 15:10] PR up for review")))))

(ert-deftest config-org-week-digest ()
  (config-org-test--with-gtd "* Work :work:
** ACTIVE Fix race
:PROPERTIES:
:POINTS: 5
:END:
:LOGBOOK:
- Note taken on [2025-06-12 Thu 15:10] \\\\
  PR up
:END:
** TODO Untouched
* Personal :personal:
** ACTIVE Groceries
:LOGBOOK:
- Note taken on [2025-06-12 Thu 15:10]
:END:
"
    (my/org-week-digest (config-org-test--time "2025-06-09 Mon 00:00"))
    (should (equal (with-current-buffer "*Week digest*"
                     (buffer-substring-no-properties (point-min) (point-max)))
                   "#+title: Work since 2025-06-09

* ACTIVE Fix race [5]
- Note taken on [2025-06-12 Thu 15:10] PR up
"))))

(ert-deftest config-org-archive-done ()
  (config-org-test--with-gtd "* Work :work:
** DONE Old root
CLOSED: [2025-05-20 Tue 10:00]
*** DONE Old child
CLOSED: [2025-05-19 Mon 10:00]
** DONE Recent root
CLOSED: [2025-06-10 Tue 10:00]
** ACTIVE Parent
*** DONE Done child of open parent
CLOSED: [2025-05-01 Thu 10:00]
** DONE Root with open child
CLOSED: [2025-05-02 Fri 10:00]
*** TODO Open child
** CANCELLED Old cancelled
CLOSED: [2025-04-30 Wed 10:00]
"
    (let ((org-archive-subtree-save-file-p t))
      (my/org-archive-done (config-org-test--time "2025-06-09 Mon 00:00")))
    (let ((left (buffer-string))
          (archive (with-temp-buffer
                     (insert-file-contents (expand-file-name "archive/gtd-2025.org" dir))
                     (buffer-string))))
      (should-not (string-match-p "Old root\\|Old cancelled" left))
      (dolist (h '("Recent root" "Done child of open parent" "Root with open child"))
        (should (string-match-p h left)))
      (should (string-match-p "^\\* 2025-05\n+\\*\\* DONE Old root\n\\(.*\n\\)*\\*\\*\\* DONE Old child" archive))
      (should (string-match-p "^\\* 2025-04\n+\\*\\* CANCELLED Old cancelled" archive))
      (should (string-match-p ":ARCHIVE_ITAGS: work" archive)))))

(ert-deftest config-org-state-logging ()
  (with-temp-buffer
    (org-mode)
    (insert "* TODO Task\n")
    (goto-char (point-min))
    ;; Org writes the state log from `post-command-hook'.
    (org-todo "ACTIVE") (run-hooks 'post-command-hook)
    (org-todo "DONE") (run-hooks 'post-command-hook)
    (let ((s (buffer-string)))
      (should (string-match-p "^CLOSED: \\[" s))
      (should (string-match-p ":LOGBOOK:\n- State \"DONE\" +from \"ACTIVE\"" s))
      (should (string-match-p "- State \"ACTIVE\" +from \"TODO\"" s)))))

(ert-deftest config-org-work-board ()
  (config-org-test--with-gtd "* Work :work:
** ACTIVE Epic
:PROPERTIES:
:POINTS: 34
:END:
** REVIEW PR
** WAITING Reply
** TODO Later
* Personal :personal:
** ACTIVE Groceries
"
    (org-agenda nil "w")
    (let ((text (with-current-buffer org-agenda-buffer-name
                  ;; The tag filter hides lines with an invisible property.
                  (string-join
                   (seq-remove (lambda (l) (string-empty-p l))
                               (mapcar (lambda (pos)
                                         (goto-char pos)
                                         (if (invisible-p (point)) ""
                                           (buffer-substring-no-properties
                                            (line-beginning-position) (line-end-position))))
                                       (let (ps) (goto-char (point-min))
                                            (while (not (eobp))
                                              (push (point) ps) (forward-line))
                                            (nreverse ps))))
                   "\n"))))
      (should (string-match-p "Active\n.*\\[34 M\\] *ACTIVE Epic" text))
      (should (string-match-p "In review\n.*REVIEW PR" text))
      (should (string-match-p "Waiting / Paused\n.*WAITING Reply" text))
      (should (string-match-p "To do\n.*TODO Later" text))
      (should-not (string-match-p "Groceries" text)))))

;;; config-org-test.el ends here
