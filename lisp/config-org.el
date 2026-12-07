;;; -*- lexical-binding: t; -*-
;; Org-mode, agenda, and org-roam.

(defun my/org-board (filter)
  "Return the body of an agenda command for items matching tag FILTER."
  `(((agenda "" ((org-agenda-span 'day)))
     ,@(mapcar (lambda (b)
                 `(todo ,(car b) ((org-agenda-overriding-header ,(cdr b)))))
               '(("ACTIVE" . "Active") ("REVIEW" . "In review")
                 ("WAITING|PAUSED" . "Waiting / Paused") ("TODO" . "To do"))))
    ((org-agenda-tag-filter-preset '(,filter)))))

(use-package org
  :custom
  (org-directory "~/Documents/org/")    ; relative agenda and capture paths resolve here
  ;; inbox.org takes captures; gtd.org has "* Work :work:" and
  ;; "* Personal :personal:" sections, and views filter on those tags.
  (org-agenda-files '("inbox.org" "gtd.org"))
  (org-tag-alist '((:startgroup) ("work" . ?w) ("personal" . ?p) (:endgroup)))
  (org-todo-keywords
   '((sequence "TODO(t)" "ACTIVE(a!)" "REVIEW(r!)" "PAUSED(p@)" "WAITING(w@)"
               "|" "DONE(d!)" "CANCELLED(c@)")))
  (org-log-done 'time)                  ; CLOSED stamp; my/org-archive-done reads it
  (org-log-into-drawer t)
  ;; Story points, not time: Effort would read "5" as 5 minutes.
  (org-global-properties '(("POINTS_ALL" . "1 2 3 5 8 13 21 34 55 89 144 233")))
  (org-columns-default-format "%50ITEM %TODO %POINTS(Pts){+} %TAGS")
  (org-link-abbrev-alist
   '(("jira" . "https://warthogs.atlassian.net/browse/%s")
     ("gh" . my/org-gh-url)))
  (org-outline-path-complete-in-steps nil)
  (org-refile-use-outline-path 'file)
  (org-refile-allow-creating-parent-nodes 'confirm)
  (org-export-with-smart-quotes t)
  (org-refile-targets '(("gtd.org" :maxlevel . 3)))
  ;; C-c C-w in the capture buffer files the item under any gtd.org heading.
  (org-capture-templates
   '(("c" "Capture" entry (file "inbox.org")
      "* TODO %?\n%U\n%i")
     ;; Keep an org-link to the thing we are working with.
     ("r" "Capture with reference" entry (file "inbox.org")
      "* TODO %?\n%U\n%i\n%a")))
  (org-agenda-prefix-format
   '((agenda . " %i %-12:c%?-12t% s%(my/org-points-label)")
     (todo . " %i %-12:c%(my/org-points-label)")
     (tags . " %i %-12:c%(my/org-points-label)")
     (search . " %i %-12:c")))
  ;; Common work-item workflows (agenda key / key in gtd.org):
  ;;   Change state    t / C-c C-t     PAUSED and WAITING prompt for a reason note
  ;;   Log progress    z / C-c C-z     note goes into the item's LOGBOOK
  ;;   Size it         C-c C-x p, POINTS (both)   Fibonacci; T-shirt label derived
  ;;   Add a link      C-c C-l in gtd.org         e.g. jira:OEM-1234, gh:owner/repo#88
  ;;   Deadline        C-c C-d (both)
  ;;   Tags            : / C-c C-q
  ;;   Refile          C-c C-w (both; also from a capture buffer)
  ;;   Open the item   RET (this window) / TAB (other window)
  ;;   Day's log       l in the agenda shows state changes and closed items
  ;;   Weekly report   C-c n w (my/org-week-digest), then archive:
  ;;   Archive         M-x my/org-archive-done in gtd.org; avoid $ in the
  ;;                   agenda, which skips the archive/gtd-YYYY.org month layout
  ;;   Points total    C-c C-x C-c (column view) on a parent in gtd.org
  (org-agenda-custom-commands
   `(("w" "Work board" ,@(my/org-board "+work"))
     ("p" "Personal board" ,@(my/org-board "+personal"))
     ("i" "Inbox"
      ((tags "LEVEL=1" ((org-agenda-files '("inbox.org"))
                        (org-agenda-overriding-header "Inbox")))))))
  ;; Looks. Each setting is a variable, so it costs no redraw work.
  (org-ellipsis " ▾")
  (org-pretty-entities t)               ; \alpha -> α, a_b -> subscript
  (org-startup-indented t)              ; org-indent-mode
  :hook ((org-mode . visual-line-mode)  ; wrap lines at word breaks
         (org-mode . flyspell-mode))
  :config
  (require 'oc-csl)                     ; citation support
  (add-to-list 'org-export-backends 'md)
  ;; Follow file links in the same window.
  (setf (cdr (assoc 'file org-link-frame-setup)) 'find-file))

(defun my/org-week-start (&optional time)
  "Return the time of Monday 00:00 in the week of TIME (default now)."
  (let ((d (decode-time time)))
    (encode-time (list 0 0 0
                       (- (decoded-time-day d) (mod (1- (decoded-time-weekday d)) 7))
                       (decoded-time-month d) (decoded-time-year d)))))

(defun my/org-archive-done (&optional before)
  "Archive finished item trees in this file that closed before BEFORE.
BEFORE defaults to the start of this week, so the weekly digest still
sees this week's items.  An item tree is finished when its root is
DONE or CANCELLED, its parent is not a task, and no task below it is
open.  Each tree goes to archive/<file>-YYYY.org under a YYYY-MM
heading taken from its CLOSED date."
  (interactive)
  (let ((before (or before (my/org-week-start)))
        (base (file-name-base (buffer-file-name))))
    (make-directory "archive" t)
    (org-map-entries
     (lambda ()
       (let* ((closed (org-entry-get nil "CLOSED"))
              (time (and closed (org-time-string-to-time closed))))
         (when (and time
                    (time-less-p time before)
                    (not (save-excursion (and (org-up-heading-safe) (org-get-todo-state))))
                    (save-excursion
                      (let ((end (save-excursion (org-end-of-subtree t t))))
                        (forward-line)
                        (not (re-search-forward org-not-done-heading-regexp end t)))))
           (let ((org-archive-location
                  (format-time-string (concat "archive/" base "-%Y.org::* %Y-%m") time)))
             (org-archive-subtree))
           (setq org-map-continue-from (point)))))
     "/DONE|CANCELLED" 'file)))

(defun my/org-week-digest (&optional since)
  "Show logbook lines of :work: items since SINCE, grouped by item.
SINCE defaults to the start of this week.  Use it to write the weekly
report; agenda log mode cannot do this because it skips notes added
with `org-add-note'."
  (interactive)
  (let* ((since (or since (my/org-week-start)))
         (items
          (delq nil
                (org-map-entries
                 (lambda ()
                   (when-let* ((lines (my/org--logbook-since since)))
                     (cons (string-trim
                            (format "%s %s %s" (or (org-get-todo-state) "")
                                    (org-get-heading t t t t)
                                    (string-trim (my/org-points-label))))
                           lines)))
                 "+work" 'agenda))))
    (with-current-buffer (get-buffer-create "*Week digest*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (org-mode)
        (insert (format-time-string "#+title: Work since %F\n\n" since))
        (dolist (item items)
          (insert "* " (car item) "\n")
          (dolist (line (cdr item)) (insert "- " line "\n"))))
      (goto-char (point-min))
      (pop-to-buffer (current-buffer)))))

(defun my/org--logbook-since (since)
  "Return this entry's logbook items stamped at or after SINCE, oldest first."
  (save-excursion
    (org-back-to-heading t)
    (let ((end (save-excursion (outline-next-heading) (point))))
      (when (re-search-forward
             "^[ \t]*:LOGBOOK:[ \t]*\n\\(\\(?:.*\n\\)*?\\)[ \t]*:END:" end t)
        (let (out)
          (dolist (item (split-string (string-trim (match-string-no-properties 1))
                                      "\n[ \t]*- " t))
            (setq item (replace-regexp-in-string
                        "[ \t]*\\(?:\\\\\\\\\\)?\n[ \t]*" " "
                        (string-remove-prefix "- " item)))
            (when (and (string-match org-ts-regexp-inactive item)
                       (not (time-less-p (org-time-string-to-time (match-string 0 item))
                                         since)))
              (push item out)))
          out)))))

;; Org link abbrev: gh:owner/repo#88 -> the issue or PR page.
(defun my/org-gh-url (tag)
  (concat "https://github.com/" (string-replace "#" "/issues/" tag)))

;; Story-point sizing per OE056; T-shirt sizes map 1:1 from 8 points up.
(defconst my/org-tshirt-sizes
  '(("8" . "XXS") ("13" . "XS") ("21" . "S") ("34" . "M") ("55" . "L")
    ("89" . "XL") ("144" . "XXL") ("233" . "XXXL")))

(defun my/org-points-label ()
  "Return \"[5] \" or \"[34 M] \" for the entry at point, padded to align."
  (let* ((pts (org-entry-get nil "POINTS"))
         (size (cdr (assoc pts my/org-tshirt-sizes))))
    (format "%-11s" (cond (size (format "[%s %s]" pts size))
                          (pts (format "[%s]" pts))
                          (t "")))))

;; Needs hunspell and its en_US dictionary on PATH, or flyspell-mode fails.
(setq ispell-program-name "hunspell"
      ispell-dictionary "en_US")

;; --- Org-roam ----------------------------------------------------------------

(use-package org-roam
  :ensure t
  :custom
  (org-roam-directory "~/Documents/org-roam/")
  (org-roam-dailies-capture-templates
   '(("d" "log" entry "* %<%H:%M> %?"
      :target (file+head "%<%Y-%m-%d>.org"
                "#+title: %<%Y-%m-%d>\n"))))
  (org-roam-capture-templates
   '(("c" "concept" plain "%?"
      :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                         "#+title: ${title}\n#+filetags: :concept:\n")
      :unnarrowed t)
     ("l" "literature" plain "* Notes\n%?"
      :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                         ":PROPERTIES:\n:ROAM_REFS: ${ref}\n:END:\n#+title: ${title}\n#+filetags: :literature:\n")
       :unnarrowed t)))
  (org-roam-node-display-template
   (concat "${title:*} " (propertize "${tags:10}" 'face 'org-tag)))
  :config
  (org-roam-db-autosync-mode)
  ;; Dedicated side window for backlinks
  (add-to-list 'display-buffer-alist
               '("\\*org-roam\\*"
                 (display-buffer-in-side-window)
                 (side . right)
                 (window-width . 0.4)
                 (window-height . fit-window-to-buffer))))

(provide 'config-org)
