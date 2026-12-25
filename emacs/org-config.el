;;; org-config.el --- Org mode configuration  -*- lexical-binding: t -*-
;;;
;;; Commentary:
;;; Org agenda, capture, org-roam, org-download.
;;;
;;; Code:

;; The defvars below are the personal knobs. Set them in local.el (loaded
;; before this file, see init.el) to override the defaults.

(defvar my-org-directory (expand-file-name "~/org")
  "Main directory for org files.")

(defvar my-org-notes-file (expand-file-name "notes.org" my-org-directory)
  "Default file for org notes.")

(defvar my-org-capture-templates-file
  (expand-file-name "capture-templates" user-emacs-directory)
  "File containing org capture templates.")

(defvar my-org-read-tag "read"
  "Tag for the reading list, used by link triage and agenda commands.")

(defvar my-org-todo-keyword-faces nil
  "Extra `org-todo-keyword-faces' entries, for keywords set per file.")

(defvar my-org-work-files nil
  "Org files or directories for billable work, kept outside `my-org-directory'.
They join the agenda files, and the Work agenda command reads only these.")

(use-package org
  :ensure nil
  :mode ("\\.org\\'" . org-mode)
  :hook ((org-mode . org-fold-hide-block-all)
         (org-mode . visual-line-mode)
         (org-mode . abbrev-mode)
         (org-mode . (lambda () (electric-indent-local-mode -1))))
  :bind (("C-c l"       . org-store-link)
         ("C-c c"       . org-capture)
         ("C-c a"       . org-agenda)
         ("C-c b"       . org-switchb)
         ("C-c C-w"     . org-refile)
         ("C-c j"       . org-clock-goto)
         ("C-c C-x C-o" . org-clock-out))
  :custom
  ;; Directories and files
  (org-directory my-org-directory)
  (org-default-notes-file my-org-notes-file)

  ;; Scan the org directory at agenda-build time, not at load time.
  ;; This picks up new .org files without requiring a restart.
  (org-agenda-files (cons my-org-directory my-org-work-files))

  ;; Capture templates
  (org-capture-templates
   (when (file-exists-p my-org-capture-templates-file)
     (ao/read-from-file my-org-capture-templates-file)))

  ;; TODO keywords
  (org-todo-keywords
   '((sequence "TODO(t)" "IN-PROGRESS(i)" "WAITING(w)" "|" "DONE(d)" "CANCELLED(c)")))

  ;; Per-keyword colors for keywords defined in #+SEQ_TODO lines. Inherit
  ;; theme faces instead of hardcoding hex, so the palette follows the theme.
  (org-todo-keyword-faces my-org-todo-keyword-faces)

  ;; Refile across all agenda files, up to 3 levels deep.
  ;; Not `org-agenda-files' directly: claude-sessions.org is generated and lives
  ;; in the org directory, so it is an agenda file, and nothing should ever be
  ;; refiled into a file that gets rewritten wholesale.
  (org-refile-targets '((ao/refile-files :maxlevel . 3)))
  ;; projects.org keeps each entry's background under a *** Context
  ;; sub-heading; those are notes, not places to refile into.
  (org-refile-target-verify-function #'ao/refile-target-p)
  (org-refile-use-outline-path 'file)
  (org-outline-path-complete-in-steps nil)

  ;; Behavior
  (org-reverse-note-order t)
  (org-hide-emphasis-markers t)
  (org-support-shift-select t)
  (org-pretty-entities t)
  (org-return-follows-link t)
  (org-catch-invisible-edits 'show-and-error)

  ;; Startup
  (org-startup-folded 'content)
  (org-startup-indented t)

  ;; Appearance — org-modern-star replaces heading stars with Unicode glyphs,
  ;; so org-hide-leading-stars is not needed (org-modern handles that itself).
  (org-cycle-separator-lines 0)

  ;; Logging
  (org-log-done 'time)
  (org-log-into-drawer "HISTORY")
  ;; A repeating entry marked DONE goes back to TODO. Without this it goes
  ;; back to the first keyword of the file's #+TODO line, which may be a
  ;; backlog state.
  (org-todo-repeat-to-state "TODO")

  ;; Clocking: C-c C-x C-i on an entry, or I in the agenda. A running clock
  ;; and the clock history survive a restart. After 15 idle minutes org asks
  ;; whether to keep or drop that time. CLOCK lines go to :LOGBOOK:, apart
  ;; from the state notes in :HISTORY:.
  (org-clock-persist t)
  (org-clock-in-resume t)
  (org-clock-idle-time 15)
  (org-clock-into-drawer "LOGBOOK")
  (org-clock-out-remove-zero-time-clocks t)
  (org-clock-mode-line-total 'today)
  (org-clock-report-include-clocking-task t)

  ;; Export
  (org-export-coding-system 'utf-8)

  ;; Agenda
  (org-agenda-start-with-log-mode nil)
  (org-agenda-window-setup 'current-window)
  ;; Tighter agenda layout: no blank lines between blocks, Unicode separator line
  (org-agenda-compact-blocks t)
  (org-agenda-block-separator ?─)
  ;; Right-align tags at column 80
  (org-agenda-tags-column -80)

  ;; Time grid: show hours 8-20 with Unicode separators
  (org-agenda-time-grid
   '((daily today require-timed)
     (800 1000 1200 1400 1600 1800 2000)
     " ┄┄┄┄┄ " "┄┄┄┄┄┄┄┄┄┄┄┄┄┄┄"))
  (org-agenda-current-time-string "◀── now")
  ;; A repeating entry shows only on its current date, not on every future
  ;; repeat in multi-day views. Once it is marked DONE it moves to the next
  ;; date and stays hidden until then. For an early reminder, give it a
  ;; DEADLINE with a lead time, e.g. <2026-01-01 +1m -3d>.
  (org-agenda-show-future-repeats nil)
  ;; Entries tagged :maintenance: show in no view until they are due.
  (org-agenda-skip-function-global #'ao/agenda-skip-maintenance-until-due)

  ;; Custom agenda commands
  (org-agenda-custom-commands
   `(("d" "Dashboard"
      ((ao/dashboard-upcoming-block)
       (tags-todo ,(concat "+" my-org-read-tag)
                  ((org-agenda-overriding-header "Reading list (top 5)")
                   (org-agenda-sorting-strategy '(todo-state-up priority-down))
                   (org-agenda-max-entries 5)))
       (tags-todo ,(concat "-" my-org-read-tag)
                  ((org-agenda-overriding-header "Active TODOs (top 5 by latest update)")
                   (org-agenda-sorting-strategy '(tsia-down))
                   (org-agenda-skip-function
                    '(org-agenda-skip-entry-if 'regexp "^[ \t]*:STYLE:[ \t]+habit"))
                   (org-agenda-max-entries 5)))))
     ("l" "Reading list" tags-todo ,my-org-read-tag)
     ;; Habits (STYLE: habit in habits.org). Only today's line is shown, with
     ;; the consistency graph; `org-habit-graph-column' sets where it starts.
     ("h" "Habits"
      ((agenda "" ((org-agenda-span 1)
                   (org-agenda-entry-types '(:scheduled))
                   (org-agenda-time-grid nil)
                   (org-agenda-format-date "%A %-e %B %Y")
                   (org-agenda-skip-function
                    '(org-agenda-skip-entry-if 'notregexp "^[ \t]*:STYLE:[ \t]+habit"))
                   (org-agenda-overriding-header "\nHabits\n")))))
     ("u" "Upcoming (next 14 days)"
      ((agenda "" ((org-agenda-span 14)
                   (org-agenda-start-on-weekday nil)
                   (org-agenda-show-all-dates nil)
                   (org-deadline-warning-days 0)
                   (org-agenda-entry-types '(:scheduled :deadline :timestamp))
                   (org-agenda-time-grid nil)
                   (org-agenda-overriding-header "\nUpcoming (+14d)\n")))))
     ("t" "All active TODOs"
      ((todo "TODO|IN-PROGRESS|WAITING"
             ((org-agenda-overriding-header "\nActive TODOs\n")
              (org-agenda-skip-function
               '(org-agenda-skip-entry-if 'regexp "^[ \t]*:STYLE:[ \t]+habit"))))))
     ;; Claude Code sessions. These entries carry no TODO keyword, so they show
     ;; up in no other command here. Grouped by the PROJECT property rather than
     ;; by tags, since org tags cannot contain the hyphen in e.g. my-project.
     ("S" "Claude sessions by project"
      tags "SESSION<>\"\""
      ((org-super-agenda-groups '((:auto-property "PROJECT")))
       (org-agenda-sorting-strategy '(user-defined-down))
       (org-agenda-cmp-user-defined #'ao/agenda-cmp-updated)
       (org-agenda-prefix-format '((tags . "  ")))
       (org-agenda-overriding-header "Claude sessions")))
     ;; Open entries with a NEXT: line in their body, grouped by parent heading
     ;; (the project in projects.org), with the NEXT: text shown under each one.
     ;; PAUSED means "someday": it stays in the file but not in this view.
     ;; The category column tells work (CATEGORY property) from personal and
     ;; OSS entries (file name) when two files share a parent heading name.
     ("p" "Pick up (entries with a NEXT: line)"
      alltodo ""
      ((org-agenda-skip-function #'ao/agenda-skip-for-pickup)
       (org-super-agenda-groups '((:auto-parent t)))
       (org-agenda-prefix-format '((todo . "  %-10c")))
       (org-agenda-finalize-hook '(ao/agenda-insert-next-actions))
       (org-agenda-overriding-header "Pick up")))
     ;; Billable work, from `my-org-work-files' only: today, the next 14
     ;; days of deadlines and scheduled items, and the open entries with a
     ;; NEXT: line. Time goes to Toggl, not to org clocks.
     ("w" "Work"
      ((agenda "" ((org-agenda-span 1)
                   (org-agenda-format-date "%A %-e %B %Y")
                   (org-agenda-overriding-header "\nWork today\n")))
       (agenda "" ((org-agenda-span 14)
                   (org-agenda-start-day "+1d")
                   (org-agenda-start-on-weekday nil)
                   (org-agenda-show-all-dates nil)
                   (org-deadline-warning-days 0)
                   (org-agenda-entry-types '(:deadline :scheduled))
                   (org-agenda-time-grid nil)
                   (org-agenda-overriding-header "\nNext 14 days\n")))
       (alltodo "" ((org-agenda-skip-function #'ao/agenda-skip-for-pickup)
                    (org-agenda-prefix-format '((todo . "  %-10c")))
                    (org-agenda-overriding-header "\nPick up\n"))))
      ((org-agenda-files ',my-org-work-files)
       (org-agenda-finalize-hook '(ao/agenda-insert-next-actions))))
     ;; Weekly review over every agenda file, work included: the two capture
     ;; inboxes, open entries with no NEXT: line and no date (stuck, so they
     ;; show nowhere else), WAITING entries, the next 14 days, and entries
     ;; closed over 30 days ago (mark with m, archive with B $).
     ("r" "Weekly review"
      ((alltodo "" ((org-agenda-skip-function
                     '(ao/agenda-skip-unless-under '("Tasks to be reviewed" "Inbox")))
                    (org-agenda-prefix-format '((todo . "  %-10c")))
                    (org-agenda-overriding-header "\nInboxes: refile, date or drop\n")))
       (alltodo "" ((org-agenda-skip-function #'ao/agenda-skip-unless-stuck)
                    (org-agenda-prefix-format '((todo . "  %-10c")))
                    (org-agenda-overriding-header "\nStuck: add a NEXT: line, PAUSE or cancel\n")))
       (todo "WAITING" ((org-agenda-prefix-format '((todo . "  %-10c")))
                        (org-agenda-overriding-header "\nWaiting\n")))
       (agenda "" ((org-agenda-span 14)
                   (org-agenda-start-on-weekday nil)
                   (org-agenda-show-all-dates nil)
                   (org-deadline-warning-days 0)
                   (org-agenda-entry-types '(:deadline :scheduled))
                   (org-agenda-time-grid nil)
                   (org-agenda-overriding-header "\nNext 14 days\n")))
       (tags "CLOSED<\"<-30d>\"/DONE|MERGED|CANCELLED"
             ((org-agenda-prefix-format '((tags . "  %-10c")))
              (org-agenda-overriding-header "\nArchive: closed over 30 days ago\n"))))
      ((org-agenda-finalize-hook '(ao/agenda-insert-next-actions))))
     ("A" "Daily agenda and top priority tasks"
      ((agenda "" ((org-agenda-span 1)
                   ;; 0 would ignore per-entry lead times. With 1, a
                   ;; DEADLINE with a -Nd cookie shows N days early.
                   (org-deadline-warning-days 1)
                   (org-scheduled-past-days 0)
                   (org-agenda-day-face-function (lambda (date) 'org-agenda-date))
                   (org-agenda-format-date "%A %-e %B %Y")
                   (org-agenda-skip-function
                    '(org-agenda-skip-entry-if 'todo 'done))
                   (org-agenda-overriding-header "\nToday's agenda\n")))
       (agenda "" ((org-agenda-start-on-weekday 1)
                   (org-agenda-span 14)
                   (org-agenda-show-all-dates nil)
                   (org-deadline-warning-days 365)
                   (org-agenda-entry-types '(:scheduled :deadline))
                   (org-agenda-time-grid nil)
                   (org-agenda-overriding-header "\nUpcoming (+14d)\n")))))))

  :config
  (add-to-list 'org-modules 'org-habit t)
  (add-to-list 'org-modules 'org-protocol t) ; browser capture via org-protocol://
  (org-clock-persistence-insinuate)          ; see `org-clock-persist' above

  ;; org-habit: show habits only on today's agenda line; keep graph narrow.
  ;; Undone habits show with the `!' glyph and leave the agenda once marked DONE,
  ;; so an empty day agenda means done for the day. In the agenda, `K' toggles
  ;; habits off/on and `C-u K' shows the graphs of habits already done today.
  ;; A missed habit keeps its old SCHEDULED date, so it would be dropped by the
  ;; `org-scheduled-past-days' 0 in the "A" day block. Habits use this value
  ;; instead, so an overdue habit stays on today's agenda until it is done.
  (setq org-habit-show-habits-only-for-today t
        org-habit-scheduled-past-days 10000
        org-habit-graph-column 50
        org-habit-preceding-days 14
        org-habit-following-days 7)

  ;; Source block abbrev: type "bgs" + SPC to insert a src block
  (define-abbrev org-mode-abbrev-table "bgs" ""
    (lambda ()
      (let ((lang (read-string "Language: " "emacs-lisp")))
        (insert (format "#+begin_src %s\n\n#+end_src" lang))
        (forward-line -1)
        (end-of-line)))))

;; ============================================================================
;; Close structure blocks completed from "#+begin_"
;;
;; Org's pcomplete offers the opening line only, so completing "#+begin_src"
;; leaves the block unterminated. Add the matching "#+end_" line. Point stays
;; on the begin line when the completion left a trailing space (src and export
;; take an argument), otherwise it moves into the empty body.
;; ============================================================================

(defun ao/org-close-structure-block (&rest _)
  "Terminate a bare \"#+begin_\" line at point with its \"#+end_\" line."
  (when (and (derived-mode-p 'org-mode) (not buffer-read-only) (eolp))
    (let ((case-fold-search t) indent name argp)
      (when (save-excursion
              (beginning-of-line)
              (when (looking-at "\\([ \t]*\\)#\\+begin_\\([a-zA-Z]+\\)\\([ \t]*\\)$")
                (setq indent (match-string 1)
                      name (downcase (match-string 2))
                      argp (not (string-empty-p (match-string 3))))
                t))
        ;; An unterminated block parses as a paragraph, a closed one as a
        ;; block element. Checking this clobbers the match data, hence the
        ;; captures above.
        (when (eq 'paragraph (org-element-type (org-element-at-point)))
          (save-excursion
            (end-of-line)
            (insert "\n" indent "\n" indent "#+end_" name))
          ;; With an argument to type, stay put. Otherwise go to the body.
          (unless argp
            (forward-line 1)
            (end-of-line)))))))

(dolist (cmd '(completion-at-point completion-preview-insert choose-completion))
  (advice-add cmd :after #'ao/org-close-structure-block))

;; ============================================================================
;; REVIEW becomes DONE when its last checkbox is ticked
;;
;; REVIEW means "closed, but the close should be checked". The checks are the
;; entry's checkboxes, so ticking the last one is the confirmation. Only the
;; entry's own body counts, not child headings. Open entries are left alone:
;; an ONGOING entry with every box ticked may still have work in its NEXT: line.
;; `org-checkbox-statistics-hook' runs after every tick, with or without a [/]
;; cookie in the heading.
;; ============================================================================

(defun ao/review-done-when-checked ()
  "Mark the REVIEW entry at point DONE once every checkbox in it is ticked.
Add a CLOSED stamp unless the entry already has one."
  (save-excursion
    (when (and (derived-mode-p 'org-mode)
               (ignore-errors (org-back-to-heading t) t)
               (equal (org-get-todo-state) "REVIEW"))
      (let ((end (save-excursion (outline-next-heading) (point)))
            (boxes 0) (open 0))
        (save-excursion
          (while (re-search-forward
                  "^[ \t]*\\(?:[-+*]\\|[0-9]+[.)]\\)[ \t]+\\[\\([ X-]\\)\\]" end t)
            (setq boxes (1+ boxes))
            (unless (equal (match-string 1) "X")
              (setq open (1+ open)))))
        (when (and (> boxes 0) (= open 0))
          (org-todo "DONE")
          (unless (org-entry-get nil "CLOSED")
            (org-add-planning-info 'closed (org-current-effective-time))))))))

(add-hook 'org-checkbox-statistics-hook #'ao/review-done-when-checked)

;; ============================================================================
;; Claude Code sessions in the agenda
;;
;; Sessions live in claude-sessions.org, written by M-x claude-sessions-org-sync.
;; They are plain entries whose only timestamp sits in the :UPDATED: property,
;; which keeps them out of every todo and date view but also defeats the stock
;; recency sorts: `tsia-down' reads TIMESTAMP_IA, which is nil for a timestamp
;; inside a property drawer, and is day-granular anyway. Hence a comparator.
;; ============================================================================

(defvar claude-sessions-org-file)
(declare-function claude-sessions-org-sync "claude-sessions-org")

;; org-agenda is deferred, so its options are not special variables when this
;; file is compiled, and `let' binds them lexically instead of dynamically.
;; The agenda functions then never see the bindings and silently use the global
;; values. Declaring them special here fixes every `let' below, including the
;; one in `ao/dashboard-upcoming-block'.
(defvar org-agenda-cmp-user-defined)
(defvar org-agenda-entry-types)
(defvar org-agenda-overriding-header)
(defvar org-agenda-prefix-format)
(defvar org-agenda-show-all-dates)
(defvar org-agenda-sorting-strategy)
(defvar org-agenda-span)
(defvar org-agenda-start-on-weekday)
(defvar org-agenda-time-grid)
(defvar org-scheduled-past-days)

(defun ao/refile-files ()
  "Agenda files minus the generated Claude sessions file.
Excluding the file here rather than with `org-refile-target-verify-function'
also drops the file-level target, which that hook never sees."
  (seq-remove (lambda (file)
                (and (boundp 'claude-sessions-org-file)
                     claude-sessions-org-file
                     (equal (expand-file-name file)
                            (expand-file-name claude-sessions-org-file))))
              (org-agenda-files)))

(defun ao/refile-target-p ()
  "Return nil for a heading titled Context, so it is not a refile target."
  (not (equal (org-get-heading t t t t) "Context")))

(defun ao/agenda-updated-time (entry)
  "Return the :UPDATED: time of agenda line ENTRY in seconds, or nil."
  (when-let* ((marker (or (get-text-property 0 'org-hd-marker entry)
                          (get-text-property 0 'org-marker entry)))
              (value (org-entry-get marker "UPDATED")))
    (ignore-errors (org-time-string-to-seconds value))))

(defun ao/agenda-cmp-updated (a b)
  "Compare agenda entries A and B by :UPDATED:, most recent first.
Returns +1, -1 or nil as `org-agenda-cmp-user-defined' requires."
  (let ((ta (ao/agenda-updated-time a))
        (tb (ao/agenda-updated-time b)))
    (cond ((and ta tb) (cond ((> ta tb) +1)
                             ((< ta tb) -1)))
          (ta +1)
          (tb -1))))

(defun ao/entry-next-action (pom)
  "Return the last NEXT: line in the body of the entry at POM, or nil."
  (org-with-point-at pom
    (org-back-to-heading t)
    (let ((end (save-excursion (outline-next-heading) (point)))
          next)
      (while (re-search-forward "^NEXT:.*$" end t)
        (setq next (match-string-no-properties 0)))
      next)))

(defun ao/agenda-skip-maintenance-until-due ()
  "Skip entries tagged maintenance while their SCHEDULED date is in the future.
These entries track jobs that run by themselves, and each run moves the
date forward. They need attention only when the date is today or past,
which means a run was missed."
  (when-let* (((member "maintenance" (org-get-tags nil t)))
              (time (org-get-scheduled-time (point)))
              ((> (time-to-days time) (org-today))))
    (save-excursion (outline-next-heading) (point))))

(defun ao/agenda-skip-unless-next ()
  "Skip agenda entries whose body has no NEXT: line."
  (unless (ao/entry-next-action (point))
    (save-excursion (outline-next-heading) (point))))

(declare-function org-agenda-skip-entry-if "org-agenda")
(declare-function org-up-heading-safe "org")

(defun ao/agenda-skip-for-pickup ()
  "Skip PAUSED entries and entries whose body has no NEXT: line."
  (or (org-agenda-skip-entry-if 'todo '("PAUSED"))
      (ao/agenda-skip-unless-next)))

(defun ao/agenda-skip-unless-stuck ()
  "Keep only stuck entries: not PAUSED, no NEXT: line, no date.
A SCHEDULED, DEADLINE or active timestamp already puts an entry in the
agenda, so a dated entry is not stuck."
  (or (org-agenda-skip-entry-if 'todo '("PAUSED"))
      (org-agenda-skip-entry-if 'scheduled 'deadline 'timestamp)
      (when (ao/entry-next-action (point))
        (save-excursion (outline-next-heading) (point)))))

(defun ao/agenda-skip-unless-under (titles)
  "Skip agenda entries whose parent heading is not one of TITLES."
  (unless (save-excursion
            (and (org-up-heading-safe)
                 (member (org-get-heading t t t t) titles)))
    (save-excursion (outline-next-heading) (point))))

(defun ao/agenda-insert-next-actions ()
  "Insert the NEXT: line of each agenda entry on the line below it."
  (let ((inhibit-read-only t))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let ((next (when-let* ((marker (get-text-property (point) 'org-hd-marker)))
                      (ao/entry-next-action marker))))
          (forward-line 1)
          (when next
            (insert "      " (propertize next 'face 'shadow) "\n")))))))

(defun ao/session-projects ()
  "Return the distinct :PROJECT: values in `claude-sessions-org-file'."
  (require 'claude-sessions-org)
  (unless (file-readable-p claude-sessions-org-file)
    (user-error "No session file yet; run M-x claude-sessions-org-sync"))
  (let (projects)
    (with-temp-buffer
      (insert-file-contents claude-sessions-org-file)
      (let ((org-inhibit-startup t)
            (org-mode-hook nil))
        (org-mode))
      (org-map-entries
       (lambda ()
         (when-let* ((project (org-entry-get nil "PROJECT")))
           (cl-pushnew project projects :test #'equal)))))
    (sort projects (lambda (a b) (string-lessp (downcase a) (downcase b))))))

(defun ao/sessions-for-project (project)
  "Show Claude Code sessions for PROJECT, most recent first."
  (interactive (list (completing-read "Project: " (ao/session-projects) nil t)))
  (let ((org-agenda-sorting-strategy '(user-defined-down))
        (org-agenda-cmp-user-defined #'ao/agenda-cmp-updated)
        (org-agenda-prefix-format '((tags . "  ")))
        (org-agenda-overriding-header (format "Sessions: %s" project)))
    (org-tags-view nil (format "PROJECT=\"%s\"" project))))

;; Dashboard: upcoming agenda block that always inserts its section header.
;; An (agenda "") block silently omits its overriding-header when it produces
;; no entries; this wrapper inserts the header unconditionally.
(defun ao/dashboard-upcoming-block (&optional _match)
  "14-day deadline/scheduled block: always shows its header even when empty."
  (let ((org-agenda-span 14)
        (org-agenda-start-on-weekday nil)
        (org-agenda-show-all-dates nil)
        (org-deadline-warning-days 0)
        (org-scheduled-past-days 0)
        (org-agenda-entry-types '(:deadline :scheduled))
        (org-agenda-time-grid nil)
        (org-agenda-overriding-header nil))
    (let ((inhibit-read-only t))
      (goto-char (point-max))
      (insert "Upcoming (14 days)\n"))
    (let ((before (point-max)))
      (org-agenda-list)
      (when (= (point-max) before)
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert "  (no items)\n"))))))

;; ============================================================================
;; Link triage — the "t" capture template fills :URL: from the clipboard
;; automatically when it looks like a link, untagged. Running
;; `ao/org-triage-links' (by hand, or via the timer below) classifies each
;; untagged link TODO in tasks.org by regex on its URL: arxiv -> paper
;; (title/author/venue/year fetched from the arXiv API, filed into
;; papers.org), youtube/vimeo -> video, anything else -> `my-org-read-tag'.
;; Video and reading-list entries are just tagged in place.
;; ============================================================================

(require 'xml)

(defun ao/clipboard-url-or-nil ()
  "Return the current kill if it looks like a URL, else nil.
Used by the \"t\" capture template so a plain task capture does not pick up
unrelated clipboard text as a bogus :URL: property."
  (let ((s (ignore-errors (current-kill 0 t))))
    (and s (string-match-p "\\`https?://" s) s)))

(defun ao/arxiv-id-from-url (url)
  "Return the arxiv id in URL, or nil if URL is not an arxiv link."
  (when (and url (string-match "arxiv\\.org/\\(?:abs\\|pdf\\)/\\([0-9]+\\.[0-9]+\\)" url))
    (match-string 1 url)))

(defun ao/arxiv-fetch-metadata (id)
  "Fetch title, authors and year for arxiv ID from the arXiv API."
  (let ((buf (url-retrieve-synchronously
              (format "https://export.arxiv.org/api/query?id_list=%s" id)
              t t 15)))
    (unless buf
      (error "No response fetching arxiv metadata for %s" id))
    (unwind-protect
        (with-current-buffer buf
          (goto-char (point-min))
          (re-search-forward "\n\n")
          (let* ((feed (car (xml-parse-region (point) (point-max))))
                 (entry (car (xml-get-children feed 'entry))))
            (unless entry
              (error "No entry in arxiv response for %s" id))
            (list
             :title (xml-substitute-special
                     (string-trim (car (xml-node-children (car (xml-get-children entry 'title))))))
             :authors (mapconcat
                       (lambda (author)
                         (car (xml-node-children (car (xml-get-children author 'name)))))
                       (xml-get-children entry 'author)
                       ", ")
             :year (let ((published (car (xml-node-children (car (xml-get-children entry 'published))))))
                     (and published (substring published 0 4))))))
      (kill-buffer buf))))

(defun ao/org-file-under (file heading)
  "Return a marker at HEADING (top level) in FILE, creating both if needed."
  (with-current-buffer (find-file-noselect file)
    (goto-char (point-min))
    (unless (re-search-forward (format "^\\* %s$" (regexp-quote heading)) nil t)
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (insert (format "* %s\n" heading)))
    (point-marker)))

(defun ao/org-take-subtree ()
  "Delete the subtree at point and return its text.
Deliberately avoids `org-cut-subtree': that cuts with `kill-region', which
appends to the previous kill entry once `last-command' is `kill-region'.
Called in a loop, the kill then accumulates every subtree cut so far and
`org-paste-subtree' re-inserts the whole pile each time."
  (org-back-to-heading t)
  (let* ((beg (point))
         (end (save-excursion (org-end-of-subtree t t) (point)))
         (text (buffer-substring-no-properties beg end)))
    (delete-region beg end)
    text))

(defun ao/org-triage-paper-entry (marker papers-file)
  "Fill arxiv metadata for the paper entry at MARKER, then file it under PAPERS-FILE."
  (let ((subtree
         (with-current-buffer (marker-buffer marker)
           (goto-char marker)
           (let* ((url (org-entry-get nil "URL"))
                  (id (ao/arxiv-id-from-url url)))
             (unless id
               (user-error "No arxiv id in URL: %s" url))
             (let ((meta (ao/arxiv-fetch-metadata id)))
               (org-edit-headline (plist-get meta :title))
               (org-entry-put marker "AUTHOR" (plist-get meta :authors))
               (org-entry-put marker "VENUE" "arXiv")
               (org-entry-put marker "YEAR" (plist-get meta :year))
               (org-entry-put marker "DOI" (format "https://arxiv.org/abs/%s" id))))
           (goto-char marker)
           (ao/org-take-subtree))))
    (let ((target (ao/org-file-under papers-file "Papers")))
      (with-current-buffer (marker-buffer target)
        (goto-char target)
        (end-of-line)
        (newline)
        ;; Pass the text explicitly; never read it back from the kill ring.
        (org-paste-subtree 2 subtree)
        (save-buffer)))))

(defun ao/classify-link-url (url)
  "Return the tag for URL: \"paper\", \"video\" or `my-org-read-tag'."
  (cond
   ((string-match-p "arxiv\\.org/" url) "paper")
   ((string-match-p "\\(?:youtube\\.com\\|youtu\\.be\\|vimeo\\.com\\)/" url) "video")
   (t my-org-read-tag)))

(defun ao/org-triage-links ()
  "Classify untagged link TODOs in tasks.org and tag or file them.
Papers get arxiv metadata filled in and are moved into papers.org; video and
reading-list entries are just tagged in place. Logs rather than stops on an entry
that fails."
  (interactive)
  (let* ((tasks-file (expand-file-name "tasks.org" my-org-directory))
         (papers-file (expand-file-name "papers.org" my-org-directory))
         (buf (find-file-noselect tasks-file))
         (markers (with-current-buffer buf
                    (delq nil
                          (org-map-entries
                           (lambda ()
                             (when (and (equal (org-get-todo-state) "TODO")
                                        (not (string= (or (org-entry-get nil "URL") "") ""))
                                        (not (org-get-tags nil t)))
                               (point-marker)))
                           nil 'file))))
         (done 0) (failed 0))
    (dolist (marker markers)
      (condition-case err
          (progn
            (with-current-buffer (marker-buffer marker)
              (goto-char marker)
              (let* ((url (org-entry-get nil "URL"))
                     (tag (ao/classify-link-url url)))
                (org-set-tags (list tag))
                (when (equal tag "paper")
                  (ao/org-triage-paper-entry marker papers-file))))
            (cl-incf done))
        (error (cl-incf failed)
               (message "ao/org-triage-links: failed at %s: %s"
                        marker (error-message-string err)))))
    (with-current-buffer buf (save-buffer))
    (message "ao/org-triage-links: %d tagged, %d failed" done failed)))

;; DEPRECATED: automatic timer, disabled after real-data testing turned up
;; entries messier than the synthetic fixtures covered. Run `M-x
;; ao/org-triage-links' by hand for now.
;; (run-with-timer 60 (* 6 60 60) #'ao/org-triage-links)

;; ============================================================================
;; org-crypt — encrypt the body of headings tagged :crypt: on every save
;; Usage: org-decrypt-entry (read or edit), then save to encrypt again
;; ============================================================================

(use-package org-crypt
  :ensure nil
  :after org
  :custom
  (org-crypt-key "1907F6146D89830D29C730428C7F1826538B9326")
  (org-tags-exclude-from-inheritance '("crypt"))
  (org-crypt-disable-auto-save t)
  :config
  (org-crypt-use-before-save-magic))

;; ============================================================================
;; org-download — drag-and-drop / paste images into org files
;; Images are saved alongside the org file and linked automatically.
;; Usage: org-download-clipboard  (paste from clipboard)
;;        org-download-yank        (yank image URL)
;; ============================================================================

(use-package org-download
  :ensure t
  :after org
  :hook (dired-mode . org-download-enable)
  :custom
  ;; Save images in an ./img/ subdirectory next to the org file
  (org-download-method 'directory)
  (org-download-image-dir "img")
  (org-download-heading-lvl nil)   ; don't nest by heading
  (org-download-timestamp "%Y%m%d_%H%M%S_")
  :bind (:map org-mode-map
              ("C-c i c" . org-download-clipboard)
              ("C-c i y" . org-download-yank)
              ("C-c i s" . org-download-screenshot)))

;; ============================================================================
;; org-roam — personal knowledge base / zettelkasten
;; ============================================================================

;; Problem/fix notes.  The `roam-problem' script (~/.local/bin) writes the same
;; skeleton from a Claude Code session; this is the by-hand path.
(defun ao/roam-capture-problem ()
  "Capture a problem/fix note in the org-roam directory."
  (interactive)
  (org-roam-capture nil "p"))

(use-package org-roam
  :ensure t
  ;; Defer until first roam command — avoids starting the SQLite DB watcher
  ;; on every startup when no roam files are being visited.
  :commands (org-roam-node-find org-roam-node-insert org-roam-buffer-toggle
             org-roam-dailies-capture-today org-roam-dailies-goto-today)
  :custom
  (org-roam-directory (concat my-org-directory "/roam-notes"))
  (org-roam-dailies-directory "daily/")
  (org-roam-dailies-capture-templates
   '(("d" "default" entry "* %U %?"
      :target (file+head "%<%Y-%m-%d>.org" "#+title: %<%Y-%m-%d>\n"))))
  (org-roam-capture-templates
   '(("d" "default" plain "%?"
      :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                         "#+title: ${title}\n")
      :unnarrowed t)
     ;; Fixed skeleton so problem notes stay comparable.  Keep the evidence:
     ;; the command or log lines that proved the cause, and the one that
     ;; proved the fix.
     ("p" "problem / fix" plain
      "* Symptom\n%?\n\n* Environment\n\n* Cause\n\n* Fix\n\n* Verified\n\n* Related\n"
      :target (file+head "%<%Y%m%d%H%M%S>-${slug}.org"
                         "#+title: ${title}\n#+filetags: :problem:\n")
      :unnarrowed t)))
  :bind (("C-c n l" . org-roam-buffer-toggle)
         ("C-c n f" . org-roam-node-find)
         ("C-c n i" . org-roam-node-insert)
         ("C-c n j" . org-roam-dailies-capture-today)
         ("C-c n t" . org-roam-dailies-goto-today)
         ("C-c n p" . ao/roam-capture-problem))
  :config
  (require 'org-roam-dailies)
  (org-roam-db-autosync-mode))

;; ============================================================================
;; org-contacts — address book as org headings with EMAIL/PHONE/BIRTHDAY props
;; Usage: M-x org-contacts  (search)
;;        org-contacts-export-as-vcard
;; Birthdays show in the agenda via a %%(org-contacts-anniversaries) line in
;; contacts.org.
;; ============================================================================

(use-package org-contacts
  :ensure t
  :after org
  :custom
  (org-contacts-files (list (expand-file-name "contacts.org" my-org-directory))))

;; ============================================================================
;; ox-reveal — org export to reveal.js presentations
;; ============================================================================

(use-package ox-reveal
  :defer t)

;; ============================================================================
;; org-modern — replace bullets, TODO keywords, tags with Unicode glyphs
;; ============================================================================

(use-package org-modern
  :ensure t
  :after org
  :custom
  ;; Stars: use a slim unicode bullet instead of asterisks
  (org-modern-star '("◉" "○" "◈" "◇" "▷"))
  ;; TODO keywords: inherit face colours, add padding
  (org-modern-todo t)
  (org-modern-tag t)
  (org-modern-timestamp t)
  (org-modern-priority t)
  (org-modern-block-name t)
  (org-modern-keyword t)
  ;; Table styling
  (org-modern-table t)
  :config
  (global-org-modern-mode))

;; ============================================================================
;; org-super-agenda — group agenda items into labelled sections
;; ============================================================================

(use-package org-super-agenda
  :ensure t
  :after org-agenda
  :custom
  ;; No global grouping — each custom command sets its own org-super-agenda-groups.
  (org-super-agenda-groups nil)
  :config
  (org-super-agenda-mode))

;; ============================================================================
;; Agenda face customizations (modus-vivendi compatible)
;; ============================================================================

(with-eval-after-load 'org-agenda
  ;; Date header: stand out but not too loud
  (set-face-attribute 'org-agenda-date nil
                      :weight 'bold :height 1.05)
  (set-face-attribute 'org-agenda-date-today nil
                      :weight 'bold :height 1.1 :underline t)
  ;; Weekend dates: muted blue-grey to distinguish from weekdays without shouting
  (set-face-attribute 'org-agenda-date-weekend nil
                      :weight 'normal :slant 'italic :foreground "steel blue")
  ;; Make done items clearly de-emphasised
  (set-face-attribute 'org-agenda-done nil
                      :strike-through t))

;; Show empty agenda blocks with a placeholder so the section header is
;; still visible (org-agenda hides empty block bodies otherwise).
(defun ao/agenda-mark-empty-blocks ()
  "Insert \"  (no items)\" under any empty block in the current agenda.
A block is considered empty when its header line is immediately followed
by another block-separator line (or end of buffer)."
  (when (and (eq major-mode 'org-agenda-mode)
             (characterp org-agenda-block-separator))
    (let* ((sep (char-to-string org-agenda-block-separator))
           (sep-re (concat "^" (regexp-quote sep) "+$"))
           (inhibit-read-only t)
           (mark-empty
            (lambda ()
              (let ((header-end (line-end-position)))
                (forward-line 1)
                (when (or (eobp) (looking-at-p sep-re))
                  (goto-char header-end)
                  (insert "\n  (no items)"))))))
      (save-excursion
        ;; First block has no separator before it; treat the first non-blank,
        ;; non-separator line at point-min as a header.
        (goto-char (point-min))
        (while (and (not (eobp)) (looking-at-p "^[ \t]*$"))
          (forward-line 1))
        (unless (or (eobp) (looking-at-p sep-re))
          (funcall mark-empty))
        ;; Subsequent blocks: each separator line precedes a header line.
        (goto-char (point-min))
        (while (re-search-forward sep-re nil t)
          (forward-line 1)
          (funcall mark-empty))))))

(add-hook 'org-agenda-finalize-hook #'ao/agenda-mark-empty-blocks)

;; Collapsible blocks in org-agenda via outline-minor-mode.
;; Block headers are flush-left lines ending in "(...)" — e.g.
;; "Upcoming (14 days)", "Reading list (top 5)". Items and date headers
;; don't match, so only the dashboard-style block titles are fold points.
(defun ao/agenda-setup-folding ()
  "Enable outline-minor-mode in org-agenda for collapsible block sections."
  (when (eq major-mode 'org-agenda-mode)
    (setq-local outline-regexp "^[A-Z][^\n]*([^)]*)\\s-*$")
    (setq-local outline-level (lambda () 1))
    (outline-minor-mode 1)))

(add-hook 'org-agenda-mode-hook #'ao/agenda-setup-folding)

(defun ao/agenda-fold-or-goto ()
  "On section headers: fold/unfold.  On items: visit the entry."
  (interactive)
  (if (and (bound-and-true-p outline-minor-mode)
           (save-excursion (beginning-of-line) (looking-at-p outline-regexp)))
      (outline-cycle)
    (call-interactively #'org-agenda-goto)))

(with-eval-after-load 'org-agenda
  ;; TAB: smart — folds headers, visits items.
  ;; S-TAB: cycle all sections at once.
  (define-key org-agenda-mode-map (kbd "<tab>")     #'ao/agenda-fold-or-goto)
  (define-key org-agenda-mode-map (kbd "<backtab>") #'outline-cycle-buffer))

;; ============================================================================
;; Reminders for timed agenda entries
;;
;; appt shows a desktop notification (`ao/notify', utils.el) 10 and 5 minutes
;; before each entry with a time today, such as <2026-11-13 Fri 14:00>. Only
;; the daemon runs it: a second Emacs running it too would show every reminder
;; twice. The list is rebuilt every hour, so entries added during the day are
;; picked up.
;; ============================================================================

(defvar appt-display-format)
(defvar appt-disp-window-function)
(defvar appt-delete-window-function)
(defvar appt-message-warning-time)
(defvar appt-display-interval)
(declare-function ao/notify "utils")

(defun ao/appt-notify (minutes _time message)
  "Show appt reminders as desktop notifications.
MINUTES and MESSAGE are strings, or lists of strings when several
reminders are due at the same time."
  (seq-mapn (lambda (min msg) (ao/notify (format "In %s min" min) msg))
            (ensure-list minutes) (ensure-list message)))

(defun ao/org-agenda-to-appt ()
  "Rebuild the appt list from today's agenda entries."
  (org-agenda-to-appt t))

(when (daemonp)
  (setq appt-display-format 'window
        appt-disp-window-function #'ao/appt-notify
        appt-delete-window-function #'ignore
        appt-message-warning-time 10
        appt-display-interval 5)
  (appt-activate 1)
  (run-at-time 60 3600 #'ao/org-agenda-to-appt))

(provide 'org-config)
;;; org-config.el ends here
