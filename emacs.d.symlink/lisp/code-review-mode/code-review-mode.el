;;; code-review-mode.el --- Enhanced Magit diff mode for code reviews -*- lexical-binding: t; -*-

;; Author: korkolis
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit "4.0.0"))
;; Keywords: vc, tools, git

;;; Commentary:

;; `code-review-mode' is a Magit-derived major mode for reviewing commits and
;; commit ranges with:
;; - Magit section folding and navigation
;; - "Seen" markers on files and hunks that stay collapsed on bulk expand
;; - Evil keybindings (when `evil' is loaded)
;; - Toggleable old/new source file line numbers per diff hunk
;; - File reordering and file/hunk pinning, optionally also in another buffer or side frame
;; - Per-commit and per-range persistent review state
;; - Posting, replying to, resolving, and reading review comments on
;;   GitLab (via `glab') and GitHub (via `gh').  Those commands are not
;;   bound; invoke them with `M-x':
;;   `code-review-comment-new', `code-review-comment-reply',
;;   `code-review-comment-toggle-resolve', `code-review-comment-inspect'
;; - A Magit status section with the most recently updated open merge
;;   requests.  The list is fetched in the background and reused for
;;   `code-review-status-mr-cache-ttl' seconds, so status refresh does
;;   not wait on the forge.  The section starts collapsed; set
;;   `code-review-status-mr-section-open' to expand it.  Set
;;   `code-review-status-insert-mrs' to nil to leave the status buffer
;;   unchanged.
;; - A toggleable directory tree of the files in the diff (`T`).
;;   Choosing a file moves point to that file in this buffer.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'seq)
(require 'subr-x)
(require 'bookmark)
(require 'magit)
(require 'magit-diff)
(require 'magit-section)
(require 'code-review-diff)
(require 'code-review-state)
(require 'code-review-forge)
(require 'code-review-forge-gitlab)
(require 'code-review-forge-github)
(require 'code-review-comments)
(require 'code-review-changes)

(declare-function code-review-changes--refresh-live "code-review-changes" ())
(declare-function code-review-changes--kill "code-review-changes" (review))

;;; Customization & Faces

(defgroup code-review nil
  "Enhanced Magit diff mode for code reviews."
  :group 'magit-diff
  :prefix "code-review-")

(defcustom code-review-show-line-numbers t
  "Whether to display old/new source file line numbers in diff hunks by default."
  :type 'boolean
  :group 'code-review)

(defcustom code-review-pinned-display 'top
  "Where pinned files and hunks are shown in addition to this buffer.
Pinned items always stay at the top of the review buffer.
- `top': no extra view.
- `buffer': also show them in a companion buffer.
- `frame': also show them in a child frame on the right of the review
  window.  On a non-graphical display this uses the companion buffer.
The value is copied into each new review buffer.  Changing it does not
rewrite a buffer that already chose another layout."
  :type '(choice (const :tag "Top of this buffer" top)
                 (const :tag "Separate buffer" buffer)
                 (const :tag "Floating window on the right" frame))
  :group 'code-review)

(defcustom code-review-pinned-frame-width 0.34
  "Width of the pinned child frame as a fraction of the review window."
  :type 'float
  :group 'code-review)

(defcustom code-review-replace-magit-diff-dwim t
  "Whether `code-review-setup-magit-integration' replaces `d d' in Magit.
When non-nil, `d d' (`magit-diff' -> `d') invokes `code-review-dwim',
and `magit-diff-dwim' remains available on `D'."
  :type 'boolean
  :group 'code-review)

(defcustom code-review-replace-magit-show-commit t
  "Whether `code-review-setup-magit-integration' redirects `magit-show-commit'.
When non-nil, pressing RET on a commit (or highlighted commit range) in
Magit, as well as `magit-blame' and `d c', opens `code-review-mode'."
  :type 'boolean
  :group 'code-review)

(defcustom code-review-status-insert-mrs t
  "Whether to list open merge requests in the Magit status buffer.
When nil, `code-review-insert-recent-mrs' inserts nothing and does not
contact the forge.  The next status refresh drops the section."
  :type 'boolean
  :group 'code-review)

(defcustom code-review-status-mr-count 10
  "Number of open merge requests listed in the Magit status buffer.
The list is the most recently updated requests.  The forge is asked
for at most 100.  Set `code-review-status-insert-mrs' to nil to omit
the section.
Applied by `code-review-insert-recent-mrs', which
`code-review-setup-magit-integration' adds to `magit-status-sections-hook'."
  :type 'natnum
  :group 'code-review)

(defcustom code-review-status-mr-cache-ttl 300
  "Seconds to reuse the Magit status merge-request list before fetching again.
A stale list stays on screen while a new one is fetched in the background.
Status refresh never waits on the forge."
  :type 'natnum
  :group 'code-review)

(defcustom code-review-status-mr-section-open nil
  "Whether the Magit status merge-request section starts expanded.
When nil, the section starts collapsed and shows only its heading.
Opening or collapsing it is remembered across status refreshes until
that status buffer is killed.  Set `code-review-status-insert-mrs' to
nil to omit the section."
  :type 'boolean
  :group 'code-review)

(defcustom code-review-seen-badge "[seen]"
  "Text displayed on headings of sections marked as seen.
Set to nil or an empty string to omit the badge text."
  :type '(choice (string :tag "Badge text")
                 (const :tag "None" nil))
  :group 'code-review)

(defcustom code-review-pinned-badge "[PINNED]"
  "Text displayed on headings of pinned files and hunks.
Set to nil or an empty string to omit the badge text."
  :type '(choice (string :tag "Badge text")
                 (const :tag "None" nil))
  :group 'code-review)

(defface code-review-seen-heading
  '((t :inherit shadow))
  "Face applied to section headings marked as seen."
  :group 'code-review)

(defface code-review-seen-badge
  '((t :inherit (shadow italic)))
  "Face for the [seen] badge appended to seen section headings."
  :group 'code-review)

(defface code-review-pinned-badge
  '((t :inherit (warning bold)))
  "Face for the [PINNED] badge appended to pinned section headings."
  :group 'code-review)

;;; Buffer-local Variables

(defvar-local code-review--kind nil
  "Kind of review target: `commit' or `range'.")

(defvar-local code-review--target nil
  "The commit rev or diff range being reviewed.")

(defvar-local code-review--review-key nil
  "Canonical persistence key for the current commit or range.")

(defvar-local code-review--state nil
  "The `code-review-state' instance for this buffer.")

(defvar-local code-review--show-line-numbers nil
  "Buffer-local toggle for displaying source file line numbers in hunks.")

(defvar-local code-review--raw-diff-cache nil
  "Cached `code-review-diff-parsed' for instantaneous re-renders.")

(defvar-local code-review--pinned-display nil
  "How this buffer shows pinned items: `top', `buffer', or `frame'.")

(defvar-local code-review--pinned-buffer-p nil
  "Non-nil when this buffer is a separate pinned-only companion buffer.")

(defvar-local code-review--source-buffer nil
  "Main `code-review-mode' buffer associated with a pinned companion buffer.")

(defvar-local code-review--pinned-buffer nil
  "Companion pinned-only buffer associated with this review buffer.")

(defvar-local code-review--pinned-frame nil
  "Child frame showing pinned items for this review buffer.")

(defvar code-review--updating-pinned-view nil
  "Non-nil while opening or closing the external pinned view.")

(defvar code-review--preserve-buffer nil
  "Buffer that must not be killed until the commanding function returns.")

(defvar code-review--deferred-pinned-kill nil
  "Companion buffer to kill once it is safe to leave it.")

(defvar-local code-review--mr nil
  "Normalized `code-review-mr' associated with this buffer, if any.")

(defvar-local code-review--threads nil
  "Cached list of normalized `code-review-thread' structs for this buffer.")

(defvar-local code-review--matched-comments nil
  "Alist of (EOL . THREADS) matched against hunks on the last refresh.")

(defvar-local code-review--show-comments nil
  "Buffer-local toggle for displaying inline review comment overlays.")

(defvar-local code-review--show-resolved-comments nil
  "Buffer-local display mode for resolved inline threads.")

(defvar code-review--reuse-cache nil
  "Dynamically bound to t during cached re-renders to avoid re-running git.")

;;; Section Helpers

(defun code-review--diff-file-section-p (section)
  "Return non-nil if SECTION is a diff file section (not a diffstat entry)."
  (and section
       (eq (oref section type) 'file)
       (let ((parent (oref section parent)))
         (not (and parent (eq (oref parent type) 'diffstat))))))

(defun code-review--hunk-section-p (section)
  "Return non-nil if SECTION is a diff hunk section."
  (and section (eq (oref section type) 'hunk)))

(defun code-review-section-key (section)
  "Return a stable key identifying SECTION (file or hunk), or nil."
  (cond
   ((code-review--diff-file-section-p section)
    (cons 'file (oref section value)))
   ((code-review--hunk-section-p section)
    (let ((parent (oref section parent)))
      (when (code-review--diff-file-section-p parent)
        (list 'hunk
              (oref parent value)
              (oref section from-range)
              (oref section to-range)))))
   (t nil)))

(defun code-review--target-section (&optional section)
  "Return SECTION or nearest enclosing file/hunk section at point."
  (let ((sec (or section (magit-current-section))))
    (while (and sec (not (code-review-section-key sec)))
      (setq sec (oref sec parent)))
    sec))

(defun code-review--current-file-section ()
  "Return the diff file section at or enclosing point, or nil."
  (let ((sec (magit-current-section)))
    (while (and sec (not (code-review--diff-file-section-p sec)))
      (setq sec (oref sec parent)))
    sec))

(defun code-review--section-seen-p (section)
  "Return non-nil if SECTION is marked as seen in the current buffer."
  (when-let* ((state code-review--state)
              (key (code-review-section-key section)))
    (and (member key (code-review-state-seen state)) t)))

(defun code-review--section-pinned-p (section)
  "Return non-nil if SECTION is marked as pinned in the current buffer."
  (when-let* ((state code-review--state)
              (key (code-review-section-key section)))
    (and (member key (code-review-state-pinned state)) t)))

(defun code-review--file-has-pinned-hunk-p (file-section)
  "Return non-nil if FILE-SECTION has any child hunk marked pinned."
  (seq-some #'code-review--section-pinned-p (oref file-section children)))

(defun code-review--walk-sections (section fn)
  "Call FN on SECTION and all its descendants in pre-order."
  (when section
    (funcall fn section)
    (dolist (child (oref section children))
      (code-review--walk-sections child fn))))

(defun code-review--next-review-section (section)
  "Return the next file or hunk to visit after SECTION.
A hunk is followed by the next hunk, including one in a later file.
A file is followed by the next file.  Return nil after the last item."
  (when section
    (let* ((rest (cdr (memq section (code-review--review-sections))))
           (next-hunk (and (code-review--hunk-section-p section)
                           (seq-find #'code-review--hunk-section-p rest))))
      (or next-hunk
          (seq-find #'code-review--diff-file-section-p rest)))))

(defun code-review--review-sections ()
  "Return file and hunk sections in buffer order."
  (let (sections)
    (when magit-root-section
      (code-review--walk-sections
       magit-root-section
       (lambda (sec)
         (when (code-review-section-key sec)
           (push sec sections)))))
    (nreverse sections)))

(defun code-review--find-section-by-key (key)
  "Find and return the section in current buffer matching KEY, or nil."
  (let (found)
    (when (and key magit-root-section)
      (code-review--walk-sections
       magit-root-section
       (lambda (sec)
         (when (and (not found) (equal (code-review-section-key sec) key))
           (setq found sec)))))
    found))

(defun code-review--diff-file-sections ()
  "Return ordered list of all diff file sections in the current buffer."
  (let (files)
    (when magit-root-section
      (code-review--walk-sections
       magit-root-section
       (lambda (sec)
         (when (code-review--diff-file-section-p sec)
           (push sec files)))))
    (nreverse files)))

;;; Visual Overlays (Seen, Pinned, Pin Filter)

(defun code-review--heading-end (section)
  "Return position just before the newline ending SECTION's heading."
  (save-excursion
    (goto-char (oref section start))
    (pos-eol)))

(defun code-review--clear-all-seen-overlays ()
  "Remove all seen overlays in the current buffer."
  (remove-overlays nil nil 'code-review-seen t))

(defun code-review--clear-seen-overlays (section)
  "Remove seen overlays on SECTION's heading."
  (let ((beg (oref section start))
        (end (min (point-max) (1+ (code-review--heading-end section)))))
    (remove-overlays beg end 'code-review-seen t)))

(defun code-review--format-badge (text face)
  "Format badge TEXT with FACE, ensuring a single leading space.
Returns nil if TEXT is nil or empty."
  (when (and (stringp text) (not (string-empty-p text)))
    (propertize (if (string-prefix-p " " text) text (concat " " text))
                'face face)))

(defun code-review--apply-seen-overlay (section)
  "Apply visual badge and dimmed face to SECTION if marked seen."
  (code-review--clear-seen-overlays section)
  (when (code-review--section-seen-p section)
    (let* ((beg (oref section start))
           (eol (code-review--heading-end section))
           (face-ov (make-overlay beg eol)))
      (overlay-put face-ov 'code-review-seen t)
      (overlay-put face-ov 'face 'code-review-seen-heading)
      (overlay-put face-ov 'priority 50)
      (when-let* ((badge (code-review--format-badge
                          code-review-seen-badge 'code-review-seen-badge)))
        (let ((badge-ov (make-overlay eol eol)))
          (overlay-put badge-ov 'code-review-seen t)
          (overlay-put badge-ov 'after-string badge)
          (overlay-put badge-ov 'priority 50))))))

(defun code-review--apply-seen-state ()
  "Hide all seen sections and decorate their headings."
  (code-review--clear-all-seen-overlays)
  (when (and magit-root-section code-review--state)
    (code-review--walk-sections
     magit-root-section
     (lambda (sec)
       (when (code-review--section-seen-p sec)
         (magit-section-hide sec)
         (code-review--apply-seen-overlay sec))))))

(defun code-review--clear-pin-overlays ()
  "Remove all pinned heading badge overlays in the current buffer."
  (remove-overlays nil nil 'code-review-pinned t))

(defun code-review--apply-pin-overlays ()
  "Attach pinned badges to all pinned file and hunk headings."
  (code-review--clear-pin-overlays)
  (when-let* ((badge (code-review--format-badge
                      code-review-pinned-badge 'code-review-pinned-badge)))
    (when (and magit-root-section code-review--state)
      (code-review--walk-sections
       magit-root-section
       (lambda (sec)
         (when (code-review--section-pinned-p sec)
           (let* ((eol (code-review--heading-end sec))
                  (ov (make-overlay eol eol)))
             (overlay-put ov 'code-review-pinned t)
             (overlay-put ov 'after-string badge)
             (overlay-put ov 'priority 60))))))))

(defun code-review--pin-filter ()
  "Return `only' in the companion buffer, otherwise nil."
  (and code-review--pinned-buffer-p 'only))

;;; Header Line & Cached Re-render

(defun code-review--update-header-line ()
  "Update buffer header line reflecting target and active view filters."
  (let* ((base (cond
                (code-review--mr
                 (format "Code Review: %s — %s"
                         (code-review-mr-label code-review--mr)
                         (or (code-review-mr-title code-review--mr) "")))
                ((eq code-review--kind 'commit)
                 (format "Code Review: commit %s"
                         (or magit-buffer-revision code-review--target)))
                (t
                 (format "Code Review: %s"
                         (or magit-buffer-diff-range code-review--target)))))
         (suffix (if code-review--pinned-buffer-p
                     " [Pinned Buffer]"
                   "")))
    (magit-set-header-line-format (concat base suffix))))

(defun code-review--rerender-from-cache (&optional focus-key)
  "Re-render current buffer from cached raw diff.
Magit puts point back on the same line.  FOCUS-KEY overrides that and
moves to the start of that file or hunk section."
  (let ((code-review--reuse-cache t))
    (magit-refresh-buffer)
    (when-let* ((sec (and focus-key
                          (code-review--find-section-by-key focus-key))))
      (goto-char (oref sec start)))))

(defun code-review--sync-companion-buffer ()
  "Refresh companion pinned or source buffer from cache if live.
A companion killed by that refresh is disposed of after this function
returns to it, so the kill does not run inside `save-current-buffer'."
  (let* ((code-review--preserve-buffer (current-buffer))
         (other (if code-review--pinned-buffer-p
                    code-review--source-buffer
                  code-review--pinned-buffer)))
    (unwind-protect
        (when (buffer-live-p other)
          (with-current-buffer other
            (code-review--rerender-from-cache)))
      (when code-review--deferred-pinned-kill
        (let ((buf code-review--deferred-pinned-kill))
          (setq code-review--deferred-pinned-kill nil)
          (when (and (buffer-live-p other)
                     (not (eq buf (current-buffer))))
            (pop-to-buffer other))
          (when (buffer-live-p buf)
            (kill-buffer buf)))))))

;;; Persistence Helpers

(defun code-review--ensure-state ()
  "Ensure `code-review--state' is loaded for the current commit or range."
  (unless code-review--pinned-buffer-p
    (let ((key (and code-review--target
                    (code-review-state-canonical-key
                     code-review--kind code-review--target))))
      (cond
       ((and key (not (equal key code-review--review-key)))
        (setq code-review--review-key key
              code-review--state (code-review-state-load key)))
       ((null code-review--state)
        (setq code-review--state (code-review-state--create)))))))

(defun code-review--persist-state ()
  "Persist the current review state to `code-review-state-file'."
  (let ((key (if code-review--pinned-buffer-p
                 (and (buffer-live-p code-review--source-buffer)
                      (buffer-local-value 'code-review--review-key
                                          code-review--source-buffer))
               code-review--review-key)))
    (when (and key code-review--state)
      (code-review-state-save key code-review--state))))

(defun code-review-reset-state ()
  "Clear saved seen/pinned/order state for the current commit or range."
  (interactive)
  (let ((fresh (code-review-state--create))
        (key (if code-review--pinned-buffer-p
                 (and (buffer-live-p code-review--source-buffer)
                      (buffer-local-value 'code-review--review-key
                                          code-review--source-buffer))
               code-review--review-key)))
    (setq code-review--state fresh)
    (when (buffer-live-p code-review--source-buffer)
      (with-current-buffer code-review--source-buffer
        (setq code-review--state fresh)))
    (when (buffer-live-p code-review--pinned-buffer)
      (with-current-buffer code-review--pinned-buffer
        (setq code-review--state fresh)))
    (when key
      (code-review-state-delete key))
    (code-review--rerender-from-cache)
    (code-review--sync-companion-buffer)
    (message "Code review state reset.")))

;;; Interactive Review Commands: Seen, Line Numbers, Reordering, Pinning

(defun code-review--sections-for-action ()
  "Return list of diff file/hunk sections selected by region or at point."
  (let ((region-secs (seq-filter #'code-review-section-key
                                 (magit-region-sections))))
    (or region-secs
        (when-let* ((sec (code-review--target-section)))
          (list sec)))))

(defun code-review--mark-seen (section)
  "Mark SECTION as seen, collapse it, and decorate its heading."
  (cl-pushnew (code-review-section-key section)
              (code-review-state-seen code-review--state)
              :test #'equal)
  (magit-section-hide section)
  (code-review--apply-seen-overlay section))

(defun code-review--section-within-p (section ancestor)
  "Return non-nil if SECTION is ANCESTOR or nested under it."
  (while (and section (not (eq section ancestor)))
    (setq section (oref section parent)))
  (eq section ancestor))

(defun code-review--maybe-mark-file-seen (hunk)
  "If HUNK was the last unseen hunk of its file, mark that file seen.
Return the file section when it is newly marked, otherwise nil."
  (when (code-review--hunk-section-p hunk)
    (let ((file (oref hunk parent)))
      (when (and (code-review--diff-file-section-p file)
                 (not (code-review--section-seen-p file))
                 (seq-every-p #'code-review--section-seen-p
                              (seq-filter #'code-review--hunk-section-p
                                          (oref file children))))
        (code-review--mark-seen file)
        file))))

(defun code-review-toggle-seen ()
  "Toggle the \"seen\" state of the file or hunk section(s) at point.
Marking a section as seen collapses it and prevents bulk-expand commands
from expanding it until explicitly opened or unmarked.  Marking the last
unseen hunk of a file also marks that file as seen.  After marking,
move to the next hunk, or to the next file when a file was marked.
A file collapsed by its last hunk is skipped when the next hunk would
land inside it."
  (interactive)
  (unless code-review--state
    (setq code-review--state (code-review-state--create)))
  (let ((sections (code-review--sections-for-action)))
    (unless sections
      (user-error "No file or hunk section at point"))
    (let* ((all-seen (seq-every-p #'code-review--section-seen-p sections))
           (mark-seen (not all-seen))
           (last (car (seq-sort (lambda (a b) (> (oref a end) (oref b end)))
                                sections)))
           (next (and mark-seen (code-review--next-review-section last)))
           completed-files)
      (dolist (sec sections)
        (let ((key (code-review-section-key sec)))
          (if mark-seen
              (code-review--mark-seen sec)
            (setf (code-review-state-seen code-review--state)
                  (cl-delete key (code-review-state-seen code-review--state)
                             :test #'equal))
            (code-review--clear-seen-overlays sec)
            (magit-section-show sec))))
      (when mark-seen
        (dolist (sec sections)
          (when-let* ((file (code-review--maybe-mark-file-seen sec)))
            (cl-pushnew file completed-files))))
      (when (use-region-p)
        (deactivate-mark))
      (when mark-seen
        (let ((dest (or next last))
              file)
          (while (setq file
                       (seq-find (lambda (parent)
                                   (and (not (eq dest parent))
                                        (code-review--section-within-p dest parent)))
                                 completed-files))
            (setq dest (or (code-review--next-review-section dest) file)))
          (magit-section-goto dest)))
      (code-review--persist-state)
      (code-review--sync-companion-buffer)
      (unless code-review--pinned-buffer-p
        (code-review-changes--refresh-live)))))

(defun code-review-toggle-line-numbers ()
  "Toggle display of old/new source file line numbers in diff hunks."
  (interactive)
  (setq code-review--show-line-numbers (not code-review--show-line-numbers))
  (if code-review--show-line-numbers
      (code-review-diff-apply-line-numbers)
    (code-review-diff-clear-line-numbers)))

(defun code-review-toggle-comments ()
  "Toggle display of inline review comment overlays in the current buffer."
  (interactive)
  (setq code-review--show-comments (not code-review--show-comments))
  (code-review-comments-apply-overlays
   code-review--matched-comments
   code-review--show-comments
   code-review--show-resolved-comments)
  (message "Inline review comments %s"
           (if code-review--show-comments "shown" "hidden")))

(defun code-review-toggle-resolved-comments ()
  "Cycle display of resolved threads: collapsed -> expanded -> hidden."
  (interactive)
  (setq code-review--show-resolved-comments
        (pcase code-review--show-resolved-comments
          ('collapsed 'expanded)
          ('expanded  'hidden)
          (_          'collapsed)))
  (code-review-comments-apply-overlays
   code-review--matched-comments
   code-review--show-comments
   code-review--show-resolved-comments)
  (message "Resolved review comments: %s" code-review--show-resolved-comments))

(defun code-review--apply-fetched-discussions (buf mr threads err)
  "Apply fetched THREADS for MR into BUF, or report ERR."
  (cond
   (err (message "Code review comments error: %s" err))
   ((not (buffer-live-p buf)) nil)
   (t
    (with-current-buffer buf
      (when mr (setq code-review--mr mr))
      (setq code-review--threads threads)
      (code-review--rerender-from-cache)
      (message "Loaded %d review thread%s for %s"
               (length threads)
               (if (= (length threads) 1) "" "s")
               (code-review-mr-label (or mr code-review--mr)))))))

(defun code-review--range-head-sha ()
  "Return the head commit SHA for the current review buffer, or nil."
  (cond
   ((eq code-review--kind 'commit)
    (or magit-buffer-revision-oid
        (and code-review--target (magit-rev-parse code-review--target))))
   ((and (stringp code-review--target)
         (string-match "\\(\\.\\.\\.\\|\\.\\.\\)\\(.*\\)\\'" code-review--target))
    (let ((right (match-string 2 code-review--target)))
      (magit-rev-parse (if (string-empty-p right) "HEAD" right))))
   (t (magit-rev-parse "HEAD"))))

(defun code-review-fetch-comments ()
  "Asynchronously fetch MR review comments for the current buffer."
  (interactive)
  (unless (derived-mode-p 'code-review-mode)
    (user-error "Not in a `code-review-mode' buffer"))
  (let* ((buf (current-buffer))
         (dir default-directory)
         (provider (if code-review--mr
                       (code-review-mr-provider code-review--mr)
                     (code-review-forge-detect-provider dir))))
    (message "Fetching review comments...")
    (if code-review--mr
        (code-review-forge-fetch-discussions
         provider (code-review-mr-id code-review--mr)
         (lambda (threads err)
           (code-review--apply-fetched-discussions buf code-review--mr threads err))
         dir)
      (let ((sha (code-review--range-head-sha))
            (branch (magit-get-current-branch)))
        (cl-labels
            ((on-mr (mr err)
               (cond
                (err (message "Code review comments error: %s" err))
                (mr
                 (code-review-forge-fetch-discussions
                  provider (code-review-mr-id mr)
                  (lambda (threads derr)
                    (code-review--apply-fetched-discussions buf mr threads derr))
                  dir))
                (t (message "No matching MR found for this review")))))
          (if sha
              (code-review-forge-find-mr-for-commit
               provider sha
               (lambda (mr err)
                 (if (or mr err (not branch))
                     (on-mr mr err)
                   (code-review-forge-find-mr-for-branch provider branch #'on-mr dir)))
               dir)
            (if branch
                (code-review-forge-find-mr-for-branch provider branch #'on-mr dir)
              (message "No commit or branch to match against an MR"))))))))

(defun code-review--swap-adjacent (list index dir)
  "Return copy of LIST with element at INDEX swapped by DIR (-1 or 1).
Returns nil if swap would go out of bounds."
  (let ((target (+ index dir)))
    (when (and (>= target 0) (< target (length list)))
      (let ((copy (copy-sequence list))
            (a (nth index list))
            (b (nth target list)))
        (setf (nth index copy) b
              (nth target copy) a)
        copy))))

(defun code-review--move-file (dir)
  "Move the file section at point up (DIR = -1) or down (DIR = 1)."
  (unless code-review--state
    (setq code-review--state (code-review-state--create)))
  (let ((file-sec (code-review--current-file-section)))
    (unless file-sec
      (user-error "No file section at point"))
    (let* ((path (oref file-sec value))
           (key (cons 'file path))
           (pinned (code-review-state-pinned code-review--state)))
      (if (member key pinned)
          ;; Swap among directly-pinned files while keeping hunk pins intact.
          (let* ((pinned-files (seq-filter (lambda (k) (eq (car-safe k) 'file)) pinned))
                 (idx (cl-position key pinned-files :test #'equal))
                 (swapped (and idx (code-review--swap-adjacent pinned-files idx dir))))
            (unless swapped
              (user-error "Cannot move pinned file further %s"
                          (if (< dir 0) "up" "down")))
            (let ((rest-pins (seq-remove (lambda (k) (eq (car-safe k) 'file)) pinned)))
              (setf (code-review-state-pinned code-review--state)
                    (append swapped rest-pins))))
        ;; Swap among non-pinned files in current visual order.
        (let* ((unpinned-paths
                (delq nil
                      (mapcar (lambda (sec)
                                (let ((p (oref sec value)))
                                  (unless (or (code-review--section-pinned-p sec)
                                              (code-review--file-has-pinned-hunk-p sec))
                                    p)))
                              (code-review--diff-file-sections))))
               (idx (cl-position path unpinned-paths :test #'equal))
               (swapped (and idx (code-review--swap-adjacent unpinned-paths idx dir))))
          (unless swapped
            (user-error "Cannot move file further %s"
                        (if (< dir 0) "up" "down")))
          (setf (code-review-state-file-order code-review--state) swapped)))
      (code-review--persist-state)
      (code-review--rerender-from-cache key)
      (code-review--sync-companion-buffer))))

(defun code-review-move-file-up ()
  "Move the current file section up one position in the review diff."
  (interactive)
  (code-review--move-file -1))

(defun code-review-move-file-down ()
  "Move the current file section down one position in the review diff."
  (interactive)
  (code-review--move-file 1))

(defun code-review-toggle-pin ()
  "Toggle pinned status of the file or hunk section(s) at point.
Where pinned items appear depends on `code-review-pinned-display'."
  (interactive)
  (unless code-review--state
    (setq code-review--state (code-review-state--create)))
  (let ((sections (code-review--sections-for-action)))
    (unless sections
      (user-error "No file or hunk section at point"))
    (let* ((all-pinned (seq-every-p #'code-review--section-pinned-p sections))
           (mark-pinned (not all-pinned))
           (focus-key (code-review-section-key (car sections))))
      (dolist (sec (if mark-pinned (reverse sections) sections))
        (let ((key (code-review-section-key sec)))
          (setf (code-review-state-pinned code-review--state)
                (cl-delete key (code-review-state-pinned code-review--state)
                           :test #'equal))
          (when mark-pinned
            (push key (code-review-state-pinned code-review--state)))))
      (when (use-region-p)
        (deactivate-mark))
      (code-review--persist-state)
      (code-review--rerender-from-cache focus-key)
      (code-review--sync-companion-buffer))))

(defun code-review--ensure-pinned-buffer ()
  "Create or refresh the companion buffer that shows only pinned items.
Leave the current buffer selected."
  (let* ((source-buf (current-buffer))
         (buf-name (format "*code-review-pinned: %s*"
                           (or code-review--target (buffer-name))))
         (pinned-buf (get-buffer-create buf-name))
         (dir default-directory)
         (kind code-review--kind)
         (target code-review--target)
         (state code-review--state)
         (cache code-review--raw-diff-cache)
         (rev magit-buffer-revision)
         (range magit-buffer-diff-range)
         (diff-args magit-buffer-diff-args)
         (diff-files magit-buffer-diff-files)
         (show-ln code-review--show-line-numbers)
         (mr code-review--mr)
         (threads code-review--threads)
         (show-comments code-review--show-comments)
         (show-resolved code-review--show-resolved-comments))
    (setq code-review--pinned-buffer pinned-buf)
    (with-current-buffer pinned-buf
      (setq default-directory dir)
      (unless (derived-mode-p 'code-review-mode)
        (code-review-mode))
      (setq code-review--kind kind
            code-review--target target
            code-review--state state
            code-review--raw-diff-cache cache
            code-review--mr mr
            code-review--threads threads
            code-review--pinned-display 'top
            code-review--pinned-buffer-p t
            code-review--source-buffer source-buf
            code-review--show-line-numbers show-ln
            code-review--show-comments show-comments
            code-review--show-resolved-comments show-resolved
            magit-buffer-revision rev
            magit-buffer-diff-range range
            magit-buffer-diff-type 'committed
            magit-buffer-diff-args diff-args
            magit-buffer-diff-files diff-files)
      (let ((code-review--reuse-cache t))
        (magit-refresh-buffer)))
    pinned-buf))

(defun code-review--undisplay-buffer (buf)
  "Stop showing BUF in regular windows without killing it.
Windows on this buffer's pinned child frame are left alone."
  (when (buffer-live-p buf)
    (dolist (win (get-buffer-window-list buf nil t))
      (unless (eq (window-frame win) code-review--pinned-frame)
        (cond
         ((window-parent win)
          (delete-window win))
         ((buffer-live-p (current-buffer))
          (set-window-buffer win (current-buffer))))))))

(defun code-review--kill-companion-buffer (buf)
  "Kill companion buffer BUF, deferring when BUF must stay alive for now."
  (when (buffer-live-p buf)
    (if (eq buf code-review--preserve-buffer)
        (setq code-review--deferred-pinned-kill buf)
      (kill-buffer buf))))

(defun code-review--delete-pinned-frame ()
  "Delete this buffer's pinned child frame if it exists."
  (when (frame-live-p code-review--pinned-frame)
    (let ((frame code-review--pinned-frame))
      (setq code-review--pinned-frame nil)
      (when (and (eq (selected-frame) frame)
                 (frame-live-p (frame-parent frame)))
        (select-frame (frame-parent frame)))
      (delete-frame frame))))

(defun code-review--close-pinned-view ()
  "Delete the pinned child frame and kill the companion buffer."
  (let ((buf code-review--pinned-buffer)
        (source (current-buffer)))
    (setq code-review--pinned-buffer nil)
    (code-review--delete-pinned-frame)
    (when (buffer-live-p buf)
      (dolist (win (get-buffer-window-list buf nil t))
        (cond
         ((window-parent win)
          (delete-window win))
         ((buffer-live-p source)
          (set-window-buffer win source))))
      (code-review--kill-companion-buffer buf))))

(defun code-review--pinned-frame-geometry (window)
  "Return (X Y WIDTH HEIGHT) in pixels for a frame on the right of WINDOW."
  (let* ((edges (window-pixel-edges window))
         (top (nth 1 edges))
         (right (nth 2 edges))
         (bottom (nth 3 edges))
         (win-w (max 1 (- right (nth 0 edges))))
         (win-h (max 1 (- bottom top)))
         (fraction (if (and (numberp code-review-pinned-frame-width)
                            (> code-review-pinned-frame-width 0)
                            (< code-review-pinned-frame-width 1))
                       code-review-pinned-frame-width
                     0.34))
         (width (max 1 (min win-w (round (* fraction win-w))))))
    (list (- right width) top width win-h)))

(defun code-review--show-pinned-frame (buf)
  "Show BUF in a child frame docked on the right of the current window.
Does not select the frame."
  (let ((window (get-buffer-window (current-buffer) t))
        (source (current-buffer)))
    (when (and window (buffer-live-p buf) (display-graphic-p))
      (let ((orig-frame (selected-frame))
            (orig-window (selected-window))
            (parent (window-frame window)))
        (unless (frame-live-p code-review--pinned-frame)
          (let* ((after-make-frame-functions nil)
                 (frame (make-frame
                         `((name . "code-review-pinned")
                           (minibuffer . nil)
                           (visibility . nil)
                           (undecorated . t)
                           (internal-border-width . 1)
                           (child-frame-border-width . 1)
                           (border-width . 0)
                           (left-fringe . 0)
                           (right-fringe . 0)
                           (vertical-scroll-bars . nil)
                           (horizontal-scroll-bars . nil)
                           (menu-bar-lines . 0)
                           (tool-bar-lines . 0)
                           (tab-bar-lines . 0)
                           (unsplittable . t)
                           (no-other-frame . t)
                           (no-focus-on-map . t)
                           (desktop-dont-save . t)
                           (z-group . above)
                           (parent-frame . ,parent)))))
            (with-current-buffer source
              (setq code-review--pinned-frame frame)))
          (when (and (frame-live-p orig-frame)
                     (not (eq (selected-frame) orig-frame)))
            (select-frame orig-frame))
          (when (window-live-p orig-window)
            (select-window orig-window)))
        (with-current-buffer source
          (when (frame-live-p code-review--pinned-frame)
            (set-frame-parameter code-review--pinned-frame 'parent-frame parent)
            (set-window-buffer (frame-root-window code-review--pinned-frame) buf)
            (let ((geom (code-review--pinned-frame-geometry window)))
              (set-frame-position code-review--pinned-frame
                                  (nth 0 geom) (nth 1 geom))
              (set-frame-size code-review--pinned-frame
                              (nth 2 geom) (nth 3 geom) t))
            (make-frame-visible code-review--pinned-frame)))
        (when (and (frame-live-p orig-frame)
                   (not (eq (selected-frame) orig-frame)))
          (select-frame orig-frame))
        (when (window-live-p orig-window)
          (select-window orig-window))))))

(defun code-review--reposition-pinned-frame ()
  "Move this buffer's pinned child frame, or hide it when the buffer is buried."
  (when (frame-live-p code-review--pinned-frame)
    (let ((window (get-buffer-window (current-buffer) t))
          (frame code-review--pinned-frame))
      (if (not window)
          (when (frame-visible-p frame)
            (make-frame-invisible frame))
        (set-frame-parameter frame 'parent-frame (window-frame window))
        (let ((geom (code-review--pinned-frame-geometry window)))
          (set-frame-position frame (nth 0 geom) (nth 1 geom))
          (set-frame-size frame (nth 2 geom) (nth 3 geom) t))
        (unless (eq (frame-visible-p frame) t)
          (make-frame-visible frame))))))

(defun code-review--reposition-pinned-frames (&rest _)
  "Reposition live pinned child frames after a window change."
  (unless code-review--updating-pinned-view
    (let ((code-review--updating-pinned-view t))
      (dolist (buf (buffer-list))
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (when (frame-live-p code-review--pinned-frame)
              (code-review--reposition-pinned-frame))))))))

(defun code-review--update-pinned-view ()
  "Open, refresh, or close the external pinned view for this buffer."
  (unless (or code-review--pinned-buffer-p
              code-review--updating-pinned-view)
    (let ((code-review--updating-pinned-view t))
      (if (not (and (memq code-review--pinned-display '(buffer frame))
                    code-review--state
                    (code-review-state-pinned code-review--state)))
          (code-review--close-pinned-view)
        (let ((buf (code-review--ensure-pinned-buffer))
              (window (get-buffer-window (current-buffer) t)))
          (if (and (eq code-review--pinned-display 'frame)
                   (display-graphic-p)
                   window)
              (progn
                (code-review--undisplay-buffer buf)
                (code-review--show-pinned-frame buf))
            (code-review--delete-pinned-frame)
            (unless (get-buffer-window buf t)
              (display-buffer buf))))))))

(defun code-review--pinned-on-window-change ()
  "Create the pinned child frame once this buffer is displayed."
  (when (and (not code-review--updating-pinned-view)
             (not code-review--pinned-buffer-p)
             (eq code-review--pinned-display 'frame)
             (not (frame-live-p code-review--pinned-frame))
             (display-graphic-p)
             (get-buffer-window (current-buffer) t)
             code-review--state
             (code-review-state-pinned code-review--state))
    (code-review--update-pinned-view)))

(defun code-review--on-kill-buffer ()
  "Persist review state and close extra pinned and changes-tree views."
  (code-review--persist-state)
  (unless code-review--pinned-buffer-p
    (code-review--close-pinned-view)
    (code-review-changes--kill (current-buffer))))

(defun code-review-set-pinned-display (display)
  "Set the extra view for pinned files and hunks.
DISPLAY is `top', `buffer', or `frame'.  Pinned items stay at the top
of this buffer in every case.  `top' shows no extra view.  `buffer'
also shows them in a companion buffer.  `frame' also shows them in a
child frame on the right of this window, or in the companion buffer
when the display is not graphical.
When called from the companion buffer, set the source buffer's display."
  (interactive
   (list (intern (completing-read "Pinned display: "
                                  '("top" "buffer" "frame")
                                  nil t))))
  (when code-review--pinned-buffer-p
    (unless (buffer-live-p code-review--source-buffer)
      (user-error "Source review buffer is gone"))
    (pop-to-buffer code-review--source-buffer))
  (unless (memq display '(top buffer frame))
    (user-error "Unknown pinned display: %s" display))
  (unless code-review--state
    (setq code-review--state (code-review-state--create)))
  (setq code-review--pinned-display display)
  (let ((select (eq display 'buffer)))
    (code-review--rerender-from-cache)
    (when (and select (buffer-live-p code-review--pinned-buffer))
      (pop-to-buffer code-review--pinned-buffer))))

(define-obsolete-function-alias 'code-review-toggle-pinned-only
  #'code-review-set-pinned-display "0.1.0")

(add-hook 'window-size-change-functions #'code-review--reposition-pinned-frames)
(add-hook 'window-configuration-change-hook #'code-review--reposition-pinned-frames)

;;; Protected Bulk-Expand Wrappers

(defun code-review--unseen-hidden-body-p (section)
  "Return non-nil if SECTION or an unseen descendant has a hidden body."
  (unless (code-review--section-seen-p section)
    (if-let* ((children (oref section children)))
        (seq-some #'code-review--unseen-hidden-body-p children)
      (and (oref section content)
           (oref section hidden)))))

(defun code-review--show-children-1 (section &optional depth)
  "Mark unseen descendants of SECTION visible up to DEPTH."
  (dolist (child (oref section children))
    (unless (code-review--section-seen-p child)
      (oset child hidden nil)
      (if depth
          (if (> depth 0)
              (code-review--show-children-1 child (1- depth))
            (magit-section-hide child))
        (code-review--show-children-1 child)))))

(defun code-review-section-show-children (section &optional depth)
  "Recursively show children of SECTION, skipping sections marked seen."
  (interactive (list (magit-current-section)))
  (code-review--show-children-1 section depth)
  (unless (code-review--section-seen-p section)
    (magit-section-show section)))

(defun code-review--show-headings-1 (section)
  "Show headings of unseen children of SECTION."
  (dolist (child (oref section children))
    (unless (code-review--section-seen-p child)
      (oset child hidden nil)
      (when (or (oref child children)
                (not (oref child content)))
        (code-review--show-headings-1 child)))))

(defun code-review-section-show-headings (section)
  "Show headings of unseen children of SECTION."
  (interactive (list (magit-current-section)))
  (code-review--show-headings-1 section)
  (unless (code-review--section-seen-p section)
    (magit-section-show section)))

(defun code-review-section-cycle (section)
  "Cycle visibility of SECTION and its children, skipping seen sections."
  (interactive (list (magit-current-section)))
  (cond
   ((eq section magit-root-section)
    (code-review-section-cycle-global))
   ((oref section hidden)
    (magit-section-show section)
    (magit-section-hide-children section))
   (t
    (let ((children (oref section children)))
      (cond
       ((and (seq-some (lambda (c) (and (not (code-review--section-seen-p c))
                                        (oref c hidden)))
                       children)
             (seq-some (lambda (c) (oref c children)) children))
        (code-review-section-show-headings section))
       ((seq-some #'code-review--unseen-hidden-body-p children)
        (code-review-section-show-children section))
       (t
        (magit-section-hide section)))))))

(defun code-review-section-cycle-global ()
  "Cycle visibility of all unseen sections in the current buffer."
  (interactive)
  (let ((children (oref magit-root-section children)))
    (cond
     ((and (seq-some (lambda (c) (and (not (code-review--section-seen-p c))
                                      (oref c hidden)))
                     children)
           (seq-some (lambda (c) (oref c children)) children))
      (code-review-section-show-headings magit-root-section))
     ((seq-some #'code-review--unseen-hidden-body-p children)
      (code-review-section-show-children magit-root-section))
     (t
      (mapc #'magit-section-hide children)))))

(defun code-review-section-show-level (level)
  "Show unseen sections up to LEVEL, skipping seen sections."
  (if (< level 0)
      (let ((s (magit-current-section)))
        (setq level (- level))
        (while (> (1- (length (magit-section-ident s))) level)
          (setq s (oref s parent))
          (goto-char (oref s start)))
        (code-review-section-show-children magit-root-section (1- level)))
    (dolist (section (or (magit-region-sections)
                         (list (magit-current-section))))
      (cl-do* ((s section (oref s parent))
               (i (1- (length (magit-section-ident s))) (1- i)))
          ((cond ((< i level)
                  (code-review-section-show-children s (- level i 1))
                  t)
                 ((= i level)
                  (magit-section-hide s)
                  t))
           (magit-section-goto s))))))

(defun code-review-section-show-level-1 ()
  "Show surrounding unseen sections on level 1."
  (interactive)
  (code-review-section-show-level 1))

(defun code-review-section-show-level-1-all ()
  "Show all unseen sections on level 1."
  (interactive)
  (code-review-section-show-level -1))

(defun code-review-section-show-level-2 ()
  "Show surrounding unseen sections up to level 2."
  (interactive)
  (code-review-section-show-level 2))

(defun code-review-section-show-level-2-all ()
  "Show all unseen sections up to level 2."
  (interactive)
  (code-review-section-show-level -2))

(defun code-review-section-show-level-3 ()
  "Show surrounding unseen sections up to level 3."
  (interactive)
  (code-review-section-show-level 3))

(defun code-review-section-show-level-3-all ()
  "Show all unseen sections up to level 3."
  (interactive)
  (code-review-section-show-level -3))

(defun code-review-section-show-level-4 ()
  "Show surrounding unseen sections up to level 4."
  (interactive)
  (code-review-section-show-level 4))

(defun code-review-section-show-level-4-all ()
  "Show all unseen sections up to level 4."
  (interactive)
  (code-review-section-show-level -4))

;;; Keymap & Major Mode

(defvar-keymap code-review-mode-map
  :doc "Keymap for `code-review-mode'."
  :parent magit-diff-mode-map
  "s" #'code-review-toggle-seen
  "p" #'code-review-toggle-pin
  "P" #'code-review-set-pinned-display
  "#" #'code-review-toggle-line-numbers
  "K" #'code-review-move-file-up
  "J" #'code-review-move-file-down
  "R" #'code-review-reset-state
  "T" #'code-review-toggle-changes-tree
  "] c" #'code-review-next-comment
  "[ c" #'code-review-previous-comment
  "] t" #'code-review-next-comment-thread
  "[ t" #'code-review-previous-comment-thread
  "c t" #'code-review-toggle-comments
  "c R" #'code-review-toggle-resolved-comments
  "c f" #'code-review-fetch-comments
  "<remap> <magit-section-cycle>"            #'code-review-section-cycle
  "<remap> <magit-section-cycle-global>"     #'code-review-section-cycle-global
  "<remap> <magit-section-show-children>"    #'code-review-section-show-children
  "<remap> <magit-section-show-headings>"    #'code-review-section-show-headings
  "<remap> <magit-section-show-level-1>"     #'code-review-section-show-level-1
  "<remap> <magit-section-show-level-1-all>" #'code-review-section-show-level-1-all
  "<remap> <magit-section-show-level-2>"     #'code-review-section-show-level-2
  "<remap> <magit-section-show-level-2-all>" #'code-review-section-show-level-2-all
  "<remap> <magit-section-show-level-3>"     #'code-review-section-show-level-3
  "<remap> <magit-section-show-level-3-all>" #'code-review-section-show-level-3-all
  "<remap> <magit-section-show-level-4>"     #'code-review-section-show-level-4
  "<remap> <magit-section-show-level-4-all>" #'code-review-section-show-level-4-all
  "<remap> <magit-browse-thing>"             #'code-review-browse-mr)

(define-derived-mode code-review-mode magit-diff-mode "Code-Review"
  "Major mode for code review diffs derived from `magit-diff-mode'.

\\{code-review-mode-map}"
  :interactive nil
  :group 'code-review
  (unless code-review--state
    (setq code-review--state (code-review-state--create)))
  (setq code-review--show-line-numbers code-review-show-line-numbers
        code-review--show-comments code-review-show-comments
        code-review--show-resolved-comments code-review-show-resolved-comments)
  (unless (memq code-review--pinned-display '(top buffer frame))
    (setq code-review--pinned-display
          (if (memq code-review-pinned-display '(top buffer frame))
              code-review-pinned-display
            'top)))
  (setq-local bookmark-make-record-function #'code-review--bookmark-record)
  (add-hook 'kill-buffer-hook #'code-review--on-kill-buffer nil t)
  (add-hook 'window-configuration-change-hook
            #'code-review--pinned-on-window-change nil t))

(put 'code-review-mode 'magit-diff-default-arguments
     '("--stat" "--no-ext-diff"))

(cl-defmethod magit-buffer-value (&context (major-mode code-review-mode))
  "Return the value that identifies this `code-review-mode' buffer.
An MR buffer is identified by its label, such as \"MR !7\", so locking
it keeps that request.  Other buffers are identified by their kind,
target, and file filter."
  (if code-review--mr
      (code-review-mr-label code-review--mr)
    (list code-review--kind code-review--target magit-buffer-diff-files)))

;;; Buffer Setup & Refresh

(defun code-review--insert-ordered-diff ()
  "Insert and wash the diff ordered according to current `code-review--state'."
  (unless (and code-review--reuse-cache code-review--raw-diff-cache)
    (let ((raw (code-review-diff-fetch-raw
                code-review--kind
                code-review--target
                magit-buffer-diff-args
                magit-buffer-diff-files)))
      (setq code-review--raw-diff-cache (code-review-diff-parse-raw raw))))
  (let* ((state code-review--state)
         (ordered (code-review-diff-order-blocks
                   code-review--raw-diff-cache
                   (code-review-state-pinned state)
                   (code-review-state-file-order state)
                   (code-review--pin-filter))))
    (if (string-empty-p (string-trim ordered))
        (insert (propertize (if code-review--pinned-buffer-p
                                "No pinned files or hunks.\n"
                              "No changes.\n")
                            'face 'shadow))
      (let ((beg (point)))
        (insert ordered)
        (unless (bolp)
          (insert "\n"))
        (save-restriction
          (narrow-to-region beg (point))
          (goto-char beg)
          (magit-diff-wash-diffs magit-buffer-diff-args))
        (goto-char (point-max))))))

(defun code-review-refresh-buffer ()
  "Refresh the current `code-review-mode' buffer."
  (code-review--ensure-state)
  (code-review--update-header-line)
  (let ((matched nil))
    (pcase code-review--kind
      ('commit
       (setq magit-buffer-revision-oid (magit-commit-oid magit-buffer-revision))
       (magit-insert-section (commitbuf)
         (unless code-review--pinned-buffer-p
           (magit-insert-revision-headers)
           (magit-insert-revision-message)
           (when code-review--threads
             (code-review-comments-insert-general-section code-review--threads)))
         (code-review--insert-ordered-diff)
         (when code-review--threads
           (let ((res (code-review-comments-match-inline
                       magit-root-section code-review--threads)))
             (setq matched (plist-get res :matched))
             (unless code-review--pinned-buffer-p
               (code-review-comments-insert-outdated-section
                (plist-get res :unmatched)))))))
      (_
       (setq magit-buffer-diff-range-oids
             (and magit-buffer-diff-range
                  (magit-hash-range magit-buffer-diff-range)))
       (magit-insert-section (diffbuf)
         (when (and code-review--threads (not code-review--pinned-buffer-p))
           (code-review-comments-insert-general-section code-review--threads))
         (code-review--insert-ordered-diff)
         (when code-review--threads
           (let ((res (code-review-comments-match-inline
                       magit-root-section code-review--threads)))
             (setq matched (plist-get res :matched))
             (unless code-review--pinned-buffer-p
               (code-review-comments-insert-outdated-section
                (plist-get res :unmatched))))))))
    (setq code-review--matched-comments matched)
    (code-review--apply-seen-state)
    (code-review--apply-pin-overlays)
    (if code-review--show-line-numbers
        (code-review-diff-apply-line-numbers)
      (code-review-diff-clear-line-numbers))
    (code-review-comments-apply-overlays
     code-review--matched-comments
     code-review--show-comments
     code-review--show-resolved-comments)
    (setq code-review--comment-wrap-width (code-review-comments--wrap-columns))
    (code-review--update-pinned-view)
    (unless code-review--pinned-buffer-p
      (code-review-changes--refresh-live))))

(defun code-review--setup-buffer (kind target args files &optional locked mr)
  "Create or refresh a `code-review-mode' buffer for KIND and TARGET.
LOCKED is passed to `magit-setup-buffer'.  MR, if non-nil, is the
`code-review-mr' stored in the buffer."
  (require 'magit)
  (let ((range (if (eq kind 'commit)
                   (format "%s^..%s" target target)
                 target))
        (rev (and (eq kind 'commit) target)))
    (magit-setup-buffer #'code-review-mode locked
      (code-review--kind kind)
      (code-review--target target)
      (code-review--mr mr)
      (code-review--threads nil)
      (code-review--matched-comments nil)
      (code-review--pinned-display code-review-pinned-display)
      (magit-buffer-revision rev)
      (magit-buffer-diff-range range)
      (magit-buffer-diff-typearg nil)
      (magit-buffer-diff-type 'committed)
      (magit-buffer-diff-args (or args '("--stat" "--no-ext-diff")))
      (magit-buffer-diff-files files)
      (magit-buffer-diff-files-suspended nil))))

;;; Entry Commands & Magit Integration

;;;###autoload
(defun code-review-diff-range (rev-or-range &optional args files)
  "Open a `code-review-mode' buffer for REV-OR-RANGE.
When called interactively from Magit, uses the active region or prompts
using `magit-diff-read-range-or-commit'."
  (interactive (cons (magit-diff-read-range-or-commit "Review diff for range"
                                                      nil current-prefix-arg)
                     (magit-diff-arguments)))
  (code-review--setup-buffer 'range rev-or-range args files))

;;;###autoload
(defun code-review-show-commit (rev &optional args files module)
  "Open a `code-review-mode' buffer for single commit REV.
Uses the commit at point in Magit buffers, or prompts with prefix arg.
Optional MODULE specifies a submodule path, matching `magit-show-commit'."
  (interactive
   (pcase-let* ((mcommit (magit-section-value-if 'module-commit))
                (atpoint (or mcommit
                             (magit-thing-at-point 'git-revision t)
                             (magit-branch-or-commit-at-point)))
                (`(,args ,files) (magit-diff-arguments 'code-review-mode)))
     (list (or (and (not current-prefix-arg) atpoint)
               (magit-read-branch-or-commit "Review commit" atpoint))
           args
           files
           (and mcommit
                (magit-section-parent-value (magit-current-section))))))
  (let* ((file (magit-file-relative-name))
         (line (and file (line-number-at-pos))))
    (magit-with-toplevel
      (when module
        (setq default-directory
              (expand-file-name (file-name-as-directory module))))
      (unless (magit-commit-oid rev t)
        (user-error "%s cannot be dereferenced as a commit" rev))
      (when file
        (save-buffer))
      (let ((buf (code-review--setup-buffer 'commit rev args files)))
        (when file
          (let ((offset (magit-diff-visit--offset line file "-R" rev))
                (col (current-column)))
            (with-current-buffer buf
              (magit-diff--goto-file-position file offset col))))
        buf))))

;;;###autoload
(defun code-review-dwim (&optional args files)
  "Open `code-review-mode' for the commit or commit range at point/region.
Mirrors `magit-diff-dwim': opens a single commit with
`code-review-show-commit', a highlighted commit range or branch/log
range with `code-review-diff-range', and falls back to Magit for
unstaged, staged, unmerged, or stash contexts."
  (interactive (magit-diff-arguments))
  (let ((default-directory default-directory)
        (section (magit-current-section)))
    (cond
     ((magit-section-match 'module section)
      (setq default-directory
            (expand-file-name
             (file-name-as-directory (oref section value))))
      (code-review-diff-range (oref section range) args files))
     (t
      (when (magit-section-match 'module-commit section)
        (setq args nil
              files nil
              default-directory
              (expand-file-name
               (file-name-as-directory (magit-section-parent-value section)))))
      (pcase (magit-diff--dwim)
        ('unmerged (magit-diff-unmerged args files))
        ('unstaged (magit-diff-unstaged args files))
        ('staged
         (let ((file (magit-file-at-point)))
           (if (and file (equal (cddr (car (magit-file-status file))) '(?D ?U)))
               (magit-diff-unmerged args (list file))
             (magit-diff-staged nil args files))))
        (`(stash . ,value) (magit-stash-show value args))
        (`(commit . ,value)
         (code-review-show-commit value args files))
        ((and range (pred stringp))
         (code-review-diff-range range args files))
        (_ (call-interactively #'code-review-diff-range)))))))

(defun code-review--magit-show-commit-advice (orig-fn rev &optional args files module)
  "Around advice for `magit-show-commit' to open in `code-review-mode'."
  (if (not code-review-replace-magit-show-commit)
      (funcall orig-fn rev args files module)
    (let ((commits (and (use-region-p)
                        (magit-region-values '(commit branch) t))))
      (if commits
          (progn
            (deactivate-mark)
            (code-review-diff-range
             (concat (car (last commits)) ".." (car commits))
             args files))
        (code-review-show-commit rev args files module)))))

;;;###autoload
(defun code-review-open-mr (&optional iid)
  "Open a GitLab/forge Merge Request in `code-review-mode' with review comments.
When IID is nil, prompts with open MRs (prioritizing the current branch).
The buffer is locked to that request, so another review does not reuse
it.  Opening the same request again refreshes its buffer."
  (interactive)
  (magit-with-toplevel
    (let* ((dir default-directory)
           (provider (code-review-forge-detect-provider dir))
           (github-p (eq provider 'github))
           (chosen-iid
            (or iid
                (let* ((mrs (code-review-forge-list-mrs-sync provider dir))
                       (branch (magit-get-current-branch)))
                  (unless mrs
                    (user-error "No open %s found"
                                (if github-p "pull requests" "merge requests")))
                  (let* ((sorted
                          (sort (copy-sequence mrs)
                                (lambda (a b)
                                  (and branch
                                       (equal (code-review-mr-source-branch a) branch)
                                       (not (equal (code-review-mr-source-branch b) branch))))))
                         (candidates
                          (mapcar (lambda (mr)
                                    (cons (format "%s  %s  (%s -> %s)  @%s"
                                                  (code-review-mr-label mr)
                                                  (or (code-review-mr-title mr) "")
                                                  (or (code-review-mr-source-branch mr) "")
                                                  (or (code-review-mr-target-branch mr) "")
                                                  (or (code-review-mr-author mr) ""))
                                          (code-review-mr-id mr)))
                                  sorted))
                         (choice (completing-read
                                  (if github-p "Review PR: " "Review MR: ")
                                  candidates nil t)))
                    (cdr (assoc choice candidates))))))
           (mr (code-review-forge-get-mr-sync provider chosen-iid dir)))
      (code-review--open-mr-buffer mr))))

(defun code-review--open-mr-buffer (mr)
  "Open MR in a locked review buffer and fetch its comments.
MR's commits must be reachable from the current repository.  When they
are missing, offer to run `git fetch'."
  (let* ((github-p (eq (code-review-mr-provider mr) 'github))
         (base (code-review-mr-base-sha mr))
         (head (code-review-mr-head-sha mr))
         (range (if (and base head)
                    (format "%s..%s" base head)
                  (format "%s...%s"
                          (code-review-mr-target-branch mr)
                          (code-review-mr-source-branch mr)))))
    (when (and base head
               (or (not (magit-rev-verify base))
                   (not (magit-rev-verify head))))
      (if (yes-or-no-p (format "%s commits are not present locally. Run `git fetch'? "
                               (if github-p "PR" "MR")))
          (magit-call-git "fetch")
        (user-error "Cannot diff %s without fetching its commits"
                    (code-review-mr-label mr))))
    (let ((buf (code-review--setup-buffer 'range range nil nil t mr)))
      (with-current-buffer buf
        (code-review-fetch-comments))
      buf)))

;;; Bookmarks

(defun code-review--bookmark-name ()
  "Return a default bookmark name for the current review."
  (cond
   (code-review--mr
    (format "code-review(%s)" (code-review-mr-label code-review--mr)))
   ((eq code-review--kind 'commit)
    (format "code-review(%s)" code-review--target))
   (t
    (format "code-review(%s)" code-review--target))))

(defun code-review--bookmark-record ()
  "Return a bookmark record that reopens this code review.
A pinned companion records its source review.  A merge request is
recorded by provider and id; a commit or range is recorded by its
target.  Point is stored the same way as an ordinary bookmark."
  (let ((source (if (and code-review--pinned-buffer-p
                         (buffer-live-p code-review--source-buffer))
                    code-review--source-buffer
                  (current-buffer))))
    (with-current-buffer source
      (unless (and (memq code-review--kind '(commit range))
                   code-review--target)
        (user-error "This code review buffer has no target"))
      (let ((top (magit-toplevel)))
        (unless top
          (user-error "Code review buffer is not in a Git repository"))
        (let ((record (cons (code-review--bookmark-name)
                            (bookmark-make-record-default 'no-file))))
          (bookmark-prop-set record 'handler #'code-review--bookmark-handler)
          (bookmark-prop-set record 'filename (abbreviate-file-name top))
          (bookmark-prop-set record 'code-review-kind code-review--kind)
          (bookmark-prop-set record 'code-review-target code-review--target)
          (bookmark-prop-set record 'code-review-args magit-buffer-diff-args)
          (bookmark-prop-set record 'code-review-files magit-buffer-diff-files)
          (when code-review--mr
            (bookmark-prop-set record 'code-review-mr-id
                               (code-review-mr-id code-review--mr))
            (bookmark-prop-set record 'code-review-mr-provider
                               (code-review-mr-provider code-review--mr)))
          record)))))

(defun code-review--bookmark-goto (bookmark)
  "Move point in the current buffer to the position stored in BOOKMARK."
  (let ((place (bookmark-get-position bookmark))
        (forward-str (bookmark-get-front-context-string bookmark))
        (behind-str (bookmark-get-rear-context-string bookmark)))
    (when place
      (goto-char (min (max place (point-min)) (point-max))))
    (when (and (stringp forward-str)
               (not (string-empty-p forward-str))
               (search-forward forward-str nil t))
      (goto-char (match-beginning 0)))
    (when (and (stringp behind-str)
               (not (string-empty-p behind-str))
               (search-backward behind-str nil t))
      (goto-char (match-end 0)))))

;;;###autoload
(defun code-review--bookmark-handler (bookmark)
  "Recreate the code review stored in BOOKMARK.
Leaves the review buffer current, as `bookmark-jump' requires.
A missing repository signals `bookmark-error-no-filename' so Emacs
can offer to relocate the bookmark."
  (let* ((file (bookmark-get-filename bookmark))
         (dir (and (stringp file)
                   (file-name-as-directory (expand-file-name file)))))
    (unless (and dir (file-directory-p dir))
      (signal 'bookmark-error-no-filename (list 'file-error file)))
    (let* ((default-directory dir)
           (magit-display-buffer-function #'identity)
           (magit-display-buffer-noselect t)
           (mr-id (bookmark-prop-get bookmark 'code-review-mr-id))
           (buf
            (if mr-id
                (code-review--open-mr-buffer
                 (code-review-forge-get-mr-sync
                  (or (bookmark-prop-get bookmark 'code-review-mr-provider)
                      (code-review-forge-detect-provider dir))
                  mr-id
                  dir))
              (let ((kind (bookmark-prop-get bookmark 'code-review-kind))
                    (target (bookmark-prop-get bookmark 'code-review-target))
                    (args (bookmark-prop-get bookmark 'code-review-args))
                    (files (bookmark-prop-get bookmark 'code-review-files)))
                (pcase kind
                  ('commit
                   (unless (magit-commit-oid target t)
                     (user-error "%s cannot be dereferenced as a commit" target))
                   (code-review--setup-buffer 'commit target args files))
                  ('range
                   (unless (stringp target)
                     (user-error "Bookmark has no code review target"))
                   (code-review--setup-buffer 'range target args files))
                  (_ (user-error "Bookmark has no code review target")))))))
      (set-buffer buf)
      (code-review--bookmark-goto bookmark)
      nil)))

(put 'code-review--bookmark-handler 'bookmark-handler-type "Code-Review")

;;; Magit Status: Recent Merge Requests

(defvar code-review--status-mr-cache (make-hash-table :test 'equal)
  "Cache of recent merge requests, keyed by repository root.
Each value is (TIME LIMIT KIND DATA).  KIND is `mrs' or `error'.
DATA is the list of `code-review-mr' structs or an error string.
LIMIT is how many were requested.")

(defvar code-review--status-mr-inflight (make-hash-table :test 'equal)
  "Repository roots with a merge-request list fetch in progress.")

(defvar code-review--status-mrs-hook nil
  "Non-nil when the status section should be on `magit-status-sections-hook'.")

(defvar-keymap magit-code-review-mr-section-map
  :doc "Keymap for a merge request line in the Magit status buffer."
  "<remap> <magit-visit-thing>" #'code-review-status-visit-mr
  "<remap> <magit-browse-thing>" #'code-review-browse-mr)

(defun code-review--status-mr-key ()
  "Return the cache key for the current repository, or nil."
  (when-let* ((top (magit-toplevel)))
    (file-name-as-directory (expand-file-name top))))

(defun code-review--status-mr-limit ()
  "Return how many merge requests to request, capped at the forge maximum."
  (min (max (or code-review-status-mr-count 0) 0) 100))

(defun code-review--status-mr-fresh-p (entry)
  "Return non-nil if cache ENTRY can be shown without fetching."
  (and entry
       (> code-review-status-mr-cache-ttl 0)
       (< (- (float-time) (nth 0 entry)) code-review-status-mr-cache-ttl)
       (or (eq (nth 2 entry) 'error)
           (>= (nth 1 entry) (code-review--status-mr-limit)))))

(defun code-review--status-mr-heading (&optional mrs)
  "Return the status heading for MRS, or for the current forge."
  (if (eq (or (and mrs (code-review-mr-provider (car mrs)))
              (code-review-forge-detect-provider))
          'github)
      "Pull requests"
    "Merge requests"))

(defun code-review--status-mr-line (mr)
  "Return one status-buffer line for MR."
  (let ((author (code-review-mr-author mr)))
    (concat
     (propertize (code-review-mr-label mr) 'font-lock-face 'magit-hash)
     "  "
     (or (code-review-mr-title mr) "")
     "  ("
     (propertize (or (code-review-mr-source-branch mr) "")
                 'font-lock-face 'magit-branch-local)
     " -> "
     (propertize (or (code-review-mr-target-branch mr) "")
                 'font-lock-face 'magit-branch-remote)
     ")"
     (when author
       (concat "  "
               (propertize (concat "@" author)
                           'font-lock-face 'magit-log-author))))))

(defun code-review--insert-status-mr-note (text face)
  "Insert a merge-request section whose body is TEXT, faced with FACE."
  (magit-insert-section (code-review-mrs nil
                                         (not code-review-status-mr-section-open))
    (magit-insert-heading (code-review--status-mr-heading))
    (insert (propertize (concat text "\n") 'font-lock-face face))
    (insert ?\n)))

(defun code-review--insert-status-mrs (kind data)
  "Insert the status merge-request section for KIND and DATA."
  (pcase kind
    ('loading
     (code-review--insert-status-mr-note "Loading..." 'magit-dimmed))
    ('error
     (code-review--insert-status-mr-note
      (replace-regexp-in-string
       "[[:space:]\n]+" " "
       (string-trim (or data "Failed to list merge requests")))
      'error))
    ('mrs
     (let ((mrs (seq-take (or data '()) code-review-status-mr-count)))
       (when mrs
         (magit-insert-section (code-review-mrs nil
                                                (not code-review-status-mr-section-open))
           (magit-insert-heading (length mrs) (code-review--status-mr-heading mrs))
           (dolist (mr mrs)
             (magit-insert-section (code-review-mr (code-review-mr-id mr))
               (insert (code-review--status-mr-line mr) ?\n)))
           (insert ?\n)))))))

(defun code-review--refresh-status-buffer (buf)
  "Refresh Magit status buffer BUF if it is still live."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when (derived-mode-p 'magit-status-mode)
        (magit-refresh-buffer)))))

(defun code-review--refresh-status-buffers (key)
  "Refresh Magit status buffers whose repository cache key is KEY.
Defers the refresh when called from inside one, so a forge response that
arrives while the status buffer is still being built cannot rebuild it."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (and (derived-mode-p 'magit-status-mode)
                   (equal (ignore-errors (code-review--status-mr-key)) key))
          (if magit--refreshing-buffer-p
              (run-with-timer 0 nil #'code-review--refresh-status-buffer buf)
            (code-review--refresh-status-buffer buf)))))))

(defun code-review--status-cache-store (key limit kind data)
  "Store KIND and DATA for KEY, requested with LIMIT, and refresh status.
Refresh only when the new entry is still fresh.  A zero TTL would
otherwise refresh, see a stale entry, and fetch again."
  (puthash key (list (float-time) limit kind data) code-review--status-mr-cache)
  (remhash key code-review--status-mr-inflight)
  (when (code-review--status-mr-fresh-p (gethash key code-review--status-mr-cache))
    (code-review--refresh-status-buffers key)))

(defun code-review--fetch-status-mrs (key)
  "Fetch recent merge requests for repository KEY, unless one is in flight."
  (unless (gethash key code-review--status-mr-inflight)
    (puthash key t code-review--status-mr-inflight)
    (let ((limit (code-review--status-mr-limit)))
      (condition-case err
          (code-review-forge-list-mrs
           (code-review-forge-detect-provider key)
           (lambda (mrs fetch-err)
             (code-review--status-cache-store
              key limit
              (if fetch-err 'error 'mrs)
              (if fetch-err fetch-err (or mrs '()))))
           key
           limit)
        (error
         (code-review--status-cache-store
          key limit 'error (error-message-string err)))))))

(defun code-review-insert-recent-mrs ()
  "Insert the most recently updated open merge requests.
The list is cached for `code-review-status-mr-cache-ttl' seconds.
A missing or stale cache does not block the status refresh: cached
rows are inserted immediately, and a new list is fetched afterwards.
With no cache yet, a \"Loading...\" line is inserted until the fetch
finishes.  RET on a request opens it with `code-review-open-mr'.
`C-c C-o' opens that request in a browser.
The section starts collapsed unless `code-review-status-mr-section-open'
is non-nil.  Does nothing when `code-review-status-insert-mrs' is nil."
  (when (and code-review-status-insert-mrs
             (natnump code-review-status-mr-count)
             (> code-review-status-mr-count 0)
             (code-review-forge-remote-url))
    (when-let* ((key (code-review--status-mr-key)))
      (let* ((entry (gethash key code-review--status-mr-cache))
             (fresh (code-review--status-mr-fresh-p entry)))
        (if entry
            (code-review--insert-status-mrs (nth 2 entry) (nth 3 entry))
          (code-review--insert-status-mrs 'loading nil))
        (unless fresh
          (code-review--fetch-status-mrs key))))))

(defun code-review--cached-status-mr (id)
  "Return the cached status merge request whose id is ID, or nil."
  (let* ((key (code-review--status-mr-key))
         (entry (and key (gethash key code-review--status-mr-cache))))
    (when (and entry (eq (nth 2 entry) 'mrs))
      (seq-find (lambda (mr) (equal (code-review-mr-id mr) id))
                (nth 3 entry)))))

(defun code-review-status-visit-mr ()
  "Open the merge request at point in `code-review-mode'."
  (interactive)
  (let ((section (magit-current-section)))
    (if (and section (eq (oref section type) 'code-review-mr))
        (code-review-open-mr (oref section value))
      (user-error "No merge request at point"))))

(defun code-review-browse-mr ()
  "Open a merge request in a browser.
On a Magit status request line, browse that request.  Magit binds this
to `C-c C-o' there.  In a review buffer, browse the associated request
when point is not already on a URL; otherwise use `magit-browse-thing'."
  (interactive)
  (let* ((section (magit-current-section))
         (status-mr (and section
                         (eq (oref section type) 'code-review-mr)
                         (code-review--cached-status-mr (oref section value))))
         (status-url (and status-mr (code-review-mr-web-url status-mr)))
         (buffer-url (and (eq major-mode 'code-review-mode)
                          code-review--mr
                          (code-review-mr-web-url code-review--mr))))
    (cond
     ((and (stringp status-url) (not (string-empty-p status-url)))
      (browse-url status-url))
     ((and section (eq (oref section type) 'code-review-mr))
      (user-error "No URL for this merge request"))
     ((thing-at-point 'url t)
      (call-interactively #'magit-browse-thing))
     ((and (stringp buffer-url) (not (string-empty-p buffer-url)))
      (browse-url buffer-url))
     ((eq major-mode 'code-review-mode)
      (call-interactively #'magit-browse-thing))
     (t
      (user-error "No merge request at point")))))

(defun code-review--ensure-status-mrs-hook ()
  "Add `code-review-insert-recent-mrs' once `magit-status' is loaded.
Place it immediately before untracked files."
  (when code-review--status-mrs-hook
    (magit-add-section-hook 'magit-status-sections-hook
                            #'code-review-insert-recent-mrs
                            #'magit-insert-untracked-files)))

;;;###autoload
(defun code-review-setup-magit-integration ()
  "Register `code-review-mode' commands in Magit.
- When `code-review-replace-magit-diff-dwim' is non-nil, replaces `d d'
  (`magit-diff-dwim') with `code-review-dwim' and moves `magit-diff-dwim'
  to `D'.
- When `code-review-replace-magit-show-commit' is non-nil, redirects
  `magit-show-commit' (including RET on commits or highlighted commit
  ranges) to `code-review-mode'.
- Adds `code-review-insert-recent-mrs' to `magit-status-sections-hook',
  immediately before untracked files.  That section lists the last
  `code-review-status-mr-count' open merge requests without blocking
  status refresh, and reuses the list for
  `code-review-status-mr-cache-ttl' seconds.  It starts collapsed;
  set `code-review-status-mr-section-open' to expand it.  Set
  `code-review-status-insert-mrs' to nil to disable it."
  (setq code-review--status-mrs-hook t)
  (if (featurep 'magit-status)
      (code-review--ensure-status-mrs-hook)
    (with-eval-after-load 'magit-status
      (code-review--ensure-status-mrs-hook)))
  (with-eval-after-load 'magit-diff
    (when code-review-replace-magit-diff-dwim
      (transient-replace-suffix 'magit-diff "d"
        '("d" "Review dwim" code-review-dwim))
      (unless (ignore-errors (transient-get-suffix 'magit-diff "D"))
        (transient-append-suffix 'magit-diff "d"
          '("D" "Magit diff dwim" magit-diff-dwim))))
    (when code-review-replace-magit-show-commit
      (advice-add 'magit-show-commit :around
                  #'code-review--magit-show-commit-advice))
    (unless (ignore-errors (transient-get-suffix 'magit-diff "R"))
      (transient-append-suffix 'magit-diff "r"
        '("R" "Review range" code-review-diff-range)))
    (unless (ignore-errors (transient-get-suffix 'magit-diff "C"))
      (transient-append-suffix 'magit-diff "c"
        '("C" "Review commit" code-review-show-commit)))
    (unless (ignore-errors (transient-get-suffix 'magit-diff "M"))
      (transient-append-suffix 'magit-diff "C"
        '("M" "Review MR" code-review-open-mr)))))

;;;###autoload
(defun code-review-teardown-magit-integration ()
  "Remove `code-review-mode' advice on `magit-show-commit' and the status section."
  (interactive)
  (setq code-review--status-mrs-hook nil)
  (remove-hook 'magit-status-sections-hook #'code-review-insert-recent-mrs)
  (advice-remove 'magit-show-commit #'code-review--magit-show-commit-advice))

;;; Evil Integration

(defun code-review--setup-evil ()
  "Configure Evil initial state and keybindings for `code-review-mode'."
  (when (fboundp 'evil-set-initial-state)
    (let ((state (if (boundp 'evil-collection-magit-state)
                     evil-collection-magit-state
                   'normal)))
      (evil-set-initial-state 'code-review-mode state)))
  (when (fboundp 'evil-define-key*)
    (evil-define-key* '(normal motion visual) code-review-mode-map
      "s"  #'code-review-toggle-seen
      "p"  #'code-review-toggle-pin
      "P"  #'code-review-set-pinned-display
      "#"  #'code-review-toggle-line-numbers
      "K"  #'code-review-move-file-up
      "J"  #'code-review-move-file-down
      "R"  #'code-review-reset-state
      "T"  #'code-review-toggle-changes-tree
      "c"  nil
      "ct" #'code-review-toggle-comments
      "cR" #'code-review-toggle-resolved-comments
      "cf" #'code-review-fetch-comments
      "]c" #'code-review-next-comment
      "[c" #'code-review-previous-comment
      "]t" #'code-review-next-comment-thread
      "[t" #'code-review-previous-comment-thread
      "z"  nil
      "za" #'magit-section-toggle
      "zo" #'magit-section-show
      "zc" #'magit-section-hide
      "zC" #'magit-section-hide-children
      "zO" #'code-review-section-show-children
      "zr" #'code-review-section-show-level-4-all
      "zm" #'code-review-section-show-level-1-all
      "z1" #'code-review-section-show-level-1-all
      "z2" #'code-review-section-show-level-2-all
      "z3" #'code-review-section-show-level-3-all
      "z4" #'code-review-section-show-level-4-all)))

(with-eval-after-load 'evil
  (code-review--setup-evil))

(provide 'code-review-mode)
;;; code-review-mode.el ends here
