;;; code-review-state.el --- Persistent state for code-review-mode -*- lexical-binding: t; -*-

;;; Commentary:

;; Manages per-commit and per-range review state (`seen', `pinned',
;; `file-order') with canonical OID key resolution and atomic Lisp file
;; persistence with LRU eviction.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'magit-git)

;;; Customization

(defcustom code-review-state-file
  (expand-file-name "etc/code-review-state.eld" user-emacs-directory)
  "File where `code-review-mode' persists per-commit/range review state.
Set to nil to disable persistence across sessions."
  :type '(choice (file :tag "State file path")
                 (const :tag "Disable persistence" nil))
  :group 'code-review)

(defcustom code-review-state-max-entries 200
  "Maximum number of entries retained in `code-review-state-file'.
Oldest entries (by last-updated timestamp) are evicted when exceeded."
  :type 'integer
  :group 'code-review)

;;; State Struct

(cl-defstruct (code-review-state (:constructor code-review-state--create))
  "Per-review mutable state for a `code-review-mode' buffer."
  (seen nil)
  (pinned nil)
  (file-order nil)
  (updated-at 0.0))

(defun code-review-state-empty-p (state)
  "Return non-nil if STATE has no seen, pinned, or file-order entries."
  (and (null (code-review-state-seen state))
       (null (code-review-state-pinned state))
       (null (code-review-state-file-order state))))

;;; Canonical Review Keys

(defun code-review-state--resolve-oid (rev)
  "Resolve git REV to a full commit OID, or return REV unchanged."
  (let ((ref (if (or (null rev) (string-empty-p rev)) "HEAD" rev)))
    (or (magit-rev-parse "--verify" (concat ref "^{commit}"))
        (magit-rev-parse "--verify" ref)
        ref)))

(defun code-review-state--repo-id ()
  "Return a normalized identifier string for the current Git repository."
  (when-let* ((git-dir (ignore-errors (magit-gitdir))))
    (abbreviate-file-name (file-truename git-dir))))

(defun code-review-state-canonical-key (kind target)
  "Return a canonical persistence key for KIND (`commit' or `range') and TARGET.
Resolves branch/tag/relative names to full 40-char OIDs so aliases for
the same commits share state while rebased commits get fresh state."
  (when-let* ((repo (code-review-state--repo-id))
              (target (and (stringp target) (not (string-empty-p target)) target)))
    (pcase kind
      ('commit
       (list repo 'commit (code-review-state--resolve-oid target)))
      (_
       (cond
        ((string-match "\\`\\(.*?\\)\\(\\.\\.\\.\\|\\.\\.\\)\\(.*\\)\\'" target)
         (let* ((left (match-string 1 target))
                (op (match-string 2 target))
                (right (match-string 3 target))
                (oid-a (code-review-state--resolve-oid left))
                (oid-b (code-review-state--resolve-oid right)))
           (list repo 'range oid-a oid-b op)))
        (t
         (list repo 'worktree (code-review-state--resolve-oid target))))))))

;;; Serialization & Atomic Disk Storage

(defun code-review-state--to-plist (state)
  "Serialize STATE struct into a readable plist."
  (list :seen (code-review-state-seen state)
        :pinned (code-review-state-pinned state)
        :file-order (code-review-state-file-order state)
        :updated-at (code-review-state-updated-at state)))

(defun code-review-state--from-plist (plist)
  "Deserialize PLIST into a `code-review-state' struct."
  (code-review-state--create
   :seen (copy-sequence (plist-get plist :seen))
   :pinned (copy-sequence (plist-get plist :pinned))
   :file-order (copy-sequence (plist-get plist :file-order))
   :updated-at (or (plist-get plist :updated-at) 0.0)))

(defun code-review-state--read-store ()
  "Read persisted alist from `code-review-state-file', or return nil."
  (when (and code-review-state-file
             (file-readable-p code-review-state-file))
    (condition-case nil
        (with-temp-buffer
          (insert-file-contents code-review-state-file)
          (goto-char (point-min))
          (unless (eobp)
            (let ((data (read (current-buffer))))
              (when (listp data) data))))
      (error nil))))

(defun code-review-state--prune-store (store max-entries)
  "Return STORE pruned to at most MAX-ENTRIES most recently updated entries."
  (let ((sorted (sort (copy-sequence store)
                      (lambda (a b)
                        (> (or (plist-get (cdr a) :updated-at) 0.0)
                           (or (plist-get (cdr b) :updated-at) 0.0))))))
    (if (and (integerp max-entries) (> max-entries 0) (> (length sorted) max-entries))
        (seq-take sorted max-entries)
      sorted)))

(defun code-review-state--write-store (store)
  "Atomically write STORE alist to `code-review-state-file'."
  (when code-review-state-file
    (let* ((file (expand-file-name code-review-state-file))
           (dir (file-name-directory file))
           (pruned (code-review-state--prune-store
                    store code-review-state-max-entries)))
      (unless (file-directory-p dir)
        (make-directory dir t))
      (let ((tmp (make-temp-file (expand-file-name ".code-review-state-" dir))))
        (unwind-protect
            (progn
              (with-temp-file tmp
                (let ((print-length nil)
                      (print-level nil)
                      (print-circle nil))
                  (insert ";; -*- mode: emacs-lisp; coding: utf-8; -*-\n")
                  (prin1 pruned (current-buffer))
                  (insert "\n")))
              (rename-file tmp file t))
          (when (file-exists-p tmp)
            (ignore-errors (delete-file tmp))))))))

;;; Public Persistence API

(defun code-review-state-load (key)
  "Load `code-review-state' for canonical KEY, or return a fresh state."
  (if-let* ((key key)
            (store (code-review-state--read-store))
            (entry (assoc key store)))
      (code-review-state--from-plist (cdr entry))
    (code-review-state--create)))

(defun code-review-state-save (key state)
  "Persist STATE under canonical KEY in `code-review-state-file'."
  (when (and key code-review-state-file state)
    (let* ((store (code-review-state--read-store))
           (filtered (cl-remove key store :key #'car :test #'equal)))
      (if (code-review-state-empty-p state)
          (code-review-state--write-store filtered)
        (setf (code-review-state-updated-at state) (float-time))
        (code-review-state--write-store
         (cons (cons key (code-review-state--to-plist state)) filtered))))))

(defun code-review-state-delete (key)
  "Remove persisted entry for canonical KEY from `code-review-state-file'."
  (when (and key code-review-state-file)
    (let* ((store (code-review-state--read-store))
           (filtered (cl-remove key store :key #'car :test #'equal)))
      (code-review-state--write-store filtered))))

(provide 'code-review-state)
;;; code-review-state.el ends here
