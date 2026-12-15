;;; code-review-forge.el --- Forge provider interface for code-review-mode -*- lexical-binding: t; -*-

;;; Commentary:

;; Provider-agnostic data models, async subprocess runner, multi-page JSON
;; parser, and generic forge interface for fetching MR/PR metadata and
;; code review discussion threads, and for posting replies, inline
;; comments, general notes, and thread resolution.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'magit-git)

;;; Customization

(defcustom code-review-glab-executable "glab"
  "Path or name of the GitLab CLI (`glab') executable."
  :type 'string
  :group 'code-review)

(defcustom code-review-gh-executable "gh"
  "Path or name of the GitHub CLI (`gh') executable."
  :type 'string
  :group 'code-review)

(defcustom code-review-show-system-notes nil
  "Whether to include system-generated notes (e.g. commit/label events)."
  :type 'boolean
  :group 'code-review)

;;; Normalized Data Models

(cl-defstruct (code-review-mr (:constructor code-review-mr--create))
  "Normalized Merge Request / Pull Request metadata."
  id
  title
  author
  state
  source-branch
  target-branch
  base-sha
  start-sha
  head-sha
  web-url
  provider)

(defun code-review-mr-label (mr)
  "Return a short label for MR, such as \"MR !7\" or \"PR #7\"."
  (format (if (eq (code-review-mr-provider mr) 'github) "PR #%s" "MR !%s")
          (code-review-mr-id mr)))

(cl-defstruct (code-review-note (:constructor code-review-note--create))
  "A single comment/note inside a review thread."
  id
  author
  body
  created-at
  updated-at
  system-p)

(cl-defstruct (code-review-thread (:constructor code-review-thread--create))
  "A discussion thread, either inline on a diff line or general on the MR."
  id
  kind          ; `inline' or `general'
  old-path
  new-path
  old-line
  new-line
  outdated-p
  resolvable-p
  resolved-p
  notes         ; list of `code-review-note'
  position)     ; raw provider position metadata

;;; JSON & Process Helpers

(defun code-review-forge-parse-json-pages (text)
  "Parse JSON TEXT, supporting concatenated arrays from `--paginate'.
Returns an alist for a single JSON object, a flat list for one or more
JSON arrays, or nil for empty input."
  (when (and (stringp text) (not (string-empty-p (string-trim text))))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (let (chunks)
        (skip-chars-forward " \t\n\r")
        (while (not (eobp))
          (push (json-parse-buffer :object-type 'alist
                                   :array-type 'list
                                   :null-object nil
                                   :false-object nil)
                chunks)
          (skip-chars-forward " \t\n\r"))
        (setq chunks (nreverse chunks))
        (cond
         ((null chunks) nil)
         ((= (length chunks) 1) (car chunks))
         (t (apply #'nconc chunks)))))))

(defun code-review-forge-run-async (program args callback &optional directory input)
  "Run PROGRAM with ARGS asynchronously and invoke CALLBACK.
CALLBACK is called as (CALLBACK STDOUT ERR), where ERR is nil on success
or an error message string on failure.  Optional DIRECTORY sets
`default-directory' for the process; optional INPUT string is written
to the process stdin."
  (if (not (executable-find program))
      (funcall callback nil
               (format "Executable `%s' not found in PATH" program))
    (let* ((default-directory (or directory default-directory))
           (out-buf (generate-new-buffer " *code-review-forge-out*"))
           (err-buf (generate-new-buffer " *code-review-forge-err*"))
           (proc
            (make-process
             :name (format "code-review-%s" program)
             :buffer out-buf
             :stderr err-buf
             :command (cons program args)
             :connection-type 'pipe
             :coding 'utf-8-unix
             :noquery t
             :sentinel
             (lambda (p _event)
               (when (memq (process-status p) '(exit signal))
                 (let (stdout stderr exit-code)
                   (unwind-protect
                       (progn
                         (setq exit-code (process-exit-status p))
                         (when (buffer-live-p out-buf)
                           (with-current-buffer out-buf
                             (setq stdout (buffer-string))))
                         (when (buffer-live-p err-buf)
                           (with-current-buffer err-buf
                             (setq stderr (buffer-string)))))
                     (when (buffer-live-p out-buf) (kill-buffer out-buf))
                     (when (buffer-live-p err-buf) (kill-buffer err-buf)))
                   (if (and (eq (process-status p) 'exit) (= exit-code 0))
                       (funcall callback (or stdout "") nil)
                     (let ((msg (string-trim (if (and stderr (not (string-empty-p stderr)))
                                                 stderr
                                               (or stdout "")))))
                       (funcall callback nil
                                (if (string-empty-p msg)
                                    (format "`%s' exited with status %s" program exit-code)
                                  msg))))))))))
      (when input
        (process-send-string proc input)
        (process-send-eof proc))
      proc)))

(defun code-review-forge-run-sync (program args &optional directory)
  "Run PROGRAM with ARGS synchronously in DIRECTORY and return stdout string.
Signals a `user-error' if PROGRAM is missing or exits non-zero."
  (unless (executable-find program)
    (user-error "Executable `%s' not found in PATH" program))
  (let ((default-directory (or directory default-directory))
        (err-file (make-temp-file "code-review-forge-err-")))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process program nil
                               (list t err-file) nil args)))
            (if (and (integerp status) (= status 0))
                (buffer-string)
              (let ((err (with-temp-buffer
                           (insert-file-contents err-file)
                           (string-trim (buffer-string)))))
                (user-error "%s failed: %s" program
                            (if (string-empty-p err)
                                (format "exit status %s" status)
                              err))))))
      (when (file-exists-p err-file)
        (ignore-errors (delete-file err-file))))))

;;; Provider Detection & Generics

(defun code-review-forge-remote-url (&optional directory)
  "Return the origin URL for DIRECTORY, or the first remote's URL."
  (let ((default-directory (or directory default-directory)))
    (or (ignore-errors (magit-get "remote.origin.url"))
        (when-let* ((remotes (ignore-errors (magit-list-remotes))))
          (ignore-errors (magit-get "remote" (car remotes) "url"))))))

(defun code-review-forge-detect-provider (&optional directory)
  "Detect forge provider symbol (`gitlab' or `github') for DIRECTORY.
A remote on `github.com' selects GitHub.  Every other remote, including
GitLab and self-hosted GitLab, selects GitLab."
  (let ((url (code-review-forge-remote-url directory)))
    (cond
     ((and url (string-match-p "github\\.com" url)) 'github)
     (t 'gitlab))))

(cl-defgeneric code-review-forge-list-mrs (provider callback &optional directory limit)
  "Asynchronously list open MRs/PRs for PROVIDER and call (CALLBACK MRS ERR).
When LIMIT is a positive integer, ask for that many, most recently
updated first.  Providers cap LIMIT at 100.")

(cl-defgeneric code-review-forge-list-mrs-sync (provider &optional directory limit)
  "Synchronously list open MRs/PRs for PROVIDER in DIRECTORY.
When LIMIT is a positive integer, ask for that many, most recently
updated first.  Providers cap LIMIT at 100.")

(cl-defgeneric code-review-forge-get-mr (provider id callback &optional directory)
  "Asynchronously fetch MR/PR metadata for ID and call (CALLBACK MR ERR).")

(cl-defgeneric code-review-forge-get-mr-sync (provider id &optional directory)
  "Synchronously fetch MR/PR metadata for ID in DIRECTORY.")

(cl-defgeneric code-review-forge-find-mr-for-branch (provider branch callback &optional directory)
  "Asynchronously find open MR/PR for BRANCH and call (CALLBACK MR ERR).")

(cl-defgeneric code-review-forge-find-mr-for-commit (provider sha callback &optional directory)
  "Asynchronously find MR/PR containing commit SHA and call (CALLBACK MR ERR).")

(cl-defgeneric code-review-forge-fetch-discussions (provider mr-id callback &optional directory)
  "Asynchronously fetch threads for MR-ID and call (CALLBACK THREADS ERR).")

(cl-defgeneric code-review-forge-post-reply (provider mr-id discussion-id body callback &optional directory)
  "Post BODY as a reply on DISCUSSION-ID of MR-ID.
Call (CALLBACK RESULT ERR)."
  (ignore mr-id discussion-id body callback directory)
  (user-error "Forge provider `%s' does not support posting comments" provider))

(cl-defgeneric code-review-forge-post-inline-comment (provider mr-id position body callback &optional directory)
  "Post BODY as a new inline comment on MR-ID at POSITION.
POSITION is a plist with :base-sha, :start-sha, :head-sha, :old-path,
:new-path, and optional :old-line and :new-line.  Call (CALLBACK RESULT ERR)."
  (ignore mr-id position body callback directory)
  (user-error "Forge provider `%s' does not support posting comments" provider))

(cl-defgeneric code-review-forge-post-general-note (provider mr-id body callback &optional directory)
  "Post BODY as a general note on MR-ID.  Call (CALLBACK RESULT ERR)."
  (ignore mr-id body callback directory)
  (user-error "Forge provider `%s' does not support posting comments" provider))

(cl-defgeneric code-review-forge-set-resolved (provider mr-id discussion-id resolved-p callback &optional directory)
  "Set DISCUSSION-ID on MR-ID resolved when RESOLVED-P is non-nil.
Call (CALLBACK RESULT ERR)."
  (ignore mr-id discussion-id resolved-p callback directory)
  (user-error "Forge provider `%s' does not support resolving threads" provider))

(cl-defgeneric code-review-forge-edit-note (provider mr-id discussion-id note-id body callback &optional directory)
  "Replace NOTE-ID in DISCUSSION-ID on MR-ID with BODY.
Call (CALLBACK RESULT ERR)."
  (ignore mr-id discussion-id note-id body callback directory)
  (user-error "Forge provider `%s' does not support editing comments" provider))

(cl-defgeneric code-review-forge-delete-note (provider mr-id discussion-id note-id callback &optional directory)
  "Delete NOTE-ID from DISCUSSION-ID on MR-ID.  Call (CALLBACK RESULT ERR)."
  (ignore mr-id discussion-id note-id callback directory)
  (user-error "Forge provider `%s' does not support deleting comments" provider))

(provide 'code-review-forge)
;;; code-review-forge.el ends here
