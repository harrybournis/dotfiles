;;; code-review-forge-gitlab.el --- GitLab (`glab') provider for code-review-mode -*- lexical-binding: t; -*-

;;; Commentary:

;; GitLab forge provider using the `glab api' CLI to fetch Merge Request
;; metadata and inline/general code review discussions, and to post
;; replies, inline comments, general notes, and thread resolution.
;; Comment bodies are sent as a JSON request body on stdin so quotes,
;; newlines, and leading "@" are preserved.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'code-review-forge)

;;; `glab api' Wrappers

(defun code-review-forge-gitlab--api-args (endpoint &optional paginate)
  "Build `glab' argument list for ENDPOINT, optionally with `--paginate'."
  (if paginate
      (list "api" "--paginate" endpoint)
    (list "api" endpoint)))

(defun code-review-forge-gitlab--api-async (endpoint callback &optional paginate directory)
  "Call `glab api' on ENDPOINT asynchronously and pass parsed JSON to CALLBACK."
  (code-review-forge-run-async
   code-review-glab-executable
   (code-review-forge-gitlab--api-args endpoint paginate)
   (lambda (stdout err)
     (if err
         (funcall callback nil err)
       (condition-case parse-err
           (funcall callback (code-review-forge-parse-json-pages stdout) nil)
         (error
          (funcall callback nil
                   (format "Failed to parse glab JSON: %s"
                           (error-message-string parse-err)))))))
   directory))

(defun code-review-forge-gitlab--api-sync (endpoint &optional paginate directory)
  "Call `glab api' on ENDPOINT synchronously and return parsed JSON."
  (let ((stdout (code-review-forge-run-sync
                 code-review-glab-executable
                 (code-review-forge-gitlab--api-args endpoint paginate)
                 directory)))
    (code-review-forge-parse-json-pages stdout)))

;;; JSON Normalizers

(defun code-review-forge-gitlab--parse-mr (alist)
  "Normalize GitLab MR JSON ALIST into a `code-review-mr' struct."
  (when alist
    (let ((diff-refs (alist-get 'diff_refs alist))
          (author (alist-get 'author alist)))
      (code-review-mr--create
       :id (alist-get 'iid alist)
       :title (alist-get 'title alist)
       :author (or (alist-get 'username author)
                   (alist-get 'name author))
       :state (alist-get 'state alist)
       :source-branch (alist-get 'source_branch alist)
       :target-branch (alist-get 'target_branch alist)
       :base-sha (alist-get 'base_sha diff-refs)
       :start-sha (alist-get 'start_sha diff-refs)
       :head-sha (or (alist-get 'head_sha diff-refs)
                     (alist-get 'sha alist))
       :web-url (alist-get 'web_url alist)
       :provider 'gitlab))))

(defun code-review-forge-gitlab--parse-note (alist)
  "Normalize a GitLab note JSON ALIST into a `code-review-note' struct."
  (let ((author (alist-get 'author alist)))
    (code-review-note--create
     :id (alist-get 'id alist)
     :author (or (alist-get 'username author)
                 (alist-get 'name author)
                 "unknown")
     :body (or (alist-get 'body alist) "")
     :created-at (alist-get 'created_at alist)
     :updated-at (alist-get 'updated_at alist)
     :system-p (and (alist-get 'system alist) t))))

(defun code-review-forge-gitlab--parse-discussion (disc)
  "Normalize a single GitLab discussion DISC into a `code-review-thread', or nil."
  (let* ((raw-notes (alist-get 'notes disc))
         (filtered-raw
          (if code-review-show-system-notes
              raw-notes
            (seq-remove (lambda (n) (alist-get 'system n)) raw-notes))))
    (when filtered-raw
      (let* ((first-raw (car filtered-raw))
             (pos (alist-get 'position first-raw))
             (pos-type (and pos (alist-get 'position_type pos)))
             (old-path (and pos (alist-get 'old_path pos)))
             (new-path (and pos (alist-get 'new_path pos)))
             (old-line (and pos (alist-get 'old_line pos)))
             (new-line (and pos (alist-get 'new_line pos)))
             (inline-p (and pos
                            (or new-path old-path)
                            (member pos-type '("text" "file" nil))))
             (resolvable (and (seq-some (lambda (n) (alist-get 'resolvable n))
                                        filtered-raw)
                              t))
             (resolved (and resolvable
                            (seq-every-p (lambda (n)
                                           (or (not (alist-get 'resolvable n))
                                               (alist-get 'resolved n)))
                                         filtered-raw)
                            t)))
        (code-review-thread--create
         :id (alist-get 'id disc)
         :kind (if inline-p 'inline 'general)
         :old-path old-path
         :new-path new-path
         :old-line old-line
         :new-line new-line
         :outdated-p (and inline-p (null old-line) (null new-line)
                          (equal pos-type "text"))
         :resolvable-p resolvable
         :resolved-p resolved
         :notes (mapcar #'code-review-forge-gitlab--parse-note filtered-raw)
         :position pos)))))

(defun code-review-forge-gitlab-parse-discussions (raw-list)
  "Normalize a list of GitLab discussion alists RAW-LIST into threads."
  (delq nil (mapcar #'code-review-forge-gitlab--parse-discussion raw-list)))

;;; Provider Method Implementations

(defun code-review-forge-gitlab--open-mrs-endpoint (&optional limit)
  "Return the open merge-request list endpoint.
When LIMIT is a positive integer, request that many (at most 100),
most recently updated first."
  (if (and (integerp limit) (> limit 0))
      (format "projects/:fullpath/merge_requests?state=opened&order_by=updated_at&sort=desc&per_page=%d"
              (min limit 100))
    "projects/:fullpath/merge_requests?state=opened&per_page=50"))

(cl-defmethod code-review-forge-list-mrs ((_provider (eql gitlab)) callback &optional directory limit)
  "Asynchronously list open GitLab MRs."
  (code-review-forge-gitlab--api-async
   (code-review-forge-gitlab--open-mrs-endpoint limit)
   (lambda (data err)
     (if err
         (funcall callback nil err)
       (funcall callback
                (mapcar #'code-review-forge-gitlab--parse-mr data)
                nil)))
   nil directory))

(cl-defmethod code-review-forge-list-mrs-sync ((_provider (eql gitlab)) &optional directory limit)
  "Synchronously list open GitLab MRs."
  (mapcar #'code-review-forge-gitlab--parse-mr
          (code-review-forge-gitlab--api-sync
           (code-review-forge-gitlab--open-mrs-endpoint limit)
           nil directory)))

(cl-defmethod code-review-forge-get-mr ((_provider (eql gitlab)) id callback &optional directory)
  "Asynchronously fetch GitLab MR metadata for IID ID."
  (code-review-forge-gitlab--api-async
   (format "projects/:fullpath/merge_requests/%s" id)
   (lambda (data err)
     (if err
         (funcall callback nil err)
       (funcall callback (code-review-forge-gitlab--parse-mr data) nil)))
   nil directory))

(cl-defmethod code-review-forge-get-mr-sync ((_provider (eql gitlab)) id &optional directory)
  "Synchronously fetch GitLab MR metadata for IID ID."
  (code-review-forge-gitlab--parse-mr
   (code-review-forge-gitlab--api-sync
    (format "projects/:fullpath/merge_requests/%s" id)
    nil directory)))

(cl-defmethod code-review-forge-find-mr-for-branch ((_provider (eql gitlab)) branch callback &optional directory)
  "Asynchronously find open GitLab MR for source BRANCH."
  (code-review-forge-gitlab--api-async
   (format "projects/:fullpath/merge_requests?state=opened&source_branch=%s"
           (url-hexify-string branch))
   (lambda (data err)
     (if err
         (funcall callback nil err)
       (funcall callback
                (and (car data)
                     (code-review-forge-gitlab--parse-mr (car data)))
                nil)))
   nil directory))

(cl-defmethod code-review-forge-find-mr-for-commit ((_provider (eql gitlab)) sha callback &optional directory)
  "Asynchronously find GitLab MR associated with commit SHA."
  (code-review-forge-gitlab--api-async
   (format "projects/:fullpath/repository/commits/%s/merge_requests" sha)
   (lambda (data err)
     (if err
         (funcall callback nil err)
       (let* ((opened (seq-find (lambda (m) (equal (alist-get 'state m) "opened"))
                                data))
              (mr (or opened (car data))))
         (funcall callback
                  (and mr (code-review-forge-gitlab--parse-mr mr))
                  nil))))
   nil directory))

(cl-defmethod code-review-forge-fetch-discussions ((_provider (eql gitlab)) mr-id callback &optional directory)
  "Asynchronously fetch and normalize all discussions for GitLab MR-ID."
  (code-review-forge-gitlab--api-async
   (format "projects/:fullpath/merge_requests/%s/discussions?per_page=100" mr-id)
   (lambda (data err)
     (if err
         (funcall callback nil err)
       (funcall callback
                (code-review-forge-gitlab-parse-discussions data)
                nil)))
   t directory))

;;; JSON Write Payloads

(defun code-review-forge-gitlab--endpoint (mr-id &rest parts)
  "Return a `glab' project endpoint under merge request MR-ID.
PARTS are path segments appended after the merge request id."
  (apply #'concat
         (format "projects/:fullpath/merge_requests/%s" mr-id)
         (mapcar (lambda (part)
                   (concat "/" (url-hexify-string (format "%s" part))))
                 parts)))

(defun code-review-forge-gitlab--body-payload (body)
  "Return a JSON request body whose `body' field is BODY."
  (json-serialize `((body . ,body))))

(defun code-review-forge-gitlab--resolved-payload (resolved-p)
  "Return a JSON request body setting `resolved' from RESOLVED-P."
  (json-serialize `((resolved . ,(if resolved-p t :false)))))

(defun code-review-forge-gitlab--inline-payload (position body)
  "Return JSON for a new inline discussion BODY at POSITION.
POSITION is a plist: :base-sha, :start-sha, :head-sha, :old-path,
:new-path, and whichever of :old-line and :new-line apply.
A missing line number is omitted so added lines send only `new_line'
and deleted lines send only `old_line'."
  (let ((pos `((position_type . "text")
               (base_sha . ,(plist-get position :base-sha))
               (start_sha . ,(plist-get position :start-sha))
               (head_sha . ,(plist-get position :head-sha))
               (old_path . ,(plist-get position :old-path))
               (new_path . ,(plist-get position :new-path)))))
    (when (plist-get position :old-line)
      (setq pos (append pos `((old_line . ,(plist-get position :old-line))))))
    (when (plist-get position :new-line)
      (setq pos (append pos `((new_line . ,(plist-get position :new-line))))))
    (json-serialize `((body . ,body) (position . ,pos)))))

(defun code-review-forge-gitlab--write-args (method endpoint &optional send-input)
  "Build `glab api' args for METHOD and ENDPOINT.
When SEND-INPUT is non-nil, the request body is read from stdin."
  (append (list "api" "-X" method)
          (when send-input
            (list "-H" "Content-Type: application/json" "--input" "-"))
          (list endpoint)))

(defun code-review-forge-gitlab--api-write (method endpoint payload callback &optional directory)
  "Send PAYLOAD to ENDPOINT with HTTP METHOD and call (CALLBACK DATA ERR).
PAYLOAD is a JSON string, or nil when the request has no body."
  (code-review-forge-run-async
   code-review-glab-executable
   (code-review-forge-gitlab--write-args method endpoint payload)
   (lambda (stdout err)
     (if err
         (funcall callback nil err)
       (condition-case parse-err
           (funcall callback
                    (and stdout
                         (not (string-empty-p (string-trim stdout)))
                         (code-review-forge-parse-json-pages stdout))
                    nil)
         (error
          (funcall callback nil
                   (format "Failed to parse glab JSON: %s"
                           (error-message-string parse-err)))))))
   directory
   payload))

(cl-defmethod code-review-forge-post-reply
    ((_provider (eql gitlab)) mr-id discussion-id body callback &optional directory)
  "Post BODY as a reply on a GitLab discussion."
  (code-review-forge-gitlab--api-write
   "POST"
   (code-review-forge-gitlab--endpoint mr-id "discussions" discussion-id "notes")
   (code-review-forge-gitlab--body-payload body)
   callback directory))

(cl-defmethod code-review-forge-post-inline-comment
    ((_provider (eql gitlab)) mr-id position body callback &optional directory)
  "Post BODY as a new GitLab inline diff discussion at POSITION."
  (code-review-forge-gitlab--api-write
   "POST"
   (code-review-forge-gitlab--endpoint mr-id "discussions")
   (code-review-forge-gitlab--inline-payload position body)
   callback directory))

(cl-defmethod code-review-forge-post-general-note
    ((_provider (eql gitlab)) mr-id body callback &optional directory)
  "Post BODY as a general GitLab merge request note."
  (code-review-forge-gitlab--api-write
   "POST"
   (code-review-forge-gitlab--endpoint mr-id "notes")
   (code-review-forge-gitlab--body-payload body)
   callback directory))

(cl-defmethod code-review-forge-set-resolved
    ((_provider (eql gitlab)) mr-id discussion-id resolved-p callback &optional directory)
  "Resolve or unresolve a GitLab discussion."
  (code-review-forge-gitlab--api-write
   "PUT"
   (code-review-forge-gitlab--endpoint mr-id "discussions" discussion-id)
   (code-review-forge-gitlab--resolved-payload resolved-p)
   callback directory))

(cl-defmethod code-review-forge-edit-note
    ((_provider (eql gitlab)) mr-id discussion-id note-id body callback &optional directory)
  "Replace a GitLab discussion note."
  (code-review-forge-gitlab--api-write
   "PUT"
   (code-review-forge-gitlab--endpoint
    mr-id "discussions" discussion-id "notes" note-id)
   (code-review-forge-gitlab--body-payload body)
   callback directory))

(cl-defmethod code-review-forge-delete-note
    ((_provider (eql gitlab)) mr-id discussion-id note-id callback &optional directory)
  "Delete a GitLab discussion note."
  (code-review-forge-gitlab--api-write
   "DELETE"
   (code-review-forge-gitlab--endpoint
    mr-id "discussions" discussion-id "notes" note-id)
   nil callback directory))

(provide 'code-review-forge-gitlab)
;;; code-review-forge-gitlab.el ends here
