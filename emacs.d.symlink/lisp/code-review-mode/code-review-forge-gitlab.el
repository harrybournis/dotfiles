;;; code-review-forge-gitlab.el --- GitLab (`glab') provider for code-review-mode -*- lexical-binding: t; -*-

;;; Commentary:

;; GitLab forge provider using the `glab api' CLI to fetch Merge Request
;; metadata and inline/general code review discussions.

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

(cl-defmethod code-review-forge-list-mrs ((_provider (eql gitlab)) callback &optional directory)
  "Asynchronously list open GitLab MRs."
  (code-review-forge-gitlab--api-async
   "projects/:fullpath/merge_requests?state=opened&per_page=50"
   (lambda (data err)
     (if err
         (funcall callback nil err)
       (funcall callback
                (mapcar #'code-review-forge-gitlab--parse-mr data)
                nil)))
   nil directory))

(cl-defmethod code-review-forge-list-mrs-sync ((_provider (eql gitlab)) &optional directory)
  "Synchronously list open GitLab MRs."
  (mapcar #'code-review-forge-gitlab--parse-mr
          (code-review-forge-gitlab--api-sync
           "projects/:fullpath/merge_requests?state=opened&per_page=50"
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

(provide 'code-review-forge-gitlab)
;;; code-review-forge-gitlab.el ends here
