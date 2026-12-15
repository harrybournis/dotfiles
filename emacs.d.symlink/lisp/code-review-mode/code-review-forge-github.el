;;; code-review-forge-github.el --- GitHub (`gh') provider for code-review-mode -*- lexical-binding: t; -*-

;;; Commentary:

;; GitHub forge provider using the `gh' CLI.  Pull request metadata and
;; issue comments use the REST API.  Inline review threads, replies, and
;; resolve/unresolve use GraphQL, because that is where GitHub exposes
;; `isResolved', `isOutdated', and the thread id.  Comment bodies are sent
;; as a JSON request body on stdin.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'code-review-forge)

;;; Queries

(defconst code-review-forge-github--threads-query
  "query($owner: String!, $repo: String!, $number: Int!, $cursor: String) {
     repository(owner: $owner, name: $repo) {
       pullRequest(number: $number) {
         reviewThreads(first: 100, after: $cursor) {
           pageInfo { hasNextPage endCursor }
           nodes {
             id
             isResolved
             isOutdated
             path
             line
             originalLine
             diffSide
             comments(first: 100) {
               nodes {
                 id
                 databaseId
                 author { login }
                 body
                 createdAt
                 updatedAt
               }
             }
           }
         }
       }
     }
   }"
  "GraphQL query for one page of pull request review threads.")

(defconst code-review-forge-github--reply-query
  "mutation($threadId: ID!, $body: String!) {
     addPullRequestReviewThreadReply(input: {
       pullRequestReviewThreadId: $threadId
       body: $body
     }) { comment { databaseId } }
   }"
  "GraphQL mutation that replies to a review thread.")

(defconst code-review-forge-github--resolve-query
  "mutation($threadId: ID!) {
     resolveReviewThread(input: {threadId: $threadId}) {
       thread { isResolved }
     }
   }"
  "GraphQL mutation that resolves a review thread.")

(defconst code-review-forge-github--unresolve-query
  "mutation($threadId: ID!) {
     unresolveReviewThread(input: {threadId: $threadId}) {
       thread { isResolved }
     }
   }"
  "GraphQL mutation that unresolves a review thread.")

;;; Repository

(defun code-review-forge-github-parse-remote (url)
  "Return (OWNER . REPO) for a GitHub remote URL, or nil."
  (when (and (stringp url) (string-match-p "github\\.com" url))
    (let* ((trimmed (string-remove-suffix
                     "/" (string-remove-suffix ".git" (string-trim url))))
           (path (and (string-match "github\\.com[:/]\\(.+\\)\\'" trimmed)
                      (match-string 1 trimmed)))
           (parts (and path (split-string path "/" t))))
      (when (and parts (>= (length parts) 2))
        (cons (car parts) (cadr parts))))))

(defun code-review-forge-github--repo (&optional directory)
  "Return (OWNER . REPO) for DIRECTORY's GitHub remote, or nil."
  (code-review-forge-github-parse-remote
   (code-review-forge-remote-url directory)))

(defun code-review-forge-github--require-repo (directory)
  "Return (OWNER . REPO) for DIRECTORY, or signal a `user-error'."
  (or (code-review-forge-github--repo directory)
      (user-error "Cannot determine GitHub owner/repo from the git remote")))

(defun code-review-forge-github--json-array-p (value)
  "Return non-nil if VALUE is a JSON array (including an empty one).
A JSON object is a list whose first cell is a key/value pair.  An
array of objects is a list whose first cell is itself an object."
  (or (null value)
      (and (consp value)
           (consp (car value))
           (consp (caar value)))))

;;; `gh api' Wrappers

(defun code-review-forge-github--endpoint (owner repo &rest parts)
  "Return a `gh api' path under REPO of OWNER, appending PARTS."
  (apply #'concat
         (format "repos/%s/%s"
                 (url-hexify-string owner)
                 (url-hexify-string repo))
         (mapcar (lambda (part)
                   (concat "/" (url-hexify-string (format "%s" part))))
                 parts)))

(defun code-review-forge-github--api-args (endpoint &optional paginate)
  "Build `gh api' arguments for ENDPOINT, optionally with `--paginate'."
  (if paginate
      (list "api" "--paginate" endpoint)
    (list "api" endpoint)))

(defun code-review-forge-github--api-async (endpoint callback &optional paginate directory)
  "Call `gh api' on ENDPOINT and pass parsed JSON to CALLBACK."
  (code-review-forge-run-async
   code-review-gh-executable
   (code-review-forge-github--api-args endpoint paginate)
   (lambda (stdout err)
     (if err
         (funcall callback nil err)
       (condition-case parse-err
           (funcall callback (code-review-forge-parse-json-pages stdout) nil)
         (error
          (funcall callback nil
                   (format "Failed to parse gh JSON: %s"
                           (error-message-string parse-err)))))))
   directory))

(defun code-review-forge-github--api-sync (endpoint &optional paginate directory)
  "Call `gh api' on ENDPOINT synchronously and return parsed JSON."
  (code-review-forge-parse-json-pages
   (code-review-forge-run-sync
    code-review-gh-executable
    (code-review-forge-github--api-args endpoint paginate)
    directory)))

(defun code-review-forge-github--graphql-payload (query variables)
  "Return a JSON body for GraphQL QUERY and VARIABLES alist."
  (json-serialize `((query . ,query) (variables . ,variables))))

(defun code-review-forge-github--graphql-async (query variables callback &optional directory)
  "Run a GitHub GraphQL QUERY with VARIABLES and call (CALLBACK DATA ERR).
DATA is the `data' object.  A GraphQL `errors' entry is passed as ERR."
  (code-review-forge-run-async
   code-review-gh-executable
   '("api" "graphql" "--input" "-")
   (lambda (stdout err)
     (if err
         (funcall callback nil err)
       (condition-case parse-err
           (let* ((parsed (code-review-forge-parse-json-pages stdout))
                  (errors (alist-get 'errors parsed)))
             (if errors
                 (funcall callback nil
                          (or (alist-get 'message (car errors))
                              "GitHub GraphQL error"))
               (funcall callback (alist-get 'data parsed) nil)))
         (error
          (funcall callback nil
                   (format "Failed to parse gh JSON: %s"
                           (error-message-string parse-err)))))))
   directory
   (code-review-forge-github--graphql-payload query variables)))

(defun code-review-forge-github--write-args (method endpoint &optional send-input)
  "Build `gh api' args for METHOD and ENDPOINT.
When SEND-INPUT is non-nil, the request body is read from stdin."
  (append (list "api" "-X" method)
          (when send-input
            (list "-H" "Content-Type: application/json" "--input" "-"))
          (list endpoint)))

(defun code-review-forge-github--api-write (method endpoint payload callback &optional directory)
  "Send PAYLOAD to ENDPOINT with HTTP METHOD and call (CALLBACK DATA ERR)."
  (code-review-forge-run-async
   code-review-gh-executable
   (code-review-forge-github--write-args method endpoint payload)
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
                   (format "Failed to parse gh JSON: %s"
                           (error-message-string parse-err)))))))
   directory
   payload))

;;; JSON Normalizers

(defun code-review-forge-github-parse-pr (alist &optional merge-base)
  "Normalize a GitHub pull ALIST into a `code-review-mr'.
MERGE-BASE is the merge-base SHA used as the diff's start.  When it
is nil, the base branch tip is used instead."
  (when (and alist (alist-get 'number alist))
    (let* ((head (alist-get 'head alist))
           (base (alist-get 'base alist))
           (user (alist-get 'user alist))
           (base-sha (alist-get 'sha base))
           (merged (and (alist-get 'merged alist) t)))
      (code-review-mr--create
       :id (alist-get 'number alist)
       :title (alist-get 'title alist)
       :author (or (alist-get 'login user) "unknown")
       :state (if merged "merged" (alist-get 'state alist))
       :source-branch (alist-get 'ref head)
       :target-branch (alist-get 'ref base)
       :base-sha (or merge-base base-sha)
       :start-sha base-sha
       :head-sha (alist-get 'sha head)
       :web-url (alist-get 'html_url alist)
       :provider 'github))))

(defun code-review-forge-github--parse-comment (node)
  "Normalize a GraphQL review comment NODE into a `code-review-note'."
  (when node
    (let ((author (alist-get 'author node))
          (id (or (alist-get 'databaseId node) (alist-get 'id node))))
      (when id
        (code-review-note--create
         :id id
         :author (or (alist-get 'login author) "unknown")
         :body (or (alist-get 'body node) "")
         :created-at (alist-get 'createdAt node)
         :updated-at (alist-get 'updatedAt node)
         :system-p nil)))))

(defun code-review-forge-github--parse-thread (node)
  "Normalize a GraphQL review thread NODE into a `code-review-thread'."
  (when node
    (let* ((notes (delq nil
                        (mapcar #'code-review-forge-github--parse-comment
                                (alist-get 'nodes (alist-get 'comments node)))))
           (side (alist-get 'diffSide node))
           (line (or (alist-get 'line node) (alist-get 'originalLine node)))
           (path (alist-get 'path node))
           (left (equal side "LEFT")))
      (when (and notes path)
        (code-review-thread--create
         :id (alist-get 'id node)
         :kind 'inline
         :old-path path
         :new-path path
         :old-line (and left line)
         :new-line (and (not left) line)
         :outdated-p (and (or (alist-get 'isOutdated node) (null line)) t)
         :resolvable-p t
         :resolved-p (and (alist-get 'isResolved node) t)
         :notes notes
         :position node)))))

(defun code-review-forge-github--review-connection (data)
  "Return the `reviewThreads' connection alist from GraphQL DATA."
  (alist-get 'reviewThreads
             (alist-get 'pullRequest
                        (alist-get 'repository data))))

(defun code-review-forge-github-parse-review-threads (data)
  "Normalize GraphQL DATA into a list of inline `code-review-thread's."
  (delq nil (mapcar #'code-review-forge-github--parse-thread
                    (alist-get 'nodes
                               (code-review-forge-github--review-connection data)))))

(defun code-review-forge-github--parse-issue-comment (alist)
  "Normalize one GitHub issue comment ALIST into a general thread."
  (when (and (listp alist) (alist-get 'id alist))
    (let ((user (alist-get 'user alist))
          (id (alist-get 'id alist)))
      (code-review-thread--create
       :id (format "issue-comment:%s" id)
       :kind 'general
       :resolvable-p nil
       :resolved-p nil
       :notes (list (code-review-note--create
                     :id id
                     :author (or (alist-get 'login user) "unknown")
                     :body (or (alist-get 'body alist) "")
                     :created-at (alist-get 'created_at alist)
                     :updated-at (alist-get 'updated_at alist)
                     :system-p nil))))))

(defun code-review-forge-github-parse-issue-comments (raw)
  "Normalize a JSON array of issue comments RAW into general threads."
  (when (code-review-forge-github--json-array-p raw)
    (delq nil (mapcar #'code-review-forge-github--parse-issue-comment raw))))

;;; Read Methods

(defun code-review-forge-github--pulls-endpoint (owner repo &optional query)
  "Return the pulls collection path for OWNER/REPO and optional QUERY."
  (concat (code-review-forge-github--endpoint owner repo "pulls")
          (or query "")))

(defun code-review-forge-github--open-prs-query (&optional limit)
  "Return the open pull-request list query string.
When LIMIT is a positive integer, request that many (at most 100),
most recently updated first."
  (if (and (integerp limit) (> limit 0))
      (format "?state=open&sort=updated&direction=desc&per_page=%d"
              (min limit 100))
    "?state=open&per_page=50"))

(defun code-review-forge-github--merge-base-async (owner repo pull callback directory)
  "Resolve PULL's merge base, then call (CALLBACK MR ERR)."
  (let* ((base (alist-get 'sha (alist-get 'base pull)))
         (head (alist-get 'sha (alist-get 'head pull))))
    (if (not (and base head))
        (funcall callback (code-review-forge-github-parse-pr pull) nil)
      (code-review-forge-github--api-async
       (format "repos/%s/%s/compare/%s...%s"
               (url-hexify-string owner) (url-hexify-string repo) base head)
       (lambda (cmp err)
         (funcall callback
                  (code-review-forge-github-parse-pr
                   pull
                   (and (not err)
                        (alist-get 'sha (alist-get 'merge_base_commit cmp))))
                  nil))
       nil directory))))

(defun code-review-forge-github--parse-pr-list (data)
  "Normalize a pulls JSON array DATA."
  (when (code-review-forge-github--json-array-p data)
    (delq nil (mapcar #'code-review-forge-github-parse-pr data))))

(cl-defmethod code-review-forge-list-mrs ((_provider (eql github)) callback &optional directory limit)
  "Asynchronously list open GitHub pull requests."
  (pcase-let ((`(,owner . ,repo) (code-review-forge-github--require-repo directory)))
    (code-review-forge-github--api-async
     (code-review-forge-github--pulls-endpoint
      owner repo (code-review-forge-github--open-prs-query limit))
     (lambda (data err)
       (if err
           (funcall callback nil err)
         (funcall callback (code-review-forge-github--parse-pr-list data) nil)))
     nil directory)))

(cl-defmethod code-review-forge-list-mrs-sync ((_provider (eql github)) &optional directory limit)
  "Synchronously list open GitHub pull requests."
  (pcase-let ((`(,owner . ,repo) (code-review-forge-github--require-repo directory)))
    (code-review-forge-github--parse-pr-list
     (code-review-forge-github--api-sync
      (code-review-forge-github--pulls-endpoint
       owner repo (code-review-forge-github--open-prs-query limit))
      nil directory))))

(cl-defmethod code-review-forge-get-mr ((_provider (eql github)) id callback &optional directory)
  "Asynchronously fetch GitHub pull request ID, including its merge base."
  (pcase-let ((`(,owner . ,repo) (code-review-forge-github--require-repo directory)))
    (code-review-forge-github--api-async
     (code-review-forge-github--endpoint owner repo "pulls" id)
     (lambda (pull err)
       (if err
           (funcall callback nil err)
         (code-review-forge-github--merge-base-async owner repo pull callback directory)))
     nil directory)))

(cl-defmethod code-review-forge-get-mr-sync ((_provider (eql github)) id &optional directory)
  "Synchronously fetch GitHub pull request ID, including its merge base."
  (pcase-let* ((`(,owner . ,repo) (code-review-forge-github--require-repo directory))
               (pull (code-review-forge-github--api-sync
                      (code-review-forge-github--endpoint owner repo "pulls" id)
                      nil directory))
               (base (alist-get 'sha (alist-get 'base pull)))
               (head (alist-get 'sha (alist-get 'head pull)))
               (cmp (and base head
                         (ignore-errors
                           (code-review-forge-github--api-sync
                            (format "repos/%s/%s/compare/%s...%s"
                                    (url-hexify-string owner)
                                    (url-hexify-string repo)
                                    base head)
                            nil directory)))))
    (code-review-forge-github-parse-pr
     pull
     (and cmp (alist-get 'sha (alist-get 'merge_base_commit cmp))))))

(cl-defmethod code-review-forge-find-mr-for-branch
    ((_provider (eql github)) branch callback &optional directory)
  "Asynchronously find an open GitHub pull request for source BRANCH."
  (pcase-let ((`(,owner . ,repo) (code-review-forge-github--require-repo directory)))
    (code-review-forge-github--api-async
     (code-review-forge-github--pulls-endpoint
      owner repo
      (format "?state=open&head=%s:%s"
              (url-hexify-string owner)
              (url-hexify-string branch)))
     (lambda (data err)
       (if err
           (funcall callback nil err)
         (funcall callback
                  (and (code-review-forge-github--json-array-p data)
                       (car data)
                       (code-review-forge-github-parse-pr (car data)))
                  nil)))
     nil directory)))

(cl-defmethod code-review-forge-find-mr-for-commit
    ((_provider (eql github)) sha callback &optional directory)
  "Asynchronously find a GitHub pull request that contains commit SHA."
  (pcase-let ((`(,owner . ,repo) (code-review-forge-github--require-repo directory)))
    (code-review-forge-github--api-async
     (format "%s/pulls" (code-review-forge-github--endpoint owner repo "commits" sha))
     (lambda (data err)
       (if err
           (funcall callback nil err)
         (let* ((pulls (and (code-review-forge-github--json-array-p data) data))
                (opened (seq-find (lambda (pr)
                                    (equal (alist-get 'state pr) "open"))
                                  pulls))
                (pr (or opened (car pulls))))
           (funcall callback
                    (and pr (code-review-forge-github-parse-pr pr))
                    nil))))
     nil directory)))

(defun code-review-forge-github--fetch-threads (owner repo number callback directory)
  "Fetch every review thread page for pull NUMBER, then call CALLBACK."
  (let (collected)
    (cl-labels
        ((page (cursor)
           (code-review-forge-github--graphql-async
            code-review-forge-github--threads-query
            `((owner . ,owner)
              (repo . ,repo)
              (number . ,(string-to-number (format "%s" number)))
              (cursor . ,(or cursor :null)))
            (lambda (data err)
              (if err
                  (funcall callback nil err)
                (let ((conn (code-review-forge-github--review-connection data)))
                  (setq collected
                        (append collected
                                (delq nil
                                      (mapcar #'code-review-forge-github--parse-thread
                                              (alist-get 'nodes conn)))))
                  (let ((next (alist-get 'endCursor (alist-get 'pageInfo conn))))
                    (if (and (alist-get 'hasNextPage (alist-get 'pageInfo conn))
                             (stringp next))
                        (page next)
                      (funcall callback collected nil))))))
            directory)))
      (page nil))))

(cl-defmethod code-review-forge-fetch-discussions
    ((_provider (eql github)) mr-id callback &optional directory)
  "Fetch inline review threads and general issue comments for pull MR-ID."
  (pcase-let ((`(,owner . ,repo) (code-review-forge-github--require-repo directory)))
    (code-review-forge-github--fetch-threads
     owner repo mr-id
     (lambda (threads err)
       (if err
           (funcall callback nil err)
         (code-review-forge-github--api-async
          (concat (code-review-forge-github--endpoint owner repo "issues" mr-id "comments")
                  "?per_page=100")
          (lambda (comments cerr)
            (if cerr
                (funcall callback nil cerr)
              (funcall callback
                       (append threads
                               (code-review-forge-github-parse-issue-comments comments))
                       nil)))
          t directory)))
     directory)))

;;; Write Payloads

(defun code-review-forge-github--body-payload (body)
  "Return a JSON request body whose `body' field is BODY."
  (json-serialize `((body . ,body))))

(defun code-review-forge-github--inline-payload (position body)
  "Return JSON for a new inline review comment BODY at POSITION.
A line that exists only on the old side is sent as `LEFT'.  An added
or context line is sent as `RIGHT' on the new line.  `commit_id' is
the pull request head SHA.

Do not send `subject_type'.  GitHub's create-comment body is a oneOf:
`line' with `side' is one alternative, and `subject_type' (used for
file-level comments) is another.  Supplying both is rejected with
HTTP 422."
  (let* ((old-line (plist-get position :old-line))
         (new-line (plist-get position :new-line))
         (left (and old-line (null new-line)))
         (line (if left old-line new-line))
         (path (if left
                   (or (plist-get position :old-path)
                       (plist-get position :new-path))
                 (or (plist-get position :new-path)
                     (plist-get position :old-path)))))
    (unless (and line path (plist-get position :head-sha))
      (user-error "This diff line has no GitHub review position"))
    (json-serialize `((body . ,body)
                      (commit_id . ,(plist-get position :head-sha))
                      (path . ,path)
                      (line . ,line)
                      (side . ,(if left "LEFT" "RIGHT"))))))

(defun code-review-forge-github--issue-thread-p (discussion-id)
  "Return non-nil if DISCUSSION-ID names a general issue comment."
  (string-prefix-p "issue-comment:" (format "%s" discussion-id)))

(defun code-review-forge-github--comment-endpoint (owner repo discussion-id note-id)
  "Return the REST path for NOTE-ID in DISCUSSION-ID."
  (code-review-forge-github--endpoint
   owner repo
   (if (code-review-forge-github--issue-thread-p discussion-id)
       "issues"
     "pulls")
   "comments" note-id))

(cl-defmethod code-review-forge-post-reply
    ((_provider (eql github)) _mr-id discussion-id body callback &optional directory)
  "Reply to a GitHub review thread DISCUSSION-ID."
  (code-review-forge-github--graphql-async
   code-review-forge-github--reply-query
   `((threadId . ,discussion-id) (body . ,body))
   callback directory))

(cl-defmethod code-review-forge-post-inline-comment
    ((_provider (eql github)) mr-id position body callback &optional directory)
  "Post BODY as a new inline comment on GitHub pull MR-ID."
  (pcase-let ((`(,owner . ,repo) (code-review-forge-github--require-repo directory)))
    (code-review-forge-github--api-write
     "POST"
     (code-review-forge-github--endpoint owner repo "pulls" mr-id "comments")
     (code-review-forge-github--inline-payload position body)
     callback directory)))

(cl-defmethod code-review-forge-post-general-note
    ((_provider (eql github)) mr-id body callback &optional directory)
  "Post BODY as a general comment on GitHub pull MR-ID."
  (pcase-let ((`(,owner . ,repo) (code-review-forge-github--require-repo directory)))
    (code-review-forge-github--api-write
     "POST"
     (code-review-forge-github--endpoint owner repo "issues" mr-id "comments")
     (code-review-forge-github--body-payload body)
     callback directory)))

(cl-defmethod code-review-forge-set-resolved
    ((_provider (eql github)) _mr-id discussion-id resolved-p callback &optional directory)
  "Resolve or unresolve GitHub review thread DISCUSSION-ID."
  (code-review-forge-github--graphql-async
   (if resolved-p
       code-review-forge-github--resolve-query
     code-review-forge-github--unresolve-query)
   `((threadId . ,discussion-id))
   callback directory))

(cl-defmethod code-review-forge-edit-note
    ((_provider (eql github)) _mr-id discussion-id note-id body callback &optional directory)
  "Replace GitHub note NOTE-ID."
  (pcase-let ((`(,owner . ,repo) (code-review-forge-github--require-repo directory)))
    (code-review-forge-github--api-write
     "PATCH"
     (code-review-forge-github--comment-endpoint owner repo discussion-id note-id)
     (code-review-forge-github--body-payload body)
     callback directory)))

(cl-defmethod code-review-forge-delete-note
    ((_provider (eql github)) _mr-id discussion-id note-id callback &optional directory)
  "Delete GitHub note NOTE-ID."
  (pcase-let ((`(,owner . ,repo) (code-review-forge-github--require-repo directory)))
    (code-review-forge-github--api-write
     "DELETE"
     (code-review-forge-github--comment-endpoint owner repo discussion-id note-id)
     nil callback directory)))

(provide 'code-review-forge-github)
;;; code-review-forge-github.el ends here
