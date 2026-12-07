;;; code-review-comments.el --- Inline & section comment rendering -*- lexical-binding: t; -*-

;;; Commentary:

;; Renders normalized forge discussion threads inside `code-review-mode':
;; - Inline diff comments as `after-string' overlays anchored to exact
;;   old/new hunk lines (preserving Magit hunk line offsets)
;; - General MR comments and outdated/unmatched diff threads as
;;   collapsible `magit-section's
;; - Comment navigation and visibility toggles

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'seq)
(require 'subr-x)
(require 'magit-section)
(require 'code-review-diff)
(require 'code-review-forge)

;;; Customization & Faces

(defcustom code-review-show-comments t
  "Whether to display inline review comment overlays by default."
  :type 'boolean
  :group 'code-review)

(defcustom code-review-show-resolved-comments 'collapsed
  "How resolved inline review threads are displayed.
- `collapsed': show a compact one-line summary.
- `expanded': show the full thread with a [resolved] badge.
- `hidden': hide resolved inline threads completely."
  :type '(choice (const :tag "Collapsed 1-line summary" collapsed)
                 (const :tag "Expanded full thread" expanded)
                 (const :tag "Hidden" hidden))
  :group 'code-review)

(defface code-review-comment-border
  '((t :inherit shadow))
  "Face for comment box borders."
  :group 'code-review)

(defface code-review-comment-author
  '((t :inherit (font-lock-keyword-face bold)))
  "Face for comment author names."
  :group 'code-review)

(defface code-review-comment-meta
  '((t :inherit shadow))
  "Face for comment timestamps and metadata."
  :group 'code-review)

(defface code-review-comment-body
  '((t :inherit default))
  "Face for comment body text."
  :group 'code-review)

(defface code-review-comment-resolved
  '((t :inherit (shadow italic)))
  "Face for resolved comment summaries and badges."
  :group 'code-review)

;;; Thread-to-Line Matching

(defun code-review-comments--thread-matches-line-p (thread file-path old-line new-line line-type)
  "Return non-nil if inline THREAD anchors to FILE-PATH at OLD-LINE/NEW-LINE."
  (and (eq (code-review-thread-kind thread) 'inline)
       (or (equal file-path (code-review-thread-new-path thread))
           (equal file-path (code-review-thread-old-path thread)))
       (let ((t-old (code-review-thread-old-line thread))
             (t-new (code-review-thread-new-line thread)))
         (pcase line-type
           ('add
            (and (null t-old) t-new (eql t-new new-line)))
           ('del
            (and (null t-new) t-old (eql t-old old-line)))
           ('context
            (cond
             ((and t-old t-new)
              (and (eql t-old old-line) (eql t-new new-line)))
             (t-new (eql t-new new-line))
             (t-old (eql t-old old-line))
             (t nil)))
           (_ nil)))))

(defun code-review-comments-partition-general (threads)
  "Return general (non-inline) threads from THREADS."
  (seq-filter (lambda (th) (eq (code-review-thread-kind th) 'general)) threads))

(defun code-review-comments-match-inline (root-section threads)
  "Match inline THREADS against diff hunks under ROOT-SECTION.
Returns a plist `(:matched ALIST :unmatched LIST)' where ALIST maps
line EOL positions to lists of matched `code-review-thread' structs."
  (let* ((inline-threads (seq-filter
                          (lambda (th) (eq (code-review-thread-kind th) 'inline))
                          threads))
         (matched-ids (make-hash-table :test #'equal))
         (by-eol (make-hash-table :test #'eql)))
    (when (and root-section inline-threads)
      (code-review-diff-walk-hunk-lines
       root-section
       (lambda (file-path old-line new-line line-type _bol eol)
         (dolist (th inline-threads)
           (let ((tid (code-review-thread-id th)))
             (when (and (not (gethash tid matched-ids))
                        (code-review-comments--thread-matches-line-p
                         th file-path old-line new-line line-type))
               (puthash tid t matched-ids)
               (puthash eol (append (gethash eol by-eol) (list th)) by-eol)))))))
    (let (matched-alist unmatched)
      (maphash (lambda (eol ths) (push (cons eol ths) matched-alist)) by-eol)
      (setq matched-alist (sort matched-alist (lambda (a b) (< (car a) (car b)))))
      (dolist (th inline-threads)
        (unless (gethash (code-review-thread-id th) matched-ids)
          (push th unmatched)))
      (list :matched matched-alist
            :unmatched (nreverse unmatched)))))

;;; Formatting Helpers

(defun code-review-comments--short-date (iso-str)
  "Return compact YYYY-MM-DD portion of ISO-STR, or empty string."
  (if (and (stringp iso-str) (>= (length iso-str) 10))
      (substring iso-str 0 10)
    ""))

(defun code-review-comments--first-line (text &optional max-len)
  "Return first non-empty line of TEXT truncated to MAX-LEN characters."
  (let* ((first (or (car (split-string (string-trim (or text "")) "\n")) ""))
         (limit (or max-len 72)))
    (if (> (length first) limit)
        (concat (substring first 0 (- limit 3)) "...")
      first)))

(defun code-review-comments--format-body-lines (body border)
  "Format multi-line BODY with propertized BORDER prefix on each line."
  (mapconcat
   (lambda (line)
     (concat border (propertize line 'face 'code-review-comment-body)))
   (split-string (string-trim-right (or body "")) "\n")
   "\n"))

(defun code-review-comments--format-thread-overlay (thread resolved-mode)
  "Format THREAD for inline overlay display under RESOLVED-MODE, or nil if hidden."
  (let* ((resolved (code-review-thread-resolved-p thread))
         (notes (code-review-thread-notes thread))
         (first-note (car notes)))
    (cond
     ((null notes) nil)
     ((and resolved (eq resolved-mode 'hidden)) nil)
     ((and resolved (eq resolved-mode 'collapsed))
      (let* ((replies (1- (length notes)))
             (reply-str (if (> replies 0)
                            (format " (+%d %s)" replies
                                    (if (= replies 1) "reply" "replies"))
                          "")))
        (concat
         "\n"
         (propertize "  │ " 'face 'code-review-comment-border)
         (propertize "[resolved] " 'face 'code-review-comment-resolved)
         (propertize (concat "@" (code-review-note-author first-note))
                     'face 'code-review-comment-resolved)
         (propertize (format ": %s%s"
                             (code-review-comments--first-line
                              (code-review-note-body first-note))
                             reply-str)
                     'face 'code-review-comment-resolved))))
     (t
      (let ((border (propertize "  │ " 'face 'code-review-comment-border))
            (parts nil)
            (idx 0))
        (dolist (note notes)
          (let* ((prefix (if (= idx 0) "  ┌─ " "  ├─ "))
                 (date (code-review-comments--short-date
                        (code-review-note-created-at note)))
                 (res-tag (if (and (= idx 0) resolved)
                              (propertize " [resolved]" 'face 'code-review-comment-resolved)
                            ""))
                 (header (concat
                          (propertize prefix 'face 'code-review-comment-border)
                          (propertize (concat "@" (code-review-note-author note))
                                      'face 'code-review-comment-author)
                          (if (string-empty-p date)
                              ""
                            (propertize (concat " " date) 'face 'code-review-comment-meta))
                          res-tag)))
            (push header parts)
            (push (code-review-comments--format-body-lines
                   (code-review-note-body note) border)
                  parts)
            (setq idx (1+ idx))))
        (push (propertize "  └─" 'face 'code-review-comment-border) parts)
        (concat "\n" (mapconcat #'identity (nreverse parts) "\n")))))))

;;; Inline Overlays

(defun code-review-comments-clear-overlays ()
  "Remove all inline review comment overlays in the current buffer."
  (remove-overlays nil nil 'code-review-comment t))

(defun code-review-comments-apply-overlays (matched-alist show-p resolved-mode)
  "Render inline comment overlays for MATCHED-ALIST when SHOW-P is non-nil."
  (code-review-comments-clear-overlays)
  (when show-p
    (dolist (entry matched-alist)
      (let* ((eol (car entry))
             (threads (cdr entry))
             (rendered
              (delq nil
                    (mapcar (lambda (th)
                              (code-review-comments--format-thread-overlay
                               th resolved-mode))
                            threads))))
        (when rendered
          (let ((ov (make-overlay eol eol)))
            (overlay-put ov 'code-review-comment t)
            (overlay-put ov 'code-review-threads threads)
            (overlay-put ov 'after-string (apply #'concat rendered))
            (overlay-put ov 'priority 40)))))))

;;; General & Outdated Comment Magit Sections

(defun code-review-comments--insert-thread-section (thread &optional show-location)
  "Insert a collapsible `comment-thread' `magit-section' for THREAD."
  (let* ((notes (code-review-thread-notes thread))
         (first-note (car notes))
         (resolved (code-review-thread-resolved-p thread))
         (loc (when show-location
                (let ((path (or (code-review-thread-new-path thread)
                                (code-review-thread-old-path thread)
                                ""))
                      (line (or (code-review-thread-new-line thread)
                                (code-review-thread-old-line thread))))
                  (if line (format "%s:%d " path line) (format "%s " path)))))
         (heading
          (concat
           (if loc (propertize loc 'face 'magit-filename) "")
           (propertize (concat "@" (code-review-note-author first-note))
                       'face 'code-review-comment-author)
           (if resolved
               (propertize " [resolved]" 'face 'code-review-comment-resolved)
             "")
           ": "
           (code-review-comments--first-line (code-review-note-body first-note) 64))))
    (magit-insert-section (comment-thread thread resolved)
      (magit-insert-heading heading)
      (dolist (note notes)
        (let ((date (code-review-comments--short-date
                     (code-review-note-created-at note))))
          (insert "  "
                  (propertize (concat "@" (code-review-note-author note))
                              'face 'code-review-comment-author)
                  (if (string-empty-p date)
                      ""
                    (propertize (concat " " date) 'face 'code-review-comment-meta))
                  "\n")
          (dolist (line (split-string (string-trim-right (code-review-note-body note)) "\n"))
            (insert "    " line "\n"))))
      (insert "\n"))))

(defun code-review-comments-insert-general-section (threads)
  "Insert collapsible `MR Discussion' section for general THREADS."
  (let ((general (code-review-comments-partition-general threads)))
    (when general
      (magit-insert-section (mr-comments nil)
        (magit-insert-heading
          (propertize (format "MR Discussion (%d)" (length general))
                      'font-lock-face 'magit-section-heading))
        (dolist (th general)
          (code-review-comments--insert-thread-section th nil))))))

(defun code-review-comments-insert-outdated-section (unmatched-threads)
  "Insert collapsed `Outdated / Other Diff Comments' section for UNMATCHED-THREADS."
  (when unmatched-threads
    (magit-insert-section (outdated-comments nil t)
      (magit-insert-heading
        (propertize (format "Outdated / Other Diff Comments (%d)"
                            (length unmatched-threads))
                    'font-lock-face 'magit-section-heading))
      (dolist (th unmatched-threads)
        (code-review-comments--insert-thread-section th t)))))

;;; Comment Navigation

(defun code-review-comments--anchor-positions ()
  "Return sorted list of buffer positions with visible review comments."
  (let (positions)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (and (overlay-get ov 'code-review-comment)
                 (not (invisible-p (overlay-start ov))))
        (save-excursion
          (goto-char (overlay-start ov))
          (push (pos-bol) positions))))
    (when magit-root-section
      (cl-labels ((walk (sec)
                    (when sec
                      (when (and (eq (oref sec type) 'comment-thread)
                                 (not (invisible-p (oref sec start))))
                        (push (oref sec start) positions))
                      (dolist (c (oref sec children))
                        (walk c)))))
        (walk magit-root-section)))
    (seq-uniq (sort positions #'<))))

(defun code-review-next-comment ()
  "Jump to the next review comment in the current buffer."
  (interactive)
  (let* ((here (pos-bol))
         (next (seq-find (lambda (pos) (> pos here))
                         (code-review-comments--anchor-positions))))
    (if next
        (goto-char next)
      (message "No next review comment"))))

(defun code-review-previous-comment ()
  "Jump to the previous review comment in the current buffer."
  (interactive)
  (let* ((here (pos-bol))
         (prev (car (last (seq-filter (lambda (pos) (< pos here))
                                      (code-review-comments--anchor-positions))))))
    (if prev
        (goto-char prev)
      (message "No previous review comment"))))

(provide 'code-review-comments)
;;; code-review-comments.el ends here
