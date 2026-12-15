;;; code-review-comments.el --- Inline & section comment rendering -*- lexical-binding: t; -*-

;;; Commentary:

;; Renders normalized forge discussion threads inside `code-review-mode':
;; - Inline diff comments as real buffer lines under the anchored hunk
;;   line, so point can move through them.  Magit hunk line offsets skip
;;   those lines.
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
  "Return first non-empty line of TEXT truncated to MAX-LEN columns."
  (let* ((first (or (car (split-string (string-trim (or text "")) "\n")) ""))
         (limit (or max-len 72)))
    (if (> (string-width first) limit)
        (concat (truncate-string-to-width first (max 1 (- limit 3))) "...")
      first)))

(defun code-review-comments--wrap-columns ()
  "Return the column width comments should fit, for the selected window."
  (max 40
       (if-let* ((win (get-buffer-window nil t)))
           (window-body-width win)
         80)))

(defun code-review-comments--hard-break (text width)
  "Split TEXT into pieces no wider than WIDTH columns."
  (let ((width (max 1 width)))
    (if (<= (string-width text) width)
        (list text)
      (let ((chunks nil)
            (start 0)
            (len (length text)))
        (while (< start len)
          (let ((end start)
                (cols 0))
            (while (and (< end len)
                        (<= (+ cols (char-width (aref text end))) width))
              (setq cols (+ cols (char-width (aref text end)))
                    end (1+ end)))
            (when (= end start)
              (setq end (1+ end)))
            (push (substring text start end) chunks)
            (setq start end)))
        (nreverse chunks)))))

(defun code-review-comments--break-line (line width)
  "Wrap one LINE to WIDTH columns, breaking long words if needed."
  (let ((width (max 1 width)))
    (if (<= (string-width line) width)
        (list line)
      (with-temp-buffer
        (insert line)
        (let ((fill-column width))
          (fill-region (point-min) (point-max)))
        (let (chunks)
          (goto-char (point-min))
          (while (not (eobp))
            (setq chunks
                  (nconc chunks
                         (code-review-comments--hard-break
                          (buffer-substring-no-properties (pos-bol) (pos-eol))
                          width)))
            (forward-line 1))
          chunks)))))

(defun code-review-comments--format-body-lines (body border)
  "Format multi-line BODY with propertized BORDER prefix on each line.
Lines are wrapped so the comment fits in the window."
  (let ((width (max 8
                    (- (code-review-comments--wrap-columns)
                       (string-width (substring-no-properties border))
                       1))))
    (mapconcat
     (lambda (piece)
       (concat border (propertize piece 'face 'code-review-comment-body)))
     (mapcan (lambda (line)
               (code-review-comments--break-line line width))
             (split-string (string-trim-right (or body "")) "\n"))
     "\n")))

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
                          ""))
             (author (concat "@" (code-review-note-author first-note)))
             (fixed (format "  │ [resolved] %s: %s" author reply-str))
             (limit (max 4 (- (code-review-comments--wrap-columns)
                              (string-width fixed)
                              1))))
        (concat
         "\n"
         (propertize "  │ " 'face 'code-review-comment-border)
         (propertize "[resolved] " 'face 'code-review-comment-resolved)
         (propertize author 'face 'code-review-comment-resolved)
         (propertize (format ": %s%s"
                             (code-review-comments--first-line
                              (code-review-note-body first-note)
                              limit)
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

;;; Inline Comment Lines

(defun code-review-comments--delete-lines ()
  "Delete inline review comment lines previously inserted in this buffer."
  (let ((inhibit-read-only t)
        (buffer-undo-list t)
        (pos (point-min))
        regions)
    (while (setq pos (text-property-not-all
                      pos (point-max) 'code-review-comment-line nil))
      (let ((end (or (text-property-not-all
                      pos (point-max) 'code-review-comment-line t)
                     (point-max))))
        (push (cons pos end) regions)
        (setq pos end)))
    (dolist (region regions)
      (delete-region (car region) (cdr region))))
  (remove-overlays nil nil 'code-review-comment t))

(defun code-review-comments-clear-overlays ()
  "Remove inline review comments from the current buffer."
  (code-review-comments--delete-lines))

(defun code-review-comments-apply-overlays (matched-alist show-p resolved-mode)
  "Insert inline comment lines for MATCHED-ALIST when SHOW-P is non-nil.
Comments are buffer text, not overlay after-strings, so line motion can
enter and leave them.  MATCHED-ALIST positions must refer to the buffer
with no comment lines inserted; existing comment lines are removed first.
Inserted text keeps the anchored hunk's `magit-section' property, so
point on a comment is still inside that hunk."
  (save-excursion
    (code-review-comments--delete-lines)
    (when show-p
      (dolist (entry (sort (copy-sequence matched-alist)
                           (lambda (a b) (> (car a) (car b)))))
        (let* ((eol (car entry))
               (threads (cdr entry))
               (rendered
                (delq nil
                      (mapcar (lambda (th)
                                (code-review-comments--format-thread-overlay
                                 th resolved-mode))
                              threads))))
          (when (and rendered (integerp eol) (<= eol (point-max)))
            (goto-char eol)
            (let* ((inhibit-read-only t)
                   (buffer-undo-list t)
                   (src (if (and (< eol (point-max))
                                 (get-text-property eol 'magit-section))
                            eol
                          (max (point-min) (1- eol)))))
              (insert (propertize
                       (apply #'concat rendered)
                       'code-review-comment-line t
                       'code-review-threads threads
                       'magit-section (get-text-property src 'magit-section)
                       'keymap (get-text-property src 'keymap)
                       'rear-nonsticky '(code-review-comment-line
                                         code-review-threads
                                         keymap))))))))))

(defun code-review--comment-lines-between (start end)
  "Count inserted review-comment lines in START..END."
  (let ((count 0))
    (save-excursion
      (goto-char start)
      (while (< (point) end)
        (when (get-text-property (point) 'code-review-comment-line)
          (setq count (1+ count)))
        (forward-line 1)))
    count))

(defun code-review--magit-diff-hunk-line (orig section goto-from)
  "Skip inserted review comments when ORIG computes a hunk line.
`magit-diff-hunk-line' counts every buffer line.  Comment lines are
not diff lines, so leave them out of the source line offset."
  (let ((line (funcall orig section goto-from)))
    (if (or (null line)
            (not (derived-mode-p 'code-review-mode))
            (not (eieio-object-p section))
            (not (slot-boundp section 'content))
            (not (oref section content)))
        line
      (let* ((content (oref section content))
             (bol (line-beginning-position))
             (extra (if (> bol content)
                        (code-review--comment-lines-between content bol)
                      0)))
        (- line extra)))))

(advice-add 'magit-diff-hunk-line :around #'code-review--magit-diff-hunk-line)

(defun code-review-comments--after-hunk-paint (section _highlight)
  "Drop diff faces `magit-section-paint' just applied to review comments.
Hunk painting sets `font-lock-face' on every line through SECTION's end.
Comment lines are not diff lines; that face replaces their comment faces
and fades them when the hunk is unfocused.  The newline that terminates
the anchored diff line is left alone, so that line's background still
extends to the window edge."
  (when (and (derived-mode-p 'code-review-mode)
             (eieio-object-p section)
             (eq (oref section type) 'hunk))
    (let ((content (and (slot-boundp section 'content) (oref section content)))
          (end (oref section end)))
      (when (and content end (< content end)
                 (text-property-not-all content end 'code-review-comment-line nil))
        (save-excursion
          (goto-char content)
          (while (< (point) end)
            (when (get-text-property (point) 'code-review-comment-line)
              (with-silent-modifications
                (remove-text-properties
                 (point)
                 (min end (1+ (line-end-position)))
                 '(font-lock-face nil))))
            (forward-line 1)))))))

(advice-add 'magit-section-paint :after #'code-review-comments--after-hunk-paint)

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
           (code-review-comments--first-line
            (code-review-note-body first-note)
            (max 8 (- (code-review-comments--wrap-columns)
                      (string-width (or loc ""))
                      (string-width (concat "@" (code-review-note-author first-note)))
                      (if resolved 12 0)
                      4))))))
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
            (dolist (piece (code-review-comments--break-line
                            line
                            (max 8 (- (code-review-comments--wrap-columns) 5))))
              (insert "    " piece "\n")))))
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
  (let ((positions nil)
        (pos (point-min)))
    (while (setq pos (text-property-not-all
                      pos (point-max) 'code-review-comment-line nil))
      (unless (invisible-p pos)
        (push (save-excursion (goto-char pos) (pos-bol)) positions))
      (setq pos (or (text-property-not-all
                     pos (point-max) 'code-review-comment-line t)
                    (point-max))))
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

(defvar-local code-review--comment-wrap-width nil
  "Column width the current buffer's comments were wrapped to.")

(defvar code-review-comments--reflow-timer nil
  "Timer that reflows review comments after the window width changes.")

(defun code-review-comments--schedule-reflow ()
  "Reflow review comments once the window resize settles."
  (unless (timerp code-review-comments--reflow-timer)
    (setq code-review-comments--reflow-timer
          (run-with-timer 0.2 nil #'code-review-comments--reflow-pending))))

(defun code-review-comments--reflow-pending ()
  "Rewrap comments in visible review buffers whose window width changed."
  (setq code-review-comments--reflow-timer nil)
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (and (derived-mode-p 'code-review-mode)
                   (get-buffer-window buf t)
                   code-review--threads
                   code-review--comment-wrap-width)
          (let ((width (code-review-comments--wrap-columns)))
            (when (> (abs (- width code-review--comment-wrap-width)) 1)
              (setq code-review--comment-wrap-width width)
              (when (fboundp 'code-review--rerender-from-cache)
                (code-review--rerender-from-cache)))))))))

(defun code-review-comments--on-window-size (frame)
  "Schedule a comment reflow when a review window on FRAME changes width."
  (dolist (win (window-list frame))
    (let ((buf (window-buffer win)))
      (when (buffer-live-p buf)
        (with-current-buffer buf
          (when (and (derived-mode-p 'code-review-mode)
                     code-review--threads
                     code-review--comment-wrap-width
                     (> (abs (- (window-body-width win)
                                code-review--comment-wrap-width))
                        1))
            (code-review-comments--schedule-reflow)))))))

(add-hook 'window-size-change-functions #'code-review-comments--on-window-size)

(provide 'code-review-comments)
;;; code-review-comments.el ends here
