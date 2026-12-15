;;; code-review-comments.el --- Inline & section comment rendering -*- lexical-binding: t; -*-

;;; Commentary:

;; Renders normalized forge discussion threads inside `code-review-mode':
;; - Inline diff comments as real buffer lines under the anchored hunk
;;   line, so point can move through them.  Magit hunk line offsets skip
;;   those lines.
;; - General MR comments and outdated/unmatched diff threads as
;;   collapsible `magit-section's
;; - Comment navigation and visibility toggles
;; - A compose buffer for new comments and replies, plus commands to
;;   resolve a thread and open it read-only.  The review-buffer
;;   commands are not bound; invoke them with `M-x'.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'seq)
(require 'subr-x)
(require 'magit-section)
(require 'code-review-diff)
(require 'code-review-forge)

(defvar code-review--mr)
(defvar code-review--threads)
(defvar code-review--pinned-buffer-p)
(defvar code-review--source-buffer)
(declare-function code-review-fetch-comments "code-review-mode" ())
(declare-function markdown-mode "markdown-mode" ())

;;; Customization & Faces

(defcustom code-review-show-comments t
  "Whether to display inline review comment overlays by default."
  :type 'boolean
  :group 'code-review)

(defcustom code-review-show-resolved-comments 'collapsed
  "How resolved inline review threads are displayed.
- `collapsed': show a compact one-line summary.
- `expanded': show the full thread with a [resolved] badge.
- `hidden': hide the thread body.
In every mode, a code line with a resolved thread keeps an end-of-line mark."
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
      (let ((parts nil)
            (idx 0))
        (dolist (note notes)
          (let* ((reply-p (> idx 0))
                 (prefix (if reply-p "  │   ├─ " "  ┌─ "))
                 (border (propertize (if reply-p "  │   │ " "  │ ")
                                     'face 'code-review-comment-border))
                 (date (code-review-comments--short-date
                        (code-review-note-created-at note)))
                 (res-tag (if (and (not reply-p) resolved)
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

(defun code-review-comments--clear-resolved-marks ()
  "Remove end-of-line marks for resolved review threads."
  (remove-overlays nil nil 'code-review-resolved-mark t))

(defun code-review-comments--resolved-mark (threads)
  "Return an end-of-line mark when THREADS include a resolved thread.
The mark is an overlay after-string, so it does not change hunk lines."
  (let ((resolved (seq-filter #'code-review-thread-resolved-p threads)))
    (when resolved
      (propertize
       (if (= (length resolved) 1)
           " ✓"
         (format " ✓%d" (length resolved)))
       'face 'code-review-comment-resolved
       'help-echo
       (mapconcat
        (lambda (thread)
          (let ((note (car (code-review-thread-notes thread))))
            (format "@%s: %s"
                    (if note (code-review-note-author note) "?")
                    (code-review-comments--first-line
                     (if note (code-review-note-body note) "")
                     80))))
        resolved
        "\n")))))

(defun code-review-comments--apply-resolved-mark (eol threads)
  "Mark the diff line ending at EOL when THREADS include a resolved thread."
  (when-let* ((label (and (integerp eol)
                          (<= eol (point-max))
                          (code-review-comments--resolved-mark threads))))
    (let ((ov (make-overlay eol eol)))
      (overlay-put ov 'code-review-resolved-mark t)
      (overlay-put ov 'after-string label))))

(defun code-review-comments-clear-overlays ()
  "Remove inline review comments from the current buffer."
  (code-review-comments--delete-lines)
  (code-review-comments--clear-resolved-marks))

(defun code-review-comments-apply-overlays (matched-alist show-p resolved-mode)
  "Insert inline comment lines for MATCHED-ALIST when SHOW-P is non-nil.
Comments are buffer text, not overlay after-strings, so line motion can
enter and leave them.  MATCHED-ALIST positions must refer to the buffer
with no comment lines inserted; existing comment lines are removed first.
Inserted text keeps the anchored hunk's `magit-section' property, so
point on a comment is still inside that hunk.  A line with a resolved
thread also gets an end-of-line mark, including when that thread's body
is hidden."
  (save-excursion
    (code-review-comments--delete-lines)
    (code-review-comments--clear-resolved-marks)
    (when show-p
      (dolist (entry (sort (copy-sequence matched-alist)
                           (lambda (a b) (> (car a) (car b)))))
        (let* ((eol (car entry))
               (threads (cdr entry))
               (rendered
                (delq nil
                      (mapcar (lambda (th)
                                (let ((text (code-review-comments--format-thread-overlay
                                             th resolved-mode)))
                                  (and text
                                       (propertize text 'code-review-thread th))))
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
                                         code-review-thread
                                         keymap)))))
          (code-review-comments--apply-resolved-mark eol threads))))))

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
      (let ((idx 0))
        (dolist (note notes)
          (let* ((reply-p (> idx 0))
                 (head-pad (if reply-p "    " "  "))
                 (body-pad (if reply-p "      " "    "))
                 (date (code-review-comments--short-date
                        (code-review-note-created-at note))))
            (insert head-pad
                    (propertize (concat "@" (code-review-note-author note))
                                'face 'code-review-comment-author)
                    (if (string-empty-p date)
                        ""
                      (propertize (concat " " date) 'face 'code-review-comment-meta))
                    "\n")
            (dolist (line (split-string (string-trim-right (code-review-note-body note)) "\n"))
              (dolist (piece (code-review-comments--break-line
                              line
                              (max 8 (- (code-review-comments--wrap-columns)
                                        (string-width body-pad)
                                        1))))
                (insert body-pad piece "\n"))))
          (setq idx (1+ idx))))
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

(defun code-review-comments--thread-body-pos (pos)
  "Return the first line of the inline thread whose text starts at POS.
A formatted inline thread begins with a newline, so POS is the end of
the anchored diff line or of the previous thread."
  (save-excursion
    (goto-char pos)
    (when (eq (char-after) ?\n)
      (forward-line 1))
    (point)))

(defun code-review-comments--thread-positions ()
  "Return ordered positions of comment threads in the current buffer.
Each position is the first line of a thread.  Inline threads carry the
`code-review-thread' text property; general and outdated threads are
`comment-thread' sections.  Hidden threads are included."
  (let ((positions nil)
        (pos (point-min)))
    (while (setq pos (text-property-not-all
                      pos (point-max) 'code-review-thread nil))
      (push (code-review-comments--thread-body-pos pos) positions)
      (setq pos (or (next-single-property-change pos 'code-review-thread)
                    (point-max))))
    (when magit-root-section
      (cl-labels ((walk (sec)
                    (when sec
                      (when (and (eq (oref sec type) 'comment-thread)
                                 (not (get-text-property (oref sec start)
                                                         'code-review-thread)))
                        (push (oref sec start) positions))
                      (dolist (c (oref sec children))
                        (walk c)))))
        (walk magit-root-section)))
    (seq-uniq (sort positions #'<))))

(defun code-review-comments--reveal-pos (pos)
  "Show any section body that hides POS."
  (let ((sec (get-text-property pos 'magit-section)))
    (when (eieio-object-p sec)
      (let (parents)
        (let ((parent (oref sec parent)))
          (while parent
            (push parent parents)
            (setq parent (oref parent parent))))
        (dolist (parent parents)
          (when (oref parent hidden)
            (magit-section-show parent)))
        (when (and (oref sec hidden)
                   (slot-boundp sec 'content)
                   (oref sec content)
                   (>= pos (oref sec content))
                   (< pos (or (oref sec end) (point-max))))
          (magit-section-show sec))))))

(defun code-review-comments--goto-thread (pos)
  "Move point to the comment thread at POS, revealing it if folded."
  (code-review-comments--reveal-pos pos)
  (goto-char pos))

(defun code-review-next-comment-thread ()
  "Jump to the next comment thread in the current buffer.
Point lands on the first line of that thread.  A folded hunk, file,
or outdated section that contains the thread is expanded."
  (interactive)
  (let ((next (seq-find (lambda (pos) (> pos (point)))
                        (code-review-comments--thread-positions))))
    (if next
        (code-review-comments--goto-thread next)
      (message "No next comment thread"))))

(defun code-review-previous-comment-thread ()
  "Jump to the previous comment thread in the current buffer.
Point lands on the first line of that thread.  From inside a thread,
this returns to that thread's first line.  A folded section that
contains the thread is expanded."
  (interactive)
  (let ((prev (car (last (seq-filter (lambda (pos) (< pos (point)))
                                     (code-review-comments--thread-positions))))))
    (if prev
        (code-review-comments--goto-thread prev)
      (message "No previous comment thread"))))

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

;;; Comment Targets

(defun code-review-comments--require-review ()
  "Signal a `user-error' unless the current buffer is reviewing an MR.
Return the buffer's `code-review-mr'."
  (unless (derived-mode-p 'code-review-mode)
    (user-error "Not in a `code-review-mode' buffer"))
  (unless code-review--mr
    (user-error "No merge request in this buffer; run `code-review-fetch-comments' first"))
  code-review--mr)

(defun code-review-comments--primary-buffer ()
  "Return the review buffer that should be refreshed after a write.
The pinned companion refreshes its source buffer, which then updates
the companion."
  (if (and (bound-and-true-p code-review--pinned-buffer-p)
           (buffer-live-p code-review--source-buffer))
      code-review--source-buffer
    (current-buffer)))

(defun code-review-comments--file-section (file-path)
  "Return the diff file section for FILE-PATH, ignoring diffstat entries."
  (let (found)
    (cl-labels ((walk (sec)
                  (when (and sec (not found))
                    (when (and (eq (oref sec type) 'file)
                               (equal (oref sec value) file-path)
                               (let ((parent (oref sec parent)))
                                 (not (and parent
                                           (eq (oref parent type) 'diffstat)))))
                      (setq found sec))
                    (dolist (child (oref sec children))
                      (walk child)))))
      (when magit-root-section
        (walk magit-root-section)))
    found))

(defun code-review-comments--line-info (pos)
  "Return a plist describing the diff line at POS, or nil.
Keys are :file, :old-line, :new-line, and :line-type."
  (let (found)
    (when magit-root-section
      (code-review-diff-walk-hunk-lines
       magit-root-section
       (lambda (file-path old-line new-line line-type bol eol)
         (when (and (<= bol pos) (<= pos eol))
           (setq found (list :file file-path
                             :old-line old-line
                             :new-line new-line
                             :line-type line-type))))))
    found))

(defun code-review-comments--diff-line-at-point ()
  "Return diff-line info for point, including a comment under that line.
Only `add', `del', and `context' lines are commentable."
  (save-excursion
    (when (get-text-property (point) 'code-review-comment-line)
      (while (and (> (point) (point-min))
                  (get-text-property (point) 'code-review-comment-line))
        (forward-line -1)))
    (let ((info (code-review-comments--line-info (point))))
      (and info
           (memq (plist-get info :line-type) '(add del context))
           info))))

(defun code-review-comments--position-for-line (mr info)
  "Build an inline comment position plist for MR and diff-line INFO."
  (let ((base (code-review-mr-base-sha mr))
        (start (code-review-mr-start-sha mr))
        (head (code-review-mr-head-sha mr)))
    (unless (and (stringp base) (not (string-empty-p base))
                 (stringp start) (not (string-empty-p start))
                 (stringp head) (not (string-empty-p head)))
      (user-error "%s has no diff SHAs; open it with `code-review-open-mr'"
                  (code-review-mr-label mr)))
    (let* ((file (plist-get info :file))
           (sec (code-review-comments--file-section file))
           (source (and sec (cl-typep sec 'magit-file-section) (oref sec source))))
      (list :old-path (or source file)
            :new-path file
            :old-line (plist-get info :old-line)
            :new-line (plist-get info :new-line)
            :base-sha base
            :start-sha start
            :head-sha head))))

(defun code-review-comments--threads-at (pos)
  "Return review threads anchored at POS, or nil.
Looks at an inline comment line, a comment section, or the comment
block on the line after a diff line."
  (or (get-text-property pos 'code-review-threads)
      (save-excursion
        (goto-char pos)
        (let ((sec (magit-current-section)))
          (when (and (eieio-object-p sec)
                     (eq (oref sec type) 'comment-thread)
                     (code-review-thread-p (oref sec value)))
            (list (oref sec value)))))
      (save-excursion
        (goto-char pos)
        (forward-line 1)
        (and (< (point) (point-max))
             (get-text-property (point) 'code-review-threads)))))

(defun code-review-comments--thread-label (thread)
  "Return a one-line label for THREAD."
  (let ((note (car (code-review-thread-notes thread))))
    (format "@%s %s: %s"
            (if note (code-review-note-author note) "?")
            (code-review-thread-id thread)
            (code-review-comments--first-line
             (if note (code-review-note-body note) "")
             60))))

(defun code-review-comments--select-thread (prompt)
  "Return the review thread at point, prompting with PROMPT if several."
  (let ((threads (code-review-comments--threads-at (point))))
    (unless threads
      (user-error "No review thread at point"))
    (if (= (length threads) 1)
        (car threads)
      (let* ((choices (mapcar (lambda (th)
                                (cons (code-review-comments--thread-label th) th))
                              threads))
             (pick (completing-read prompt (mapcar #'car choices) nil t)))
        (cdr (assoc pick choices))))))

(defun code-review-comments--thread-location (thread)
  "Return a short location string for THREAD."
  (if (eq (code-review-thread-kind thread) 'general)
      "this MR"
    (format "%s:%s"
            (or (code-review-thread-new-path thread)
                (code-review-thread-old-path thread)
                "?")
            (or (code-review-thread-new-line thread)
                (code-review-thread-old-line thread)
                "?"))))

(defun code-review-comments--format-thread-plain (thread)
  "Return the full text of THREAD for a read-only view."
  (concat
   (format "Thread %s\n" (code-review-thread-id thread))
   (format "Location: %s\n" (code-review-comments--thread-location thread))
   (if (code-review-thread-resolved-p thread) "Status: resolved\n" "")
   "\n"
   (mapconcat
    (lambda (note)
      (format "@%s %s\n%s\n"
              (code-review-note-author note)
              (or (code-review-note-created-at note) "")
              (string-trim-right (or (code-review-note-body note) ""))))
    (code-review-thread-notes thread)
    "\n")))

;;; Comment Composer

(defvar-local code-review-comment--spec nil
  "Plist describing the comment this composer will submit.
Keys: :action (`inline', `reply', or `general'), :mr, :thread,
:position, :source, :directory, :header.")

(defvar-local code-review-comment--submitting nil
  "Non-nil while this composer is waiting for the forge write to finish.")

(defvar-keymap code-review-comment-mode-map
  :doc "Keymap for `code-review-comment-mode'."
  :parent text-mode-map
  "C-c C-c" #'code-review-comment-submit
  "C-c C-k" #'code-review-comment-cancel)

(defun code-review-comment--maybe-markdown ()
  "Fontify this composer as Markdown when `markdown-mode' is available.
`C-c C-c' stays bound to `code-review-comment-submit'."
  (when (require 'markdown-mode nil t)
    (condition-case nil
        (progn
          (let ((defaults
                 (with-current-buffer (get-buffer-create " *code-review-markdown*")
                   (unless (eq major-mode 'markdown-mode)
                     (delay-mode-hooks (markdown-mode)))
                   font-lock-defaults)))
            (when defaults
              (setq-local font-lock-defaults defaults)
              (font-lock-mode 1)))
          (when (and (boundp 'markdown-mode-map) (keymapp markdown-mode-map))
            (set-keymap-parent code-review-comment-mode-map markdown-mode-map)))
      (error nil))))

(define-derived-mode code-review-comment-mode text-mode "Review-Comment"
  "Major mode for composing a code review comment.
Submit with `code-review-comment-submit' and cancel with
`code-review-comment-cancel'.  When `markdown-mode' can be loaded,
the buffer uses its fontification.

\\{code-review-comment-mode-map}"
  (code-review-comment--maybe-markdown))

(define-derived-mode code-review-comment-view-mode special-mode "Review-Thread"
  "Read-only view of one code review thread."
  :interactive nil)

(defun code-review-comment--create-buffer (spec)
  "Return a composer buffer for SPEC without displaying it."
  (let ((buf (generate-new-buffer "*code-review-comment*")))
    (with-current-buffer buf
      (code-review-comment-mode)
      (setq code-review-comment--spec spec)
      (setq header-line-format
            (list (or (plist-get spec :header) "Review comment"))))
    buf))

(defun code-review-comment--display (buf)
  "Show composer BUF at the bottom of the frame and select it."
  (let ((win (display-buffer
              buf
              '((display-buffer-at-bottom)
                (window-height . 10)
                (inhibit-same-window . t)))))
    (when (window-live-p win)
      (select-window win))
    buf))

(defun code-review-comment-compose (spec)
  "Open a composer buffer for SPEC and return it.
SPEC is the plist stored in `code-review-comment--spec'."
  (code-review-comment--display (code-review-comment--create-buffer spec)))

(defun code-review-comment--close (buf)
  "Kill composer BUF and delete the window that was showing it.
`kill-buffer' alone leaves the split created by `display-buffer'."
  (when (buffer-live-p buf)
    (let ((win (get-buffer-window buf t)))
      (if (window-live-p win)
          (quit-window t win)
        (kill-buffer buf)))))

(defun code-review-comment--compose-spec (action &rest extra)
  "Return a composer plist for ACTION in the current review buffer.
EXTRA is appended and may override :header, :thread, and :position."
  (let* ((mr (code-review-comments--require-review))
         (source (code-review-comments--primary-buffer)))
    (append (list :action action
                  :mr mr
                  :source source
                  :directory (buffer-local-value 'default-directory source))
            extra)))

(defun code-review-comment-submit ()
  "Submit the comment in the current composer buffer."
  (interactive)
  (unless (derived-mode-p 'code-review-comment-mode)
    (user-error "Not in a review comment buffer"))
  (let* ((spec code-review-comment--spec)
         (body (string-trim
                (buffer-substring-no-properties (point-min) (point-max))))
         (mr (plist-get spec :mr))
         (source (plist-get spec :source))
         (buf (current-buffer)))
    (when (string-empty-p body)
      (user-error "Comment body is empty"))
    (when code-review-comment--submitting
      (user-error "Comment is already being sent"))
    (setq code-review-comment--submitting t)
    (let ((callback
           (lambda (_result err)
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (setq code-review-comment--submitting nil)))
             (if err
                 (message "Comment failed: %s" err)
               (code-review-comment--close buf)
               (when (buffer-live-p source)
                 (with-current-buffer source
                   (code-review-fetch-comments)))
               (message "Comment posted")))))
      (condition-case err
          (pcase (plist-get spec :action)
            ('reply
             (code-review-forge-post-reply
              (code-review-mr-provider mr)
              (code-review-mr-id mr)
              (code-review-thread-id (plist-get spec :thread))
              body callback (plist-get spec :directory)))
            ('inline
             (code-review-forge-post-inline-comment
              (code-review-mr-provider mr)
              (code-review-mr-id mr)
              (plist-get spec :position)
              body callback (plist-get spec :directory)))
            ('general
             (code-review-forge-post-general-note
              (code-review-mr-provider mr)
              (code-review-mr-id mr)
              body callback (plist-get spec :directory)))
            (_ (user-error "Unknown comment action")))
        (error
         (setq code-review-comment--submitting nil)
         (signal (car err) (cdr err)))))))

(defun code-review-comment-cancel ()
  "Abandon the comment in the current composer buffer."
  (interactive)
  (unless (derived-mode-p 'code-review-comment-mode)
    (user-error "Not in a review comment buffer"))
  (code-review-comment--close (current-buffer))
  (message "Comment canceled"))

;;; Interactive Commands
;;
;; These are intentionally not bound in `code-review-mode-map'.
;; Invoke them with `M-x'.

(defun code-review-comment-new ()
  "Compose a new comment on the diff line at point.
Outside a diff hunk, compose a general comment on the merge request.
Invoke with `M-x'."
  (interactive)
  (let ((mr (code-review-comments--require-review))
        (info (code-review-comments--diff-line-at-point)))
    (if info
        (let ((position (code-review-comments--position-for-line mr info)))
          (code-review-comment-compose
           (code-review-comment--compose-spec
            'inline
            :position position
            :header (format "New comment on %s:%s"
                            (plist-get position :new-path)
                            (or (plist-get position :new-line)
                                (plist-get position :old-line))))))
      (code-review-comment-compose
       (code-review-comment--compose-spec
        'general
        :header (format "New comment on %s" (code-review-mr-label mr)))))))

(defun code-review-comment-reply ()
  "Compose a reply to the review thread at point.
When the line has several threads, prompt for one.  Invoke with `M-x'."
  (interactive)
  (code-review-comments--require-review)
  (let* ((thread (code-review-comments--select-thread "Reply to thread: "))
         (note (car (code-review-thread-notes thread))))
    (code-review-comment-compose
     (code-review-comment--compose-spec
      'reply
      :thread thread
      :header (format "Reply to @%s on %s"
                      (if note (code-review-note-author note) "?")
                      (code-review-comments--thread-location thread))))))

(defun code-review-comment-toggle-resolve ()
  "Resolve or unresolve the review thread at point.
When the line has several threads, prompt for one.  Invoke with `M-x'."
  (interactive)
  (let* ((mr (code-review-comments--require-review))
         (thread (code-review-comments--select-thread "Resolve thread: "))
         (source (code-review-comments--primary-buffer))
         (resolved (not (code-review-thread-resolved-p thread))))
    (unless (code-review-thread-resolvable-p thread)
      (user-error "This thread cannot be resolved"))
    (code-review-forge-set-resolved
     (code-review-mr-provider mr)
     (code-review-mr-id mr)
     (code-review-thread-id thread)
     resolved
     (lambda (_result err)
       (if err
           (message "Could not %s thread: %s"
                    (if resolved "resolve" "unresolve") err)
         (when (buffer-live-p source)
           (with-current-buffer source
             (code-review-fetch-comments)))
         (message "Thread %s" (if resolved "resolved" "unresolved"))))
     (buffer-local-value 'default-directory source))))

(defun code-review-comment-inspect ()
  "Open the review thread at point in a read-only buffer.
When the line has several threads, prompt for one.  Invoke with `M-x'."
  (interactive)
  (let* ((thread (code-review-comments--select-thread "Inspect thread: "))
         (buf (get-buffer-create
               (format "*code-review-thread:%s*" (code-review-thread-id thread)))))
    (with-current-buffer buf
      (unless (eq major-mode 'code-review-comment-view-mode)
        (code-review-comment-view-mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (code-review-comments--format-thread-plain thread))
        (goto-char (point-min))))
    (pop-to-buffer buf)
    buf))

(provide 'code-review-comments)
;;; code-review-comments.el ends here
