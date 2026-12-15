;;; code-review-diff.el --- Diff parsing, reordering, and line numbers -*- lexical-binding: t; -*-

;;; Commentary:

;; Diff utilities for `code-review-mode':
;; - Source file line-number overlays computed from Magit hunk ranges
;; - Raw git diff fetching, splitting into file/hunk blocks, reordering,
;;   and pinned-only filtering before Magit washing

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'seq)
(require 'subr-x)
(require 'magit-diff)
(require 'magit-git)
(require 'magit-section)

;;; Faces

(defface code-review-line-number
  '((t :inherit line-number))
  "Face used for old/new source line numbers in diff hunks."
  :group 'code-review)

;;; Data Structures for Raw Diff Blocks

(cl-defstruct (code-review-diff-file-block
               (:constructor code-review-diff-file-block--create))
  "Parsed raw diff block for a single file."
  path
  header
  hunks) ; list of (hunk-key . raw-hunk-text)

(cl-defstruct (code-review-diff-parsed
               (:constructor code-review-diff-parsed--create))
  "Parsed raw git diff output split into preamble and file blocks."
  preamble
  files) ; list of `code-review-diff-file-block'

;;; Raw Git Diff Fetching

(defun code-review-diff-fetch-raw (kind target args files)
  "Fetch raw git diff output for KIND (`commit' or `range') and TARGET.
ARGS are diff arguments and FILES is an optional list of file paths."
  (let* ((base-args (if (member "--stat" args)
                        (cons "--numstat" args)
                      args))
         (base-args (magit-diff--maybe-add-stat-arguments base-args))
         (magit-git-global-arguments
          (remove "--literal-pathspecs" magit-git-global-arguments))
         (cmd-args
          (pcase kind
            ('commit
             (flatten-tree
              (list "show" "-p" "--format=" "--no-prefix"
                    base-args (magit--rev-dereference target)
                    "--" files)))
            (_
             (flatten-tree
              (list "diff" target "-p" "--no-prefix"
                    base-args "--" files))))))
    (with-temp-buffer
      (apply #'magit-git-insert cmd-args)
      (buffer-string))))

;;; Raw Diff Parsing & Reassembly

(defconst code-review-diff--file-start-re
  "^\\(?:diff --\\(?:git\\|cc\\|combined\\) \\|Submodule \\|\\* Unmerged path \\)"
  "Regexp matching the first line of a file diff block.")

(defconst code-review-diff--hunk-start-re
  "^\\(@\\{2,\\}\\) \\(.+?\\) @\\{2,\\}\\(?: \\(.*\\)\\)?$"
  "Regexp matching a unified or combined diff hunk header line.")

(defun code-review-diff--parse-range (str)
  "Parse a hunk range token STR like \"-10,3\" or \"+1\" into `(START COUNT)'."
  (let ((range (mapcar #'string-to-number
                       (split-string (substring str 1) ","))))
    (if (= (length range) 1)
        (list (car range) 1)
      range)))

(defun code-review-diff--parse-hunk-key (file-path hunk-header-line)
  "Build canonical hunk key for FILE-PATH from HUNK-HEADER-LINE."
  (when (string-match code-review-diff--hunk-start-re hunk-header-line)
    (let* ((ranges (mapcar #'code-review-diff--parse-range
                           (split-string (match-string 2 hunk-header-line))))
           (combined (= (length ranges) 3))
           (from-range (if combined (butlast ranges) (car ranges)))
           (to-range (car (last ranges))))
      (list 'hunk file-path from-range to-range))))

(defun code-review-diff--extract-file-path (header-text)
  "Extract the canonical decoded file path from diff file HEADER-TEXT.
Matches `magit-diff-wash-diff' path extraction."
  (let (orig file)
    (with-temp-buffer
      (insert header-text)
      (goto-char (point-min))
      (cond
       ((looking-at "^Submodule \\([^ ]+\\)")
        (setq file (match-string 1)))
       ((looking-at "^\\* Unmerged path \\(.*\\)")
        (setq file (magit-decode-git-path (match-string 1))))
       ((looking-at "^diff --\\(?:git \\(?:\\(.+?\\) \\1\\)?\\|\\(?:cc\\|combined\\) \\(.+\\)\\)")
        (setq file (or (match-string 1) (match-string 2)))
        (forward-line 1)
        (while (not (eobp))
          (cond
           ((looking-at "^rename from \\(.+\\)\nrename to \\(.+\\)$")
            (setq orig (match-string 1)
                  file (match-string 2))
            (forward-line 1))
           ((looking-at "^copy from \\(.+\\)\ncopy to \\(.+\\)$")
            (setq orig (match-string 1)
                  file (match-string 2))
            (forward-line 1))
           ((looking-at "^--- \\(.+?\\)\t?$")
            (unless (equal (match-string 1) "/dev/null")
              (setq orig (match-string 1))))
           ((looking-at "^\\+\\+\\+ \\(.+?\\)\t?$")
            (unless (equal (match-string 1) "/dev/null")
              (setq file (match-string 1)))))
          (forward-line 1))
        ;; For deleted files where +++ is /dev/null, fall back to orig.
        (when (and (not file) orig)
          (setq file orig))
        ;; Fallback for diff --git a b when paths differ without rename header.
        (when (not file)
          (goto-char (point-min))
          (when (looking-at "^diff --git \\([^ \n]+\\) \\([^ \n]+\\)$")
            (setq file (match-string 2))))
        (when file
          (setq file (magit-decode-git-path file))))))
    (or file "")))

(defun code-review-diff--split-file-block (block-text)
  "Split a single file BLOCK-TEXT into a `code-review-diff-file-block'."
  (let ((hunk-positions nil))
    (with-temp-buffer
      (insert block-text)
      (goto-char (point-min))
      (while (re-search-forward code-review-diff--hunk-start-re nil t)
        (push (match-beginning 0) hunk-positions))
      (setq hunk-positions (nreverse hunk-positions))
      (let* ((header-end (or (car hunk-positions) (point-max)))
             (header (buffer-substring-no-properties (point-min) header-end))
             (file-path (code-review-diff--extract-file-path header))
             (hunks nil))
        (cl-loop for pos-cons on hunk-positions do
                 (let* ((start (car pos-cons))
                        (end (or (cadr pos-cons) (point-max)))
                        (hunk-text (buffer-substring-no-properties start end))
                        (first-line (save-excursion
                                      (goto-char start)
                                      (buffer-substring-no-properties
                                       (pos-bol) (pos-eol))))
                        (key (code-review-diff--parse-hunk-key file-path first-line)))
                   (push (cons key hunk-text) hunks)))
        (code-review-diff-file-block--create
         :path file-path
         :header header
         :hunks (nreverse hunks))))))

(defun code-review-diff-parse-raw (raw-diff)
  "Parse RAW-DIFF string into a `code-review-diff-parsed' structure."
  (let ((file-starts nil))
    (with-temp-buffer
      (insert raw-diff)
      (goto-char (point-min))
      (while (re-search-forward code-review-diff--file-start-re nil t)
        (push (match-beginning 0) file-starts))
      (setq file-starts (nreverse file-starts))
      (let* ((preamble-end (or (car file-starts) (point-max)))
             (preamble (buffer-substring-no-properties (point-min) preamble-end))
             (files nil))
        (cl-loop for pos-cons on file-starts do
                 (let* ((start (car pos-cons))
                        (end (or (cadr pos-cons) (point-max)))
                        (block-text (buffer-substring-no-properties start end)))
                   (push (code-review-diff--split-file-block block-text) files)))
        (code-review-diff-parsed--create
         :preamble preamble
         :files (nreverse files))))))

(defun code-review-diff--index-of (item list)
  "Return 0-based index of ITEM in LIST using `equal', or nil."
  (cl-position item list :test #'equal))

(defun code-review-diff--normalize-pin-filter (filter)
  "Return `only' or nil for FILTER.
t is accepted as `only'."
  (and (memq filter '(t only)) 'only))

(defun code-review-diff--order-hunks (hunks pinned &optional filter)
  "Order HUNKS according to FILTER and PINNED.
FILTER nil puts pinned hunks first.  `only' keeps pinned hunks.
t is accepted as `only'."
  (let ((filter (code-review-diff--normalize-pin-filter filter))
        (pinned-hunks nil)
        (other-hunks nil))
    (dolist (entry hunks)
      (if (member (car entry) pinned)
          (push entry pinned-hunks)
        (push entry other-hunks)))
    (setq pinned-hunks
          (sort pinned-hunks
                (lambda (a b)
                  (< (code-review-diff--index-of (car a) pinned)
                     (code-review-diff--index-of (car b) pinned)))))
    (setq other-hunks (nreverse other-hunks))
    (if (eq filter 'only)
        pinned-hunks
      (append pinned-hunks other-hunks))))

(defun code-review-diff-order-blocks (parsed pinned file-order &optional pin-filter)
  "Return reordered raw diff string from PARSED according to PINNED and FILE-ORDER.
PIN-FILTER nil puts pinned files first (in PINNED order), then files
containing pinned hunks, then remaining files ordered by FILE-ORDER and
original git order.  Within a file, pinned hunks move to the top.
PIN-FILTER `only' (or t) includes only pinned files and pinned hunks."
  (let* ((filter (code-review-diff--normalize-pin-filter pin-filter))
         (blocks (code-review-diff-parsed-files parsed))
         (pinned-file-paths
          (delq nil (mapcar (lambda (k) (and (eq (car-safe k) 'file) (cdr k)))
                            pinned)))
         (hunk-pinned-files
          (let (paths)
            (dolist (k pinned)
              (when (eq (car-safe k) 'hunk)
                (let ((p (nth 1 k)))
                  (unless (or (member p pinned-file-paths)
                              (member p paths))
                    (push p paths)))))
            (nreverse paths)))
         (by-path (make-hash-table :test #'equal)))
    (dolist (blk blocks)
      (puthash (code-review-diff-file-block-path blk) blk by-path))
    (let ((ordered-paths nil)
          (seen-paths (make-hash-table :test #'equal)))
      ;; 1. Directly pinned files
      (dolist (p pinned-file-paths)
        (when (and (gethash p by-path) (not (gethash p seen-paths)))
          (puthash p t seen-paths)
          (push p ordered-paths)))
      ;; 2. Files containing pinned hunks
      (dolist (p hunk-pinned-files)
        (when (and (gethash p by-path) (not (gethash p seen-paths)))
          (puthash p t seen-paths)
          (push p ordered-paths)))
      ;; 3. Remaining files (unless showing pinned items only)
      (unless (eq filter 'only)
        (dolist (p file-order)
          (when (and (gethash p by-path) (not (gethash p seen-paths)))
            (puthash p t seen-paths)
            (push p ordered-paths)))
        (dolist (blk blocks)
          (let ((p (code-review-diff-file-block-path blk)))
            (unless (gethash p seen-paths)
              (puthash p t seen-paths)
              (push p ordered-paths)))))
      (setq ordered-paths (nreverse ordered-paths))
      (with-temp-buffer
        (unless (eq filter 'only)
          (insert (code-review-diff-parsed-preamble parsed)))
        (dolist (p ordered-paths)
          (let* ((blk (gethash p by-path))
                 (original (code-review-diff-file-block-hunks blk))
                 (file-directly-pinned (member p pinned-file-paths))
                 (hunk-filter (and (eq filter 'only)
                                   (not file-directly-pinned)
                                   'only))
                 (hunks (code-review-diff--order-hunks original pinned hunk-filter)))
            (when (or (not (eq hunk-filter 'only)) hunks)
              (insert (code-review-diff-file-block-header blk))
              (dolist (h hunks)
                (insert (cdr h))))))
        (buffer-string)))))

;;; Source Line-Number Overlays

(defun code-review-diff--collect-hunks (section)
  "Return a list of all non-combined `hunk' sections under SECTION."
  (let (hunks)
    (cl-labels ((walk (sec)
                  (when sec
                    (when (and (eq (oref sec type) 'hunk)
                               (not (oref sec combined)))
                      (push sec hunks))
                    (dolist (child (oref sec children))
                      (walk child)))))
      (walk section))
    (nreverse hunks)))

(defun code-review-diff--max-line-number (hunks)
  "Return the largest old or new line number across HUNKS."
  (let ((max-line 1))
    (dolist (hunk hunks)
      (let* ((from (oref hunk from-range))
             (to (oref hunk to-range))
             (from-end (+ (car from) (or (cadr from) 1)))
             (to-end (+ (car to) (or (cadr to) 1))))
        (setq max-line (max max-line from-end to-end))))
    max-line))

(defun code-review-diff-clear-line-numbers ()
  "Remove all source line-number overlays in the current buffer."
  (remove-overlays nil nil 'code-review-line-number t))

(defun code-review-diff-walk-hunk-lines (root-section fn)
  "Walk every diff line of every non-combined hunk under ROOT-SECTION.
Calls (FN FILE-PATH OLD-LINE NEW-LINE LINE-TYPE BOL EOL) where:
- FILE-PATH is the parent file section's path string
- OLD-LINE is the 1-based old line number (nil on add/no-newline)
- NEW-LINE is the 1-based new line number (nil on del/no-newline)
- LINE-TYPE is `add', `del', `context', or `no-newline'
- BOL and EOL are the line's start and end positions."
  (when root-section
    (let ((hunks (code-review-diff--collect-hunks root-section)))
      (save-excursion
        (dolist (hunk hunks)
          (let* ((parent (oref hunk parent))
                 (file-path (and parent (oref parent value)))
                 (content (oref hunk content))
                 (end (oref hunk end))
                 (old-line (car (oref hunk from-range)))
                 (new-line (car (oref hunk to-range))))
            (when (and content end (< content end))
              (goto-char content)
              (while (< (point) end)
                (if (get-text-property (point) 'code-review-comment-line)
                    (forward-line 1)
                  (let* ((bol (point))
                         (eol (pos-eol))
                         (ch (char-after bol)))
                    (pcase ch
                      (?+ (funcall fn file-path nil new-line 'add bol eol)
                          (setq new-line (1+ new-line)))
                      (?- (funcall fn file-path old-line nil 'del bol eol)
                          (setq old-line (1+ old-line)))
                      (?\s (funcall fn file-path old-line new-line 'context bol eol)
                           (setq old-line (1+ old-line)
                                 new-line (1+ new-line)))
                      (?\\ (funcall fn file-path nil nil 'no-newline bol eol))
                      (_ nil))
                    (forward-line 1)))))))))))

(defun code-review-diff-apply-line-numbers ()
  "Render old/new source line-number overlays on all diff hunks in buffer."
  (code-review-diff-clear-line-numbers)
  (when magit-root-section
    (let* ((hunks (code-review-diff--collect-hunks magit-root-section))
           (width (max 3 (length (number-to-string
                                  (code-review-diff--max-line-number hunks)))))
           (fmt-both (format "%%%dd %%%dd " width width))
           (fmt-old  (format "%%%dd %%%ds " width width))
           (fmt-new  (format "%%%ds %%%dd " width width))
           (blank    (format "%%%ds %%%ds " width width)))
      (code-review-diff-walk-hunk-lines
       magit-root-section
       (lambda (_file old-line new-line line-type bol _eol)
         (let ((label
                (pcase line-type
                  ('add (format fmt-new "" new-line))
                  ('del (format fmt-old old-line ""))
                  ('context (format fmt-both old-line new-line))
                  ('no-newline (format blank "" ""))
                  (_ nil))))
           (when label
             (let ((ov (make-overlay bol bol)))
               (overlay-put ov 'code-review-line-number t)
               (overlay-put ov 'before-string
                            (propertize label 'face 'code-review-line-number))))))))))

(provide 'code-review-diff)
;;; code-review-diff.el ends here
