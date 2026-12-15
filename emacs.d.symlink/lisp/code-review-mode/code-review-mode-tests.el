;;; code-review-mode-tests.el --- ERT tests for code-review-mode -*- lexical-binding: t; -*-

;;; Commentary:

;; Run via:
;;   emacs --batch -L /path/to/code-review-mode ... -l code-review-mode-tests.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'code-review-mode)
(require 'code-review-forge)
(require 'code-review-forge-gitlab)

(defconst code-review-test--sample-diff
  "diff --git alpha.txt alpha.txt
index 1111111..2222222 100644
--- alpha.txt
+++ alpha.txt
@@ -1,3 +1,4 @@
 line1
-line2
+line2-modified
+line2b
 line3
@@ -10,3 +11,3 @@
 ten
-eleven
+eleven-new
 twelve
diff --git beta.txt beta.txt
index 3333333..4444444 100644
--- beta.txt
+++ beta.txt
@@ -1,2 +1,3 @@
 foo
+bar
 baz
"
  "Sample unified diff (--no-prefix format, as produced by Magit).")

(defun code-review-test--with-washed-buffer (diff-text fn)
  "Create a `code-review-mode' buffer washed from DIFF-TEXT and call FN."
  (let ((code-review-state-file nil))
    (with-temp-buffer
      (code-review-mode)
      (setq code-review--kind 'range
            code-review--target "HEAD~1..HEAD"
            magit-buffer-diff-range nil
            magit-buffer-diff-args '("--no-ext-diff")
            code-review--raw-diff-cache (code-review-diff-parse-raw diff-text))
      (let ((code-review--reuse-cache t))
        (magit-refresh-buffer))
      (goto-char (point-min))
      (funcall fn))))

(defun code-review-test--find-file-sections ()
  "Return all diff file sections in current buffer."
  (let (res)
    (code-review--walk-sections
     magit-root-section
     (lambda (sec)
       (when (code-review--diff-file-section-p sec)
         (push sec res))))
    (nreverse res)))

(defun code-review-test--find-hunk-sections (&optional file-sec)
  "Return all hunk sections under FILE-SEC or root."
  (let (res)
    (code-review--walk-sections
     (or file-sec magit-root-section)
     (lambda (sec)
       (when (code-review--hunk-section-p sec)
         (push sec res))))
    (nreverse res)))

;;; Iteration 1 Tests: Section Keys, Seen Protection, Bulk Expand, Git Repo

(ert-deftest code-review-test-section-keys ()
  (code-review-test--with-washed-buffer
   code-review-test--sample-diff
   (lambda ()
     (let* ((files (code-review-test--find-file-sections))
            (alpha (nth 0 files))
            (beta (nth 1 files))
            (alpha-hunks (code-review-test--find-hunk-sections alpha)))
       (should (= (length files) 2))
       (should (equal (code-review-section-key alpha) '(file . "alpha.txt")))
       (should (equal (code-review-section-key beta) '(file . "beta.txt")))
       (should (= (length alpha-hunks) 2))
       (should (equal (code-review-section-key (nth 0 alpha-hunks))
                      '(hunk "alpha.txt" (1 3) (1 4))))
       (should (equal (code-review-section-key (nth 1 alpha-hunks))
                      '(hunk "alpha.txt" (10 3) (11 3))))))))

(ert-deftest code-review-test-toggle-seen-and-bulk-expand-file ()
  (code-review-test--with-washed-buffer
   code-review-test--sample-diff
   (lambda ()
     (let* ((files (code-review-test--find-file-sections))
            (alpha (nth 0 files))
            (beta (nth 1 files)))
       ;; Mark alpha as seen -> hides alpha
       (goto-char (oref alpha start))
       (code-review-toggle-seen)
       (should (code-review--section-seen-p alpha))
       (should (oref alpha hidden))
       (should-not (code-review--section-seen-p beta))

       ;; Collapse beta too, then run bulk expand commands
       (magit-section-hide beta)
       (should (oref beta hidden))

       ;; show-level-4-all (zr / M-4) must expand beta but leave alpha hidden
       (code-review-section-show-level-4-all)
       (should (oref alpha hidden))
       (should-not (oref beta hidden))

       ;; Hide beta and test cycle-global (<backtab>)
       (magit-section-hide beta)
       (code-review-section-cycle-global)
       (should (oref alpha hidden))
       (should-not (oref beta hidden))

       ;; Next cycle-global collapses beta since all unseen sections are open
       (code-review-section-cycle-global)
       (should (oref alpha hidden))
       (should (oref beta hidden))

       ;; Explicit single-section toggle still opens seen alpha
       (goto-char (oref alpha start))
       (magit-section-toggle alpha)
       (should-not (oref alpha hidden))
       (should (code-review--section-seen-p alpha))

       ;; Toggling seen off unmarks alpha
       (goto-char (oref alpha start))
       (code-review-toggle-seen)
       (should-not (code-review--section-seen-p alpha))))))

(ert-deftest code-review-test-toggle-seen-hunk-stays-collapsed ()
  (code-review-test--with-washed-buffer
   code-review-test--sample-diff
   (lambda ()
     (let* ((alpha (car (code-review-test--find-file-sections)))
            (hunks (code-review-test--find-hunk-sections alpha))
            (h1 (nth 0 hunks))
            (h2 (nth 1 hunks)))
       ;; Mark hunk 1 seen
       (goto-char (oref h1 start))
       (code-review-toggle-seen)
       (should (code-review--section-seen-p h1))
       (should (oref h1 hidden))
       (should-not (oref h2 hidden))

       ;; Hide hunk 2 and bulk-expand children of alpha
       (magit-section-hide h2)
       (code-review-section-show-children alpha)
       (should (oref h1 hidden))
       (should-not (oref h2 hidden))

       ;; Collapse whole file and bulk-expand all levels
       (magit-section-hide alpha)
       (code-review-section-show-level-4-all)
       (should-not (oref alpha hidden))
       (should (oref h1 hidden))
       (should-not (oref h2 hidden))

       ;; Explicit expand on h1 opens h1
       (magit-section-toggle h1)
       (should-not (oref h1 hidden))))))

(ert-deftest code-review-test-toggle-seen-moves-to-next-item ()
  (code-review-test--with-washed-buffer
   code-review-test--sample-diff
   (lambda ()
     (let* ((files (code-review-test--find-file-sections))
            (alpha (nth 0 files))
            (beta (nth 1 files))
            (hunks (code-review-test--find-hunk-sections alpha))
            (h1 (nth 0 hunks))
            (h2 (nth 1 hunks))
            (beta-hunk (car (code-review-test--find-hunk-sections beta))))
       ;; Next hunk in the same file
       (goto-char (oref h1 start))
       (code-review-toggle-seen)
       (should (= (point) (oref h2 start)))
       ;; Next hunk is in the following file
       (code-review-toggle-seen)
       (should (= (point) (oref beta-hunk start)))
       ;; Last hunk: stay on its heading
       (code-review-toggle-seen)
       (should (code-review--section-seen-p beta-hunk))
       (should (= (point) (oref beta-hunk start)))
       ;; Clearing seen does not move
       (code-review-toggle-seen)
       (should-not (code-review--section-seen-p beta-hunk))
       (should (= (point) (oref beta-hunk start)))
       ;; Marking a file moves to the next file
       (goto-char (oref alpha start))
       (code-review-toggle-seen)
       (should (= (point) (oref beta start)))
       ;; Last file: stay on it
       (code-review-toggle-seen)
       (should (code-review--section-seen-p beta))
       (should (= (point) (oref beta start)))))))

(ert-deftest code-review-test-remaps-present ()
  (code-review-test--with-washed-buffer
   code-review-test--sample-diff
   (lambda ()
     (should (eq (command-remapping 'magit-section-cycle-global)
                 'code-review-section-cycle-global))
     (should (eq (command-remapping 'magit-section-show-level-4-all)
                 'code-review-section-show-level-4-all))
     (should (eq (command-remapping 'magit-section-show-children)
                 'code-review-section-show-children)))))

(ert-deftest code-review-test-real-git-repo-commit-and-range ()
  (let ((dir (make-temp-file "code-review-repo-" t)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory dir)))
          (call-process "git" nil nil nil "init" "-b" "main")
          (call-process "git" nil nil nil "config" "user.name" "Test")
          (call-process "git" nil nil nil "config" "user.email" "test@example.com")
          (with-temp-file (expand-file-name "a.txt" dir)
            (insert "one\ntwo\nthree\n"))
          (call-process "git" nil nil nil "add" "a.txt")
          (call-process "git" nil nil nil "commit" "-m" "Initial commit")
          (with-temp-file (expand-file-name "a.txt" dir)
            (insert "one\ntwo-changed\nthree\n"))
          (with-temp-file (expand-file-name "b.txt" dir)
            (insert "hello\n"))
          (call-process "git" nil nil nil "add" "a.txt" "b.txt")
          (call-process "git" nil nil nil "commit" "-m" "Second commit")

          ;; Open single commit in code-review-mode
          (let ((code-review-state-file nil)
                (magit-display-buffer-function
                 #'magit-display-buffer-same-window-except-diff-v1))
            (let ((buf (code-review-show-commit "HEAD")))
              (unwind-protect
                  (with-current-buffer buf
                    (should (eq major-mode 'code-review-mode))
                    (should (eq code-review--kind 'commit))
                    (should (= (length (code-review-test--find-file-sections)) 2)))
                (when (buffer-live-p buf) (kill-buffer buf))))

            ;; Open range HEAD~1..HEAD in code-review-mode
            (with-temp-buffer
              (setq default-directory (file-name-as-directory dir))
              (let ((buf (code-review-diff-range "HEAD~1..HEAD")))
                (unwind-protect
                    (with-current-buffer buf
                      (should (eq major-mode 'code-review-mode))
                      (should (eq code-review--kind 'range))
                      (should (= (length (code-review-test--find-file-sections)) 2)))
                  (when (buffer-live-p buf) (kill-buffer buf)))))))
      (delete-directory dir t))))

;;; Iteration 2 Tests: Source File Line Numbers

(defun code-review-test--line-number-labels ()
  "Return ordered list of `before-string' labels for line-number overlays."
  (let* ((ovs (seq-filter (lambda (ov) (overlay-get ov 'code-review-line-number))
                          (overlays-in (point-min) (point-max))))
         (sorted (sort ovs (lambda (a b) (< (overlay-start a) (overlay-start b))))))
    (mapcar (lambda (ov) (substring-no-properties (overlay-get ov 'before-string)))
            sorted)))

(ert-deftest code-review-test-line-numbers-computation-and-toggle ()
  (let ((diff "diff --git num.txt num.txt
index 1111111..2222222 100644
--- num.txt
+++ num.txt
@@ -5,3 +5,4 @@
 ctx1
-old6
+new6
+new7
 ctx2
\\ No newline at end of file
"))
    (code-review-test--with-washed-buffer
     diff
     (lambda ()
       (code-review-diff-apply-line-numbers)
       (should (equal (code-review-test--line-number-labels)
                      '("  5   5 "
                        "  6     "
                        "      6 "
                        "      7 "
                        "  7   8 "
                        "        ")))
       ;; Toggling off clears all overlays
       (setq code-review--show-line-numbers t)
       (code-review-toggle-line-numbers)
       (should-not code-review--show-line-numbers)
       (should (null (code-review-test--line-number-labels)))
       ;; Toggling back on restores them
       (code-review-toggle-line-numbers)
       (should code-review--show-line-numbers)
       (should (= (length (code-review-test--line-number-labels)) 6))))))

(ert-deftest code-review-test-line-numbers-single-line-range ()
  (let ((diff "diff --git single.txt single.txt
new file mode 100644
--- /dev/null
+++ single.txt
@@ -0,0 +1 @@
+only line
"))
    (code-review-test--with-washed-buffer
     diff
     (lambda ()
       (code-review-diff-apply-line-numbers)
       (should (equal (code-review-test--line-number-labels)
                      '("      1 ")))))))

;;; Iteration 3 Tests: Raw Diff Splitting, Reordering, Pinning, Pinned Display

(defconst code-review-test--three-file-diff
  "diff --git alpha.txt alpha.txt
index 1111111..2222222 100644
--- alpha.txt
+++ alpha.txt
@@ -1,2 +1,3 @@
 a1
+a2
 a3
@@ -20,2 +21,3 @@
 a20
+a21
 a22
diff --git beta.txt beta.txt
index 3333333..4444444 100644
--- beta.txt
+++ beta.txt
@@ -1,2 +1,3 @@
 b1
+b2
 b3
diff --git gamma.txt gamma.txt
index 5555555..6666666 100644
--- gamma.txt
+++ gamma.txt
@@ -1,2 +1,3 @@
 g1
+g2
 g3
"
  "Three-file diff fixture for reordering and pinning tests.")

(defun code-review-test--file-names ()
  "Return ordered list of diff file paths currently rendered in buffer."
  (mapcar (lambda (s) (oref s value)) (code-review-test--find-file-sections)))

(ert-deftest code-review-test-parse-raw-special-files ()
  (let* ((raw "preamble stat line\n\
diff --git old name.txt new name.txt
similarity index 100%
rename from old name.txt
rename to new name.txt
diff --git gone.txt gone.txt
deleted file mode 100644
index 1111111..0000000
--- gone.txt
+++ /dev/null
@@ -1,1 +0,0 @@
-bye
diff --git pic.png pic.png
index 1111111..2222222 100644
Binary files pic.png and pic.png differ
")
         (parsed (code-review-diff-parse-raw raw))
         (files (code-review-diff-parsed-files parsed)))
    (should (equal (code-review-diff-parsed-preamble parsed) "preamble stat line\n"))
    (should (equal (mapcar #'code-review-diff-file-block-path files)
                   '("new name.txt" "gone.txt" "pic.png")))
    (should (= (length (code-review-diff-file-block-hunks (nth 0 files))) 0))
    (should (= (length (code-review-diff-file-block-hunks (nth 1 files))) 1))
    (should (= (length (code-review-diff-file-block-hunks (nth 2 files))) 0))
    ;; Round-trip with empty pin/order preserves exact raw diff
    (should (equal (code-review-diff-order-blocks parsed nil nil) raw))))

(ert-deftest code-review-test-move-file-up-and-down ()
  (code-review-test--with-washed-buffer
   code-review-test--three-file-diff
   (lambda ()
     (should (equal (code-review-test--file-names)
                    '("alpha.txt" "beta.txt" "gamma.txt")))
     ;; Move alpha.txt down -> beta, alpha, gamma
     (goto-char (oref (nth 0 (code-review-test--find-file-sections)) start))
     (code-review-move-file-down)
     (should (equal (code-review-test--file-names)
                    '("beta.txt" "alpha.txt" "gamma.txt")))
     (should (equal (oref (code-review--current-file-section) value) "alpha.txt"))
     ;; Move alpha.txt down again -> beta, gamma, alpha
     (code-review-move-file-down)
     (should (equal (code-review-test--file-names)
                    '("beta.txt" "gamma.txt" "alpha.txt")))
     ;; Move alpha.txt up -> beta, alpha, gamma
     (code-review-move-file-up)
     (should (equal (code-review-test--file-names)
                    '("beta.txt" "alpha.txt" "gamma.txt"))))))

(ert-deftest code-review-test-pin-file-and-hunk ()
  (code-review-test--with-washed-buffer
   code-review-test--three-file-diff
   (lambda ()
     ;; Pin gamma.txt -> moves to first place
     (let ((gamma (nth 2 (code-review-test--find-file-sections))))
       (goto-char (oref gamma start))
       (code-review-toggle-pin))
     (should (equal (code-review-test--file-names)
                    '("gamma.txt" "alpha.txt" "beta.txt")))

     ;; Pin second hunk of alpha.txt -> hunk moves to #1 in alpha.txt
     ;; and alpha.txt stays ahead of unpinned beta.txt (right after pinned gamma.txt)
     (let* ((alpha (nth 1 (code-review-test--find-file-sections)))
            (hunks (code-review-test--find-hunk-sections alpha))
            (h2 (nth 1 hunks)))
       (should (equal (oref h2 from-range) '(20 2)))
       (goto-char (oref h2 start))
       (code-review-toggle-pin))
     (should (equal (code-review-test--file-names)
                    '("gamma.txt" "alpha.txt" "beta.txt")))
     (let* ((alpha (nth 1 (code-review-test--find-file-sections)))
            (hunks (code-review-test--find-hunk-sections alpha)))
       (should (equal (oref (nth 0 hunks) from-range) '(20 2)))
       (should (equal (oref (nth 1 hunks) from-range) '(1 2))))

     ;; Pin beta.txt -> moves to #1 ahead of gamma.txt
     (let ((beta (nth 2 (code-review-test--find-file-sections))))
       (goto-char (oref beta start))
       (code-review-toggle-pin))
     (should (equal (code-review-test--file-names)
                    '("beta.txt" "gamma.txt" "alpha.txt"))))))

(ert-deftest code-review-test-order-blocks-pinned-only ()
  (let* ((parsed (code-review-diff-parse-raw code-review-test--three-file-diff))
         (alpha (car (code-review-diff-parsed-files parsed)))
         (h2-key (car (nth 1 (code-review-diff-file-block-hunks alpha))))
         (pinned (list '(file . "gamma.txt") h2-key))
         (only (code-review-diff-order-blocks parsed pinned nil 'only))
         (only-t (code-review-diff-order-blocks parsed pinned nil t)))
    (should (equal only-t only))
    (should (string-match-p "diff --git gamma.txt" only))
    (should (string-match-p "@@ -20,2 \\+21,3 @@" only))
    (should-not (string-match-p "diff --git beta.txt" only))))

(ert-deftest code-review-test-pinned-display-buffer ()
  (code-review-test--with-washed-buffer
   code-review-test--three-file-diff
   (lambda ()
     (code-review-set-pinned-display 'buffer)
     (goto-char (oref (nth 2 (code-review-test--find-file-sections)) start))
     (code-review-toggle-pin)
     (let* ((alpha (nth 1 (code-review-test--find-file-sections)))
            (h2 (nth 1 (code-review-test--find-hunk-sections alpha))))
       (goto-char (oref h2 start))
       (code-review-toggle-pin))
     ;; Pins stay in this buffer, ordered first.
     (should (equal (code-review-test--file-names)
                    '("gamma.txt" "alpha.txt" "beta.txt")))
     (let* ((alpha (nth 1 (code-review-test--find-file-sections)))
            (hunks (code-review-test--find-hunk-sections alpha)))
       (should (= (length hunks) 2))
       (should (equal (oref (car hunks) from-range) '(20 2))))
     (should-not (string-match-p "Return to this buffer" (buffer-string)))
     (let ((pinned-buf code-review--pinned-buffer)
           (source (current-buffer)))
       (unwind-protect
           (progn
             (should (buffer-live-p pinned-buf))
             (with-current-buffer pinned-buf
               (should code-review--pinned-buffer-p)
               (should (equal (code-review-test--file-names)
                              '("gamma.txt" "alpha.txt")))
               (let* ((alpha (nth 1 (code-review-test--find-file-sections)))
                      (hunks (code-review-test--find-hunk-sections alpha)))
                 (should (= (length hunks) 1))
                 (should (equal (oref (car hunks) from-range) '(20 2)))))
             (with-current-buffer source
               (code-review-set-pinned-display 'top)
               (should (eq code-review--pinned-display 'top))
               (should-not (buffer-live-p pinned-buf))
               (should (equal (code-review-test--file-names)
                              '("gamma.txt" "alpha.txt" "beta.txt")))))
         (when (buffer-live-p pinned-buf)
           (kill-buffer pinned-buf)))))))

(ert-deftest code-review-test-pinned-display-frame-fallback ()
  (cl-letf (((symbol-function 'display-graphic-p) (lambda (&rest _) nil)))
    (code-review-test--with-washed-buffer
     code-review-test--three-file-diff
     (lambda ()
       (code-review-set-pinned-display 'frame)
       (goto-char (oref (nth 2 (code-review-test--find-file-sections)) start))
       (code-review-toggle-pin)
       (should (equal (code-review-test--file-names)
                      '("gamma.txt" "alpha.txt" "beta.txt")))
       (should-not (string-match-p "Return to this buffer" (buffer-string)))
       (should-not (frame-live-p code-review--pinned-frame))
       (let ((pinned-buf code-review--pinned-buffer))
         (unwind-protect
             (progn
               (should (buffer-live-p pinned-buf))
               (with-current-buffer pinned-buf
                 (should (equal (code-review-test--file-names) '("gamma.txt")))))
           (when (buffer-live-p pinned-buf)
             (kill-buffer pinned-buf))))))))

(ert-deftest code-review-test-pinned-frame-geometry ()
  (let* ((code-review-pinned-frame-width 0.34)
         (window (selected-window))
         (edges (window-pixel-edges window))
         (geom (code-review--pinned-frame-geometry window))
         (win-w (- (nth 2 edges) (nth 0 edges)))
         (win-h (- (nth 3 edges) (nth 1 edges))))
    (should (= (length geom) 4))
    (should (= (nth 0 geom) (- (nth 2 edges)
                               (max 1 (min win-w (round (* 0.34 win-w)))))))
    (should (= (nth 1 geom) (nth 1 edges)))
    (should (= (nth 2 geom) (max 1 (min win-w (round (* 0.34 win-w))))))
    (should (= (nth 3 geom) (max 1 win-h)))))

(ert-deftest code-review-test-pinned-frame-live ()
  (skip-unless (display-graphic-p))
  (code-review-test--with-washed-buffer
   code-review-test--three-file-diff
   (lambda ()
     (display-buffer (current-buffer))
     (code-review-set-pinned-display 'frame)
     (goto-char (oref (nth 2 (code-review-test--find-file-sections)) start))
     (code-review-toggle-pin)
     (unwind-protect
         (progn
           (should (equal (car (code-review-test--file-names)) "gamma.txt"))
           (should (string-match-p "alpha.txt" (buffer-string)))
           (should (frame-live-p code-review--pinned-frame))
           (should (eq (frame-parent code-review--pinned-frame)
                       (window-frame (get-buffer-window (current-buffer) t))))
           (let ((frame code-review--pinned-frame))
             (code-review-set-pinned-display 'top)
             (should-not (frame-live-p frame))
             (should (eq code-review--pinned-display 'top))
             (should (equal (car (code-review-test--file-names)) "gamma.txt"))))
       (when (frame-live-p code-review--pinned-frame)
         (delete-frame code-review--pinned-frame))
       (when (buffer-live-p code-review--pinned-buffer)
         (kill-buffer code-review--pinned-buffer))))))

;;; Iteration 4 Tests: State Persistence, Canonical Keys, LRU Pruning

(ert-deftest code-review-test-state-roundtrip-and-lru ()
  (let* ((tmp-dir (make-temp-file "code-review-state-" t))
         (code-review-state-file (expand-file-name "state.eld" tmp-dir))
         (code-review-state-max-entries 2))
    (unwind-protect
        (let ((k1 '("/repo" commit "1111"))
              (k2 '("/repo" commit "2222"))
              (k3 '("/repo" commit "3333"))
              (s1 (code-review-state--create
                   :seen '((file . "a.txt"))
                   :pinned '((hunk "b.txt" (1 2) (1 3)))
                   :file-order '("b.txt" "a.txt"))))
          ;; Round-trip save & load
          (code-review-state-save k1 s1)
          (let ((loaded (code-review-state-load k1)))
            (should (equal (code-review-state-seen loaded) '((file . "a.txt"))))
            (should (equal (code-review-state-pinned loaded) '((hunk "b.txt" (1 2) (1 3)))))
            (should (equal (code-review-state-file-order loaded) '("b.txt" "a.txt"))))

          ;; LRU pruning keeps 2 most recent entries
          (code-review-state--write-store
           (list (cons k1 (list :seen '((file . "a.txt")) :updated-at 100.0))
                 (cons k2 (list :seen '((file . "b.txt")) :updated-at 300.0))
                 (cons k3 (list :seen '((file . "c.txt")) :updated-at 200.0))))
          (let ((store (code-review-state--read-store)))
            (should (= (length store) 2))
            (should (assoc k2 store))
            (should (assoc k3 store))
            (should-not (assoc k1 store)))

          ;; Saving empty state removes key
          (code-review-state-save k2 (code-review-state--create))
          (should-not (assoc k2 (code-review-state--read-store))))
      (delete-directory tmp-dir t))))

(ert-deftest code-review-test-persistence-across-sessions-and-ref-aliases ()
  (let* ((dir (make-temp-file "code-review-persist-repo-" t))
         (state-dir (make-temp-file "code-review-persist-state-" t))
         (code-review-state-file (expand-file-name "state.eld" state-dir)))
    (unwind-protect
        (let ((default-directory (file-name-as-directory dir))
              (magit-display-buffer-function
               #'magit-display-buffer-same-window-except-diff-v1))
          (call-process "git" nil nil nil "init" "-b" "main")
          (call-process "git" nil nil nil "config" "user.name" "Test")
          (call-process "git" nil nil nil "config" "user.email" "test@example.com")
          (with-temp-file (expand-file-name "a.txt" dir) (insert "a\n"))
          (with-temp-file (expand-file-name "b.txt" dir) (insert "b\n"))
          (with-temp-file (expand-file-name "c.txt" dir) (insert "c\n"))
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-m" "Init")
          (with-temp-file (expand-file-name "a.txt" dir) (insert "a2\n"))
          (with-temp-file (expand-file-name "b.txt" dir) (insert "b2\n"))
          (with-temp-file (expand-file-name "c.txt" dir) (insert "c2\n"))
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-m" "Change all three")

          (let ((head-oid (magit-rev-parse "HEAD"))
                (parent-oid (magit-rev-parse "HEAD~1")))
            ;; Canonical keys match across ref aliases
            (should (equal (code-review-state-canonical-key 'commit "HEAD")
                           (code-review-state-canonical-key 'commit "main")))
            (should (equal (code-review-state-canonical-key 'commit "HEAD")
                           (code-review-state-canonical-key 'commit head-oid)))
            (should (equal (code-review-state-canonical-key 'range "HEAD~1..HEAD")
                           (code-review-state-canonical-key
                            'range (format "%s..%s" parent-oid head-oid))))

            ;; Session 1: open via "HEAD", mark a.txt seen, pin c.txt, kill buffer
            (let ((buf (code-review-show-commit "HEAD")))
              (with-current-buffer buf
                (goto-char (oref (nth 0 (code-review-test--find-file-sections)) start))
                (code-review-toggle-seen) ; a.txt seen
                (let ((c-sec (cl-find "c.txt" (code-review-test--find-file-sections)
                                      :key (lambda (s) (oref s value)) :test #'equal)))
                  (goto-char (oref c-sec start))
                  (code-review-toggle-pin))) ; c.txt pinned to top
              (kill-buffer buf))

            ;; Session 2: reopen via full OID -> state restored automatically
            (with-temp-buffer
              (setq default-directory (file-name-as-directory dir))
              (let ((buf (code-review-show-commit head-oid)))
                (unwind-protect
                    (with-current-buffer buf
                      (should (equal (code-review-test--file-names)
                                     '("c.txt" "a.txt" "b.txt")))
                      (let ((a-sec (cl-find "a.txt" (code-review-test--find-file-sections)
                                            :key (lambda (s) (oref s value)) :test #'equal))
                            (c-sec (cl-find "c.txt" (code-review-test--find-file-sections)
                                            :key (lambda (s) (oref s value)) :test #'equal)))
                        (should (code-review--section-seen-p a-sec))
                        (should (oref a-sec hidden))
                        (should (code-review--section-pinned-p c-sec)))
                      ;; Reset state clears persistence and restores default order
                      (code-review-reset-state)
                      (should (equal (code-review-test--file-names)
                                     '("a.txt" "b.txt" "c.txt")))
                    (should (code-review-state-empty-p
                             (code-review-state-load code-review--review-key))))
                (when (buffer-live-p buf) (kill-buffer buf)))))))
      (delete-directory dir t)
      (delete-directory state-dir t))))

(defun code-review-test--seen-badge-overlays ()
  "Return all `[seen]' badge overlays currently in the buffer."
  (seq-filter (lambda (ov)
                (and (overlay-get ov 'code-review-seen)
                     (overlay-get ov 'after-string)))
              (overlays-in (point-min) (point-max))))

(ert-deftest code-review-test-no-stale-seen-overlays-on-refresh-or-reuse ()
  (let* ((dir (make-temp-file "code-review-stale-ov-" t))
         (code-review-state-file nil))
    (unwind-protect
        (let ((default-directory (file-name-as-directory dir))
              (magit-display-buffer-function
               #'magit-display-buffer-same-window-except-diff-v1))
          (call-process "git" nil nil nil "init" "-b" "main")
          (call-process "git" nil nil nil "config" "user.name" "Test")
          (call-process "git" nil nil nil "config" "user.email" "test@example.com")
          (with-temp-file (expand-file-name "a.txt" dir) (insert "a1\n"))
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-m" "Commit 1")
          (with-temp-file (expand-file-name "a.txt" dir) (insert "a2\n"))
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-m" "Commit 2")
          (with-temp-file (expand-file-name "b.txt" dir) (insert "b1\n"))
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-m" "Commit 3")

          (let ((buf (code-review-show-commit "HEAD~1")))
            (unwind-protect
                (progn
                  ;; Mark a.txt seen and refresh 3 times
                  (with-current-buffer buf
                    (goto-char (oref (car (code-review-test--find-file-sections)) start))
                    (code-review-toggle-seen)
                    (dotimes (_ 3)
                      (magit-refresh-buffer))
                    ;; Exactly 1 [seen] badge on a.txt, and NONE at point-min
                    (let ((badges (code-review-test--seen-badge-overlays)))
                      (should (= (length badges) 1))
                      (should (> (overlay-start (car badges)) (point-min)))))
                  ;; Reuse the same buffer for a different commit (HEAD)
                  (let ((buf2 (with-temp-buffer
                                (setq default-directory (file-name-as-directory dir))
                                (code-review-show-commit "HEAD"))))
                    (should (eq buf buf2))
                    (with-current-buffer buf2
                      ;; Zero [seen] badges should remain in the new commit view
                      (should (null (code-review-test--seen-badge-overlays))))))
              (when (buffer-live-p buf) (kill-buffer buf)))))
      (delete-directory dir t))))

(ert-deftest code-review-test-dwim-dispatch-and-magit-integration ()
  (let ((dir (make-temp-file "code-review-dwim-" t))
        (code-review-state-file nil))
    (unwind-protect
        (let ((default-directory (file-name-as-directory dir))
              (magit-display-buffer-function
               #'magit-display-buffer-same-window-except-diff-v1))
          (call-process "git" nil nil nil "init" "-b" "main")
          (call-process "git" nil nil nil "config" "user.name" "Test")
          (call-process "git" nil nil nil "config" "user.email" "test@example.com")
          (with-temp-file (expand-file-name "a.txt" dir) (insert "a1\n"))
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-m" "Init")
          (with-temp-file (expand-file-name "a.txt" dir) (insert "a2\n"))
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-m" "Second")

          ;; DWIM on single commit -> opens commit mode
          (cl-letf (((symbol-function 'magit-diff--dwim)
                     (lambda () '(commit . "HEAD"))))
            (let ((buf (code-review-dwim)))
              (unwind-protect
                  (with-current-buffer buf
                    (should (eq major-mode 'code-review-mode))
                    (should (eq code-review--kind 'commit))
                    (should (equal code-review--target "HEAD")))
                (when (buffer-live-p buf) (kill-buffer buf)))))

          ;; DWIM on highlighted range -> opens range mode
          (with-temp-buffer
            (setq default-directory (file-name-as-directory dir))
            (cl-letf (((symbol-function 'magit-diff--dwim)
                       (lambda () "HEAD~1..HEAD")))
              (let ((buf (code-review-dwim)))
                (unwind-protect
                    (with-current-buffer buf
                      (should (eq major-mode 'code-review-mode))
                      (should (eq code-review--kind 'range))
                      (should (equal code-review--target "HEAD~1..HEAD")))
                  (when (buffer-live-p buf) (kill-buffer buf))))))

          ;; Magit transient integration replaces "d" with code-review-dwim (idempotently)
          (code-review-setup-magit-integration)
          (code-review-setup-magit-integration)
          (let ((d-suffix (transient-get-suffix 'magit-diff "d"))
                (D-suffix (transient-get-suffix 'magit-diff "D")))
            (should (eq (plist-get (cdr d-suffix) :command) 'code-review-dwim))
            (should (eq (plist-get (cdr D-suffix) :command) 'magit-diff-dwim)))

          ;; magit-show-commit redirects single commit and highlighted commit range
          (unwind-protect
              (progn
                (with-temp-buffer
                  (setq default-directory (file-name-as-directory dir))
                  (let ((buf (magit-show-commit "HEAD")))
                    (unwind-protect
                        (with-current-buffer buf
                          (should (eq major-mode 'code-review-mode))
                          (should (eq code-review--kind 'commit))
                          (should (equal code-review--target "HEAD")))
                      (when (buffer-live-p buf) (kill-buffer buf)))))
                (with-temp-buffer
                  (setq default-directory (file-name-as-directory dir))
                  (cl-letf (((symbol-function 'use-region-p) (lambda () t))
                            ((symbol-function 'magit-region-values)
                             (lambda (&rest _) '("HEAD" "HEAD~1"))))
                    (let ((buf (magit-show-commit "HEAD")))
                      (unwind-protect
                          (with-current-buffer buf
                            (should (eq major-mode 'code-review-mode))
                            (should (eq code-review--kind 'range))
                            (should (equal code-review--target "HEAD~1..HEAD")))
                        (when (buffer-live-p buf) (kill-buffer buf)))))))
            (code-review-teardown-magit-integration)))
      (delete-directory dir t))))

(ert-deftest code-review-test-wash-hook-narrowed-to-diff-in-commit-view ()
  (let* ((dir (make-temp-file "code-review-narrow-" t))
         (code-review-state-file nil)
         (hook-saw-commit-msg nil)
         (hook-saw-diff nil)
         (hook-fn
          (lambda ()
            (let ((txt (buffer-substring-no-properties
                        (point-min) (point-max))))
              (when (string-search "UNIQUE_COMMIT_SUBJECT_TOKEN" txt)
                (setq hook-saw-commit-msg t))
              (when (string-search "diff --git " txt)
                (setq hook-saw-diff t))))))
    (add-hook 'magit-diff-wash-diffs-hook hook-fn)
    (unwind-protect
        (let ((default-directory (file-name-as-directory dir))
              (magit-display-buffer-function
               #'magit-display-buffer-same-window-except-diff-v1))
          (call-process "git" nil nil nil "init" "-b" "main")
          (call-process "git" nil nil nil "config" "user.name" "Test")
          (call-process "git" nil nil nil "config" "user.email" "test@example.com")
          (with-temp-file (expand-file-name "a.txt" dir) (insert "a1\n"))
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-m" "Init")
          (with-temp-file (expand-file-name "a.txt" dir) (insert "a2\n"))
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-m" "UNIQUE_COMMIT_SUBJECT_TOKEN")
          (let ((buf (code-review-show-commit "HEAD")))
            (unwind-protect
                (with-current-buffer buf
                  (should hook-saw-diff)
                  (should-not hook-saw-commit-msg)
                  ;; Commit message is still present in the final buffer
                  (should (string-search "UNIQUE_COMMIT_SUBJECT_TOKEN"
                                         (buffer-substring-no-properties
                                          (point-min) (point-max)))))
              (when (buffer-live-p buf) (kill-buffer buf)))))
      (remove-hook 'magit-diff-wash-diffs-hook hook-fn)
      (delete-directory dir t))))

(ert-deftest code-review-test-custom-badge-strings ()
  (let ((code-review-seen-badge "[done]")
        (code-review-pinned-badge "*"))
    (code-review-test--with-washed-buffer
     code-review-test--sample-diff
     (lambda ()
       (goto-char (oref (nth 0 (code-review-test--find-file-sections)) start))
       (code-review-toggle-seen)
       (goto-char (oref (nth 1 (code-review-test--find-file-sections)) start))
       (code-review-toggle-pin)
       (let ((seen-badges (code-review-test--seen-badge-overlays))
             (pin-badges (seq-filter (lambda (ov) (overlay-get ov 'code-review-pinned))
                                     (overlays-in (point-min) (point-max)))))
         (should (= (length seen-badges) 1))
         (should (equal (substring-no-properties
                         (overlay-get (car seen-badges) 'after-string))
                        " [done]"))
         (should (= (length pin-badges) 1))
         (should (equal (substring-no-properties
                         (overlay-get (car pin-badges) 'after-string))
                        " *"))))))
  ;; Nil/empty disables badge text overlays cleanly
  (let ((code-review-seen-badge nil)
        (code-review-pinned-badge ""))
    (code-review-test--with-washed-buffer
     code-review-test--sample-diff
     (lambda ()
       (goto-char (oref (nth 0 (code-review-test--find-file-sections)) start))
       (code-review-toggle-seen)
       (goto-char (oref (nth 1 (code-review-test--find-file-sections)) start))
       (code-review-toggle-pin)
       (should (null (code-review-test--seen-badge-overlays)))
       (should (null (seq-filter (lambda (ov) (overlay-get ov 'code-review-pinned))
                                 (overlays-in (point-min) (point-max)))))))))

;;; Forge Iteration 1 Tests: Multi-page JSON, GitLab Normalization, Error Handling

(ert-deftest code-review-test-forge-parse-json-pages ()
  ;; Empty input
  (should (null (code-review-forge-parse-json-pages "")))
  (should (null (code-review-forge-parse-json-pages "   \n ")))
  ;; Single JSON object
  (let ((obj (code-review-forge-parse-json-pages "{\"iid\": 42, \"title\": \"Fix\"}")))
    (should (= (alist-get 'iid obj) 42))
    (should (equal (alist-get 'title obj) "Fix")))
  ;; Single JSON array
  (should (= (length (code-review-forge-parse-json-pages "[{\"id\":1},{\"id\":2}]")) 2))
  ;; Concatenated paginated arrays (glab api --paginate output)
  (let ((merged (code-review-forge-parse-json-pages
                 "[{\"id\":1}][{\"id\":2},{\"id\":3}]\n[{\"id\":4}]")))
    (should (equal (mapcar (lambda (x) (alist-get 'id x)) merged)
                   '(1 2 3 4)))))

(ert-deftest code-review-test-gitlab-parse-mr-and-discussions ()
  (let* ((mr-json "{\"iid\": 17, \"title\": \"Add feature\", \"state\": \"opened\",
                    \"source_branch\": \"feat/x\", \"target_branch\": \"main\",
                    \"web_url\": \"https://gitlab.example.com/g/p/-/merge_requests/17\",
                    \"author\": {\"username\": \"alice\"},
                    \"diff_refs\": {\"base_sha\": \"aaa\", \"start_sha\": \"bbb\", \"head_sha\": \"ccc\"}}")
         (mr (code-review-forge-gitlab--parse-mr
              (code-review-forge-parse-json-pages mr-json))))
    (should (= (code-review-mr-id mr) 17))
    (should (equal (code-review-mr-title mr) "Add feature"))
    (should (equal (code-review-mr-author mr) "alice"))
    (should (equal (code-review-mr-base-sha mr) "aaa"))
    (should (equal (code-review-mr-head-sha mr) "ccc"))
    (should (eq (code-review-mr-provider mr) 'gitlab)))

  (let* ((disc-json
          "[
             {
               \"id\": \"d-inline-add\",
               \"notes\": [
                 {
                   \"id\": 1, \"system\": false, \"resolvable\": true, \"resolved\": false,
                   \"author\": {\"username\": \"bob\"},
                   \"body\": \"Looks great, small nit\",
                   \"created_at\": \"2026-12-01T10:00:00Z\",
                   \"position\": {
                     \"position_type\": \"text\",
                     \"old_path\": \"alpha.txt\", \"new_path\": \"alpha.txt\",
                     \"old_line\": null, \"new_line\": 3
                   }
                 },
                 {
                   \"id\": 2, \"system\": false, \"resolvable\": true, \"resolved\": false,
                   \"author\": {\"username\": \"alice\"},
                   \"body\": \"Will fix!\",
                   \"created_at\": \"2026-12-01T10:05:00Z\"
                 }
               ]
             },
             {
               \"id\": \"d-system-only\",
               \"notes\": [
                 {\"id\": 3, \"system\": true, \"author\": {\"username\": \"alice\"}, \"body\": \"added 1 commit\"}
               ]
             },
             {
               \"id\": \"d-resolved\",
               \"notes\": [
                 {
                   \"id\": 4, \"system\": false, \"resolvable\": true, \"resolved\": true,
                   \"author\": {\"username\": \"carol\"},
                   \"body\": \"Done\",
                   \"position\": {
                     \"position_type\": \"text\",
                     \"old_path\": \"alpha.txt\", \"new_path\": \"alpha.txt\",
                     \"old_line\": 2, \"new_line\": null
                   }
                 }
               ]
             },
             {
               \"id\": \"d-general\",
               \"notes\": [
                 {\"id\": 5, \"system\": false, \"resolvable\": false, \"resolved\": false,
                  \"author\": {\"username\": \"dave\"}, \"body\": \"Overall LGTM\"}
               ]
             }
           ]")
         (code-review-show-system-notes nil)
         (threads (code-review-forge-gitlab-parse-discussions
                   (code-review-forge-parse-json-pages disc-json))))
    ;; System-only discussion is filtered out
    (should (= (length threads) 3))
    (let ((t1 (nth 0 threads))
          (t2 (nth 1 threads))
          (t3 (nth 2 threads)))
      (should (equal (code-review-thread-id t1) "d-inline-add"))
      (should (eq (code-review-thread-kind t1) 'inline))
      (should (equal (code-review-thread-new-path t1) "alpha.txt"))
      (should (null (code-review-thread-old-line t1)))
      (should (= (code-review-thread-new-line t1) 3))
      (should (code-review-thread-resolvable-p t1))
      (should-not (code-review-thread-resolved-p t1))
      (should (= (length (code-review-thread-notes t1)) 2))
      ;; Resolved deletion thread
      (should (eq (code-review-thread-kind t2) 'inline))
      (should (= (code-review-thread-old-line t2) 2))
      (should (null (code-review-thread-new-line t2)))
      (should (code-review-thread-resolved-p t2))
      ;; General MR thread
      (should (eq (code-review-thread-kind t3) 'general))
      (should (equal (code-review-note-body (car (code-review-thread-notes t3)))
                     "Overall LGTM")))))

(ert-deftest code-review-test-forge-missing-executable-error ()
  (let ((got-err nil))
    (code-review-forge-run-async
     "nonexistent-glab-binary-xyz" '("api" "version")
     (lambda (_out err) (setq got-err err)))
    (should (stringp got-err))
    (should (string-search "not found" got-err))))

;;; Forge Iteration 2 Tests: Inline Overlays, Sections, Navigation & MR Launcher

(defun code-review-test--inline-comments ()
  "Return inline comment blocks as (ANCHOR-LINE . TEXT), buffer order."
  (let ((blocks nil)
        (pos (point-min)))
    (while (setq pos (text-property-not-all
                      pos (point-max) 'code-review-comment-line nil))
      (let ((end (or (text-property-not-all
                      pos (point-max) 'code-review-comment-line t)
                     (point-max))))
        (push (cons (save-excursion
                      (goto-char pos)
                      (buffer-substring-no-properties (pos-bol) (pos-eol)))
                    (buffer-substring-no-properties pos end))
              blocks)
        (setq pos end)))
    (nreverse blocks)))

(defun code-review-test--sample-threads ()
  "Return mixed inline (add/del/context/outdated/resolved) and general threads."
  (list
   ;; General MR comment
   (code-review-thread--create
    :id "t-gen" :kind 'general
    :notes (list (code-review-note--create
                  :id 1 :author "dave" :body "General MR note"
                  :created-at "2026-12-01T10:00:00Z")))
   ;; Inline on deleted line 2 of alpha.txt (-line2), resolved
   (code-review-thread--create
    :id "t-del" :kind 'inline
    :old-path "alpha.txt" :new-path "alpha.txt"
    :old-line 2 :new-line nil
    :resolvable-p t :resolved-p t
    :notes (list (code-review-note--create
                  :id 2 :author "carol" :body "Why delete line2?"
                  :created-at "2026-12-01T10:01:00Z")))
   ;; Inline on added line 3 of alpha.txt (+line2b), unresolved with reply
   (code-review-thread--create
    :id "t-add" :kind 'inline
    :old-path "alpha.txt" :new-path "alpha.txt"
    :old-line nil :new-line 3
    :resolvable-p t :resolved-p nil
    :notes (list (code-review-note--create
                  :id 3 :author "bob" :body "Check line2b edge case"
                  :created-at "2026-12-01T10:02:00Z")
                 (code-review-note--create
                  :id 4 :author "alice" :body "Good catch, fixed!"
                  :created-at "2026-12-01T10:03:00Z")))
   ;; Inline on context line 1 of beta.txt ( foo)
   (code-review-thread--create
    :id "t-ctx" :kind 'inline
    :old-path "beta.txt" :new-path "beta.txt"
    :old-line 1 :new-line 1
    :resolvable-p t :resolved-p nil
    :notes (list (code-review-note--create
                  :id 5 :author "eve" :body "Context comment on foo"
                  :created-at "2026-12-01T10:04:00Z")))
   ;; Outdated inline comment on a file/line not in this diff
   (code-review-thread--create
    :id "t-outdated" :kind 'inline
    :old-path "missing.txt" :new-path "missing.txt"
    :old-line nil :new-line 99
    :resolvable-p t :resolved-p nil
    :notes (list (code-review-note--create
                  :id 6 :author "frank" :body "Stale thread body"
                  :created-at "2026-12-01T10:05:00Z")))))

(ert-deftest code-review-test-comment-lines-wrap-to-width ()
  (let ((word (make-string 50 ?a))
        (parts (code-review-comments--break-line "one two three four five six" 10)))
    (should (equal (apply #'concat (code-review-comments--hard-break word 10)) word))
    (should (cl-every (lambda (part) (<= (string-width part) 10))
                      (code-review-comments--hard-break word 10)))
    (should (> (length parts) 1))
    (should (cl-every (lambda (part) (<= (string-width part) 10)) parts)))
  (cl-letf (((symbol-function 'code-review-comments--wrap-columns) (lambda () 24)))
    (let ((text (code-review-comments--format-body-lines (make-string 80 ?b) "  │ ")))
      (dolist (line (split-string text "\n" t))
        (should (<= (string-width line) 24))))))

(ert-deftest code-review-test-inline-comments-and-sections ()
  (code-review-test--with-washed-buffer
   code-review-test--sample-diff
   (lambda ()
     (setq code-review--threads (code-review-test--sample-threads))
     (code-review--rerender-from-cache)
     ;; 3 matched inline comments: -line2, +line2b, context foo
     (let ((comments (code-review-test--inline-comments)))
       (should (= (length comments) 3))
       (should (equal (mapcar #'car comments) '("-line2" "+line2b" " foo")))
       ;; Default resolved mode is 'collapsed -> 1-line summary for -line2
       (let ((res-str (substring-no-properties (cdr (nth 0 comments)))))
         (should (string-search "[resolved]" res-str))
         (should-not (string-search "┌─" res-str)))
       ;; Unresolved thread with reply shows full box and reply
       (let ((add-str (substring-no-properties (cdr (nth 1 comments)))))
         (should (string-search "@bob" add-str))
         (should (string-search "@alice" add-str))
         (should (string-search "Check line2b edge case" add-str)))
       ;; Comment rows are real lines, so motion can enter and leave them.
       (goto-char (point-min))
       (re-search-forward "^\\+line2b")
       (forward-line 1)
       (should (get-text-property (point) 'code-review-comment-line))
       (while (and (not (eobp))
                   (get-text-property (point) 'code-review-comment-line))
         (forward-line 1))
       (should (equal (buffer-substring-no-properties (pos-bol) (pos-eol))
                      " line3"))
       (let* ((hunk (magit-diff--hunk-section))
              (with-comments (magit-diff-hunk-line hunk nil)))
         (code-review-toggle-comments)
         (goto-char (point-min))
         (re-search-forward "^ line3")
         (should (equal (magit-diff-hunk-line hunk nil) with-comments))
         (code-review-toggle-comments)))

     ;; General MR Discussion and Outdated sections exist in buffer
     (let ((text (buffer-substring-no-properties (point-min) (point-max))))
       (should (string-search "MR Discussion (1)" text))
       (should (string-search "General MR note" text))
       (should (string-search "Outdated / Other Diff Comments (1)" text))
       (should (string-search "missing.txt:99" text)))

     ;; Cycle resolved mode: collapsed -> expanded -> hidden -> collapsed
     (code-review-toggle-resolved-comments)
     (should (eq code-review--show-resolved-comments 'expanded))
     (let ((res-str (substring-no-properties
                     (cdr (car (code-review-test--inline-comments))))))
       (should (string-search "┌─" res-str)))

     (code-review-toggle-resolved-comments)
     (should (eq code-review--show-resolved-comments 'hidden))
     ;; Resolved comment removed -> only 2 inline comments left
     (should (= (length (code-review-test--inline-comments)) 2))

     ;; Toggle all inline comments off & back on
     (code-review-toggle-comments)
     (should (null (code-review-test--inline-comments)))
     (code-review-toggle-comments)
     (should (= (length (code-review-test--inline-comments)) 2))

     ;; Reordering files preserves comment lines cleanly without duplicates
     (goto-char (oref (nth 0 (code-review-test--find-file-sections)) start))
     (code-review-move-file-down)
     (should (= (length (code-review-test--inline-comments)) 2)))))

(ert-deftest code-review-test-comment-point-stays-in-hunk ()
  "Point on an inline comment keeps the hunk focused and comment faces."
  (code-review-test--with-washed-buffer
   code-review-test--sample-diff
   (lambda ()
     (setq code-review--threads (code-review-test--sample-threads))
     (code-review--rerender-from-cache)
     (goto-char (point-min))
     (re-search-forward "^\\+line2b")
     (let ((hunk (magit-current-section))
           (anchor (pos-bol)))
       (should (code-review--hunk-section-p hunk))
       (forward-line 1)
       (should (get-text-property (point) 'code-review-comment-line))
       (should (eq (magit-current-section) hunk))
       ;; Same transition Magit makes when point enters the comment:
       ;; unpaint, then highlight whatever section is current.
       (let ((inhibit-read-only t))
         (save-excursion
           (goto-char (oref hunk start))
           (magit-section-paint hunk nil)))
       (setq magit-section-focused-sections nil)
       (magit-section-update-highlight t)
       (should (eq (magit-current-section) hunk))
       (should (memq hunk magit-section-highlighted-sections))
       (let ((heading-ov
              (seq-find
               (lambda (ov)
                 (and (eq (overlay-get ov 'font-lock-face)
                          'magit-diff-hunk-heading-highlight)
                      (<= (overlay-start ov) (oref hunk start))
                      (> (overlay-end ov) (oref hunk start))))
               magit-section-highlight-overlays)))
         (should heading-ov))
       (goto-char anchor)
       (should (eq (get-text-property anchor 'font-lock-face)
                   'magit-diff-added-highlight))
       (should (eq (get-text-property (line-end-position) 'font-lock-face)
                   'magit-diff-added-highlight))
       (re-search-forward "Check line2b")
       (should (eq (get-text-property (match-beginning 0) 'face)
                   'code-review-comment-body))
       (should-not (memq (get-text-property (match-beginning 0) 'font-lock-face)
                         '(magit-diff-context
                           magit-diff-context-highlight)))))))

(ert-deftest code-review-test-comment-navigation ()
  (code-review-test--with-washed-buffer
   code-review-test--sample-diff
   (lambda ()
     (setq code-review--threads (code-review-test--sample-threads))
     (code-review--rerender-from-cache)
     (goto-char (point-min))
     (let (visited)
       (dotimes (_ 6)
         (let ((before (point)))
           (code-review-next-comment)
           (when (> (point) before)
             (push (buffer-substring-no-properties (pos-bol) (pos-eol)) visited))))
       (setq visited (nreverse visited))
       ;; Should visit general thread, then inline -line2, +line2b, and context foo
       (should (member "-line2" visited))
       (should (member "+line2b" visited))
       (should (member " foo" visited))
       ;; Navigating backward moves to earlier comment line
       (let ((last-pos (point)))
         (code-review-previous-comment)
         (should (< (point) last-pos)))))))

(ert-deftest code-review-test-open-mr-flow ()
  (let ((dir (make-temp-file "code-review-mr-" t))
        (code-review-state-file nil))
    (unwind-protect
        (let ((default-directory (file-name-as-directory dir))
              (magit-display-buffer-function
               #'magit-display-buffer-same-window-except-diff-v1))
          (call-process "git" nil nil nil "init" "-b" "feat")
          (call-process "git" nil nil nil "config" "user.name" "Test")
          (call-process "git" nil nil nil "config" "user.email" "test@example.com")
          (with-temp-file (expand-file-name "alpha.txt" dir) (insert "line1\nline2\nline3\n"))
          (call-process "git" nil nil nil "add" ".")
          (call-process "git" nil nil nil "commit" "-m" "Base")
          (let ((base-sha (magit-rev-parse "HEAD")))
            (with-temp-file (expand-file-name "alpha.txt" dir)
              (insert "line1\nline2-mod\nline2b\nline3\n"))
            (call-process "git" nil nil nil "add" ".")
            (call-process "git" nil nil nil "commit" "-m" "Head")
            (let* ((head-sha (magit-rev-parse "HEAD"))
                   (fake-mr (code-review-mr--create
                             :id 99 :title "My MR" :author "alice"
                             :state "opened" :source-branch "feat" :target-branch "main"
                             :base-sha base-sha :start-sha base-sha :head-sha head-sha
                             :provider 'gitlab))
                   (fake-threads
                    (list (code-review-thread--create
                           :id "mr-t1" :kind 'inline
                           :old-path "alpha.txt" :new-path "alpha.txt"
                           :old-line nil :new-line 3
                           :notes (list (code-review-note--create
                                         :id 10 :author "bob" :body "Nice MR change"
                                         :created-at "2026-12-07T12:00:00Z"))))))
              (cl-letf (((symbol-function 'code-review-forge-get-mr-sync)
                         (lambda (&rest _) fake-mr))
                        ((symbol-function 'code-review-forge-fetch-discussions)
                         (lambda (_prov _iid cb &optional _dir)
                           (funcall cb fake-threads nil))))
                (let ((buf (code-review-open-mr 99)))
                  (unwind-protect
                      (with-current-buffer buf
                        (should (eq major-mode 'code-review-mode))
                        (should (= (code-review-mr-id code-review--mr) 99))
                        (should (= (length (code-review-test--inline-comments)) 1))
                        (should (string-search
                                 "Nice MR change"
                                 (cdr (car (code-review-test--inline-comments))))))
                    (when (buffer-live-p buf) (kill-buffer buf))))))))
      (delete-directory dir t))))

;;; Forge Iteration 3 Tests: Write Payloads, Composer, Resolve

(defun code-review-test--sample-mr ()
  "Return an MR struct with the SHAs an inline comment needs."
  (code-review-mr--create
   :id 7 :title "Write" :provider 'gitlab
   :base-sha "base" :start-sha "start" :head-sha "head"))

(defun code-review-test--kill-comment-buffers ()
  "Kill leftover composer and thread-view buffers."
  (dolist (buf (buffer-list))
    (when (and (buffer-live-p buf)
               (string-match-p "\\`\\*code-review-\\(comment\\|thread:\\)"
                               (buffer-name buf)))
      (kill-buffer buf))))

(defun code-review-test--capture-write (fn)
  "Call FN while recording one `code-review-forge-run-async' invocation.
Return (PROGRAM ARGS DIRECTORY INPUT)."
  (let (call)
    (cl-letf (((symbol-function 'code-review-forge-run-async)
               (lambda (program args callback &optional directory input)
                 (setq call (list program args directory input))
                 (funcall callback "{\"id\":1}" nil)
                 nil)))
      (funcall fn))
    call))

(ert-deftest code-review-test-gitlab-write-payloads ()
  (let* ((body "@alice `code` \"quoted\"\nsecond line")
         (base '(:base-sha "base" :start-sha "start" :head-sha "head"
                 :old-path "foo.rb" :new-path "foo.rb")))
    ;; Added lines send only new_line, deleted lines only old_line,
    ;; context lines send both.  The body is JSON, not a shell argument.
    (dolist (case '((nil 42) (7 nil) (4 9)))
      (let* ((old (car case))
             (new (cadr case))
             (json (code-review-forge-gitlab--inline-payload
                    (append base
                            (and old (list :old-line old))
                            (and new (list :new-line new)))
                    body))
             (data (code-review-forge-parse-json-pages json))
             (pos (alist-get 'position data)))
        (should (equal (alist-get 'body data) body))
        (should (equal (alist-get 'position_type pos) "text"))
        (should (equal (alist-get 'base_sha pos) "base"))
        (should (equal (alist-get 'start_sha pos) "start"))
        (should (equal (alist-get 'head_sha pos) "head"))
        (should (equal (alist-get 'old_path pos) "foo.rb"))
        (should (equal (alist-get 'new_path pos) "foo.rb"))
        (if old
            (should (equal (alist-get 'old_line pos) old))
          (should-not (assq 'old_line pos)))
        (if new
            (should (equal (alist-get 'new_line pos) new))
          (should-not (assq 'new_line pos)))))
    (let ((reply (code-review-forge-parse-json-pages
                  (code-review-forge-gitlab--body-payload body))))
      (should (equal (alist-get 'body reply) body)))
    (should (eq (alist-get 'resolved
                           (code-review-forge-parse-json-pages
                            (code-review-forge-gitlab--resolved-payload t)))
                t))
    (let ((off (code-review-forge-parse-json-pages
                (code-review-forge-gitlab--resolved-payload nil))))
      (should (assq 'resolved off))
      (should-not (alist-get 'resolved off)))))

(ert-deftest code-review-test-gitlab-write-requests ()
  (let* ((pos '(:base-sha "base" :start-sha "start" :head-sha "head"
                :old-path "a.txt" :new-path "b.txt" :new-line 3))
         (inline (code-review-test--capture-write
                  (lambda ()
                    (code-review-forge-post-inline-comment
                     'gitlab 7 pos "nit" #'ignore "/repo"))))
         (reply (code-review-test--capture-write
                 (lambda ()
                   (code-review-forge-post-reply
                    'gitlab 7 "disc/1" "reply" #'ignore "/repo"))))
         (note (code-review-test--capture-write
                (lambda ()
                  (code-review-forge-post-general-note
                   'gitlab 7 "general" #'ignore "/repo"))))
         (resolved (code-review-test--capture-write
                    (lambda ()
                      (code-review-forge-set-resolved
                       'gitlab 7 "disc/1" nil #'ignore "/repo"))))
         (edit (code-review-test--capture-write
                (lambda ()
                  (code-review-forge-edit-note
                   'gitlab 7 "disc/1" 9 "edited" #'ignore "/repo"))))
         (delete (code-review-test--capture-write
                  (lambda ()
                    (code-review-forge-delete-note
                     'gitlab 7 "disc/1" 9 #'ignore "/repo")))))
    (dolist (call (list inline reply note resolved edit))
      (should (equal (car call) "glab"))
      (should (equal (nth 2 call) "/repo"))
      (let ((args (nth 1 call)))
        (should (equal (seq-take args 2) '("api" "-X")))
        (should (member "Content-Type: application/json" args))
        (should (member "--input" args))
        (should (member "-" args))
        (should-not (member "-f" args))))
    (should (equal (nth 2 (nth 1 inline)) "POST"))
    (should (equal (car (last (nth 1 inline)))
                   "projects/:fullpath/merge_requests/7/discussions"))
    (let ((data (code-review-forge-parse-json-pages (nth 3 inline))))
      (should (equal (alist-get 'body data) "nit"))
      (should (= (alist-get 'new_line (alist-get 'position data)) 3))
      (should (equal (alist-get 'new_path (alist-get 'position data)) "b.txt")))
    (should (equal (car (last (nth 1 reply)))
                   "projects/:fullpath/merge_requests/7/discussions/disc%2F1/notes"))
    (should (equal (car (last (nth 1 note)))
                   "projects/:fullpath/merge_requests/7/notes"))
    (should (equal (nth 2 (nth 1 resolved)) "PUT"))
    (should (string-search "\"resolved\":false" (nth 3 resolved)))
    (should (equal (nth 2 (nth 1 edit)) "PUT"))
    (should (equal (alist-get 'body
                              (code-review-forge-parse-json-pages (nth 3 edit)))
                   "edited"))
    (should (equal (nth 1 delete)
                   '("api" "-X" "DELETE"
                     "projects/:fullpath/merge_requests/7/discussions/disc%2F1/notes/9")))
    (should-not (nth 3 delete))
    (should-error
     (code-review-forge-post-reply 'github 1 "d" "x" #'ignore)
     :type 'user-error)))

(ert-deftest code-review-test-comment-composer-submit-cancel ()
  (let* ((mr (code-review-test--sample-mr))
         (body "@alice `code` \"quoted\"\nsecond")
         (spec (list :action 'inline :mr mr :source nil :directory "/repo"
                     :header "New comment on foo.rb:3"
                     :position '(:old-path "foo.rb" :new-path "foo.rb"
                                 :new-line 3 :base-sha "base"
                                 :start-sha "start" :head-sha "head")))
         (calls nil))
    (unwind-protect
        (cl-letf (((symbol-function 'code-review-forge-run-async)
                   (lambda (program args callback &optional directory input)
                     (push (list program args directory input) calls)
                     (funcall callback "{\"id\":\"d1\"}" nil)
                     nil)))
          (let ((buf (code-review-comment--create-buffer spec)))
            (with-current-buffer buf
              (should (eq major-mode 'code-review-comment-mode))
              (should (equal header-line-format '("New comment on foo.rb:3")))
              (should (eq (key-binding (kbd "C-c C-c")) #'code-review-comment-submit))
              (should (eq (key-binding (kbd "C-c C-k")) #'code-review-comment-cancel))
              (should-error (code-review-comment-submit) :type 'user-error)
              (insert "   ")
              (should-error (code-review-comment-submit) :type 'user-error)
              (erase-buffer)
              (insert body)
              (code-review-comment-submit))
            (should-not (buffer-live-p buf))
            (should (= (length calls) 1))
            (let* ((call (car calls))
                   (data (code-review-forge-parse-json-pages (nth 3 call))))
              (should (equal (car call) "glab"))
              (should (equal (nth 2 call) "/repo"))
              (should (equal (car (last (nth 1 call)))
                             "projects/:fullpath/merge_requests/7/discussions"))
              (should (equal (alist-get 'body data) body))
              (should-not (assq 'old_line (alist-get 'position data)))
              (should (= (alist-get 'new_line (alist-get 'position data)) 3))))
          (setq calls nil)
          (let ((buf (code-review-comment--create-buffer spec)))
            (with-current-buffer buf
              (insert "will not be sent")
              (code-review-comment-cancel))
            (should-not (buffer-live-p buf))
            (should (null calls))))
      (code-review-test--kill-comment-buffers))))

(ert-deftest code-review-test-comment-commands-use-diff-line ()
  (code-review-test--kill-comment-buffers)
  (unwind-protect
      (save-window-excursion
        (code-review-test--with-washed-buffer
         code-review-test--sample-diff
         (lambda ()
           (let ((review (current-buffer)))
             (cl-labels ((back () (set-buffer review))
                         (drop (buf)
                           (when (buffer-live-p buf)
                             (with-current-buffer buf
                               (code-review-comment-cancel)))
                           (back)))
               (dolist (cmd '(code-review-comment-new
                              code-review-comment-reply
                              code-review-comment-toggle-resolve
                              code-review-comment-inspect))
                 (should (commandp cmd))
                 (should-not (where-is-internal cmd code-review-mode-map)))
               (setq code-review--mr (code-review-mr--create :id 7 :provider 'gitlab))
               (goto-char (point-min))
               (re-search-forward "^\\+line2b")
               (should-error (code-review-comment-new) :type 'user-error)
               (back)
               (setq code-review--mr (code-review-test--sample-mr))
               (goto-char (point-min))
               (let ((buf (code-review-comment-new)))
                 (with-current-buffer buf
                   (should (eq (plist-get code-review-comment--spec :action) 'general)))
                 (drop buf))
               (goto-char (point-min))
               (re-search-forward "^\\+line2b")
               (let* ((buf (code-review-comment-new))
                      (pos (with-current-buffer buf
                             (plist-get code-review-comment--spec :position))))
                 (should (null (plist-get pos :old-line)))
                 (should (= (plist-get pos :new-line) 3))
                 (should (equal (plist-get pos :old-path) "alpha.txt"))
                 (should (equal (plist-get pos :new-path) "alpha.txt"))
                 (drop buf))
               (goto-char (point-min))
               (re-search-forward "^-line2$")
               (let* ((buf (code-review-comment-new))
                      (pos (with-current-buffer buf
                             (plist-get code-review-comment--spec :position))))
                 (should (= (plist-get pos :old-line) 2))
                 (should (null (plist-get pos :new-line)))
                 (drop buf))
               (goto-char (point-min))
               (re-search-forward "^ foo$")
               (let* ((buf (code-review-comment-new))
                      (pos (with-current-buffer buf
                             (plist-get code-review-comment--spec :position))))
                 (should (equal (plist-get pos :new-path) "beta.txt"))
                 (should (= (plist-get pos :old-line) 1))
                 (should (= (plist-get pos :new-line) 1))
                 (drop buf))
               (setq code-review--threads (code-review-test--sample-threads))
               (code-review--rerender-from-cache)
               (goto-char (point-min))
               (re-search-forward "General MR note")
               (let ((err (should-error (code-review-comment-toggle-resolve)
                                        :type 'user-error)))
                 (should (string-search "cannot be resolved"
                                        (error-message-string err))))
               (back)
               (goto-char (point-min))
               (re-search-forward "Check line2b")
               (let ((buf (code-review-comment-reply)))
                 (with-current-buffer buf
                   (should (eq (plist-get code-review-comment--spec :action) 'reply))
                   (should (equal (code-review-thread-id
                                   (plist-get code-review-comment--spec :thread))
                                  "t-add"))
                   (should (string-search
                            "@bob"
                            (plist-get code-review-comment--spec :header))))
                 (drop buf))
               (goto-char (point-min))
               (re-search-forward "Check line2b")
               (let ((view (code-review-comment-inspect)))
                 (with-current-buffer view
                   (should buffer-read-only)
                   (should (eq major-mode 'code-review-comment-view-mode))
                   (let ((text (buffer-substring-no-properties (point-min) (point-max))))
                     (should (string-search "Check line2b edge case" text))
                     (should (string-search "Good catch, fixed!" text))
                     (should (string-search "alpha.txt:3" text)))))
               (back)
               (goto-char (point-min))
               (re-search-forward "Check line2b")
               (let (calls)
                 (cl-letf (((symbol-function 'code-review-forge-run-async)
                            (lambda (program args callback &optional directory input)
                              (push (list program args directory input) calls)
                              (funcall callback "[]" nil)
                              nil)))
                   (code-review-comment-toggle-resolve)
                   (setq calls (nreverse calls))
                   (should (>= (length calls) 1))
                   (should (equal (nth 2 (nth 1 (car calls))) "PUT"))
                   (should (equal (car (last (nth 1 (car calls))))
                                  "projects/:fullpath/merge_requests/7/discussions/t-add"))
                   (should (eq (alist-get 'resolved
                                          (code-review-forge-parse-json-pages
                                           (nth 3 (car calls))))
                               t)))))))))
    (code-review-test--kill-comment-buffers)))

(provide 'code-review-mode-tests)
;;; code-review-mode-tests.el ends here
