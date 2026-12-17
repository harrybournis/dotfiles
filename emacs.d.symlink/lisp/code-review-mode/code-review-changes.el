;;; code-review-changes.el --- Directory tree of a code-review diff -*- lexical-binding: t; -*-

;;; Commentary:

;; A toggleable directory tree of the files already shown in a
;; `code-review-mode' buffer.  The tree reads that buffer, so a commit,
;; a commit range, and a merge request all use the same list.  Choosing
;; a file moves point to it in the review buffer.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'magit-section)
(require 'code-review-forge)

(defvar code-review--pinned-buffer-p)
(defvar code-review--source-buffer)
(defvar code-review--mr)
(defvar code-review--target)
(defvar code-review-pinned-badge)

(declare-function code-review--diff-file-sections "code-review-mode" ())
(declare-function code-review--section-seen-p "code-review-mode" (section))
(declare-function code-review--section-pinned-p "code-review-mode" (section))
(declare-function code-review--find-section-by-key "code-review-mode" (key))
(declare-function code-review--current-file-section "code-review-mode" ())
(declare-function code-review--format-badge "code-review-mode" (text face))

;;; Customization & Faces

(defcustom code-review-changes-window-width 32
  "Width in columns of the changes tree side window."
  :type 'integer
  :group 'code-review)

(defface code-review-changes-current
  '((t :inherit magit-section-highlight))
  "Face for the changes-tree file at point in the review buffer."
  :group 'code-review)

(defface code-review-changes-status
  '((t :inherit shadow))
  "Face for the status letter in the changes tree."
  :group 'code-review)

(defconst code-review-changes--status-letters
  '(("modified" . "M")
    ("new file" . "A")
    ("deleted" . "D")
    ("removed" . "D")
    ("renamed" . "R")
    ("copied" . "C")
    ("unmerged" . "U")
    ("changed" . "M")
    ("resolved" . "M")
    ("submodule" . "S")
    ("merged" . "M"))
  "Map a Magit file-heading status to a one-letter prefix.")

(defvar-local code-review--changes-tree-buffer nil
  "Changes tree buffer associated with this review buffer.")

(defvar-local code-review-changes--review-buffer nil
  "Review buffer this changes tree navigates.")

(defvar-local code-review-changes--current-path nil
  "File path currently highlighted in this changes tree.")

(defvar-local code-review-changes--current-overlay nil
  "Overlay highlighting `code-review-changes--current-path'.")

;;; Keymap & Major Mode

(defvar-keymap code-review-changes-mode-map
  :doc "Keymap for `code-review-changes-mode'."
  :parent magit-section-mode-map
  "RET" #'code-review-changes-visit
  "o" #'code-review-changes-visit-other
  "g" #'code-review-changes-refresh
  "q" #'code-review-toggle-changes-tree
  "T" #'code-review-toggle-changes-tree
  "<mouse-1>" #'code-review-changes-mouse)

(define-derived-mode code-review-changes-mode magit-section-mode "Review-Changes"
  "Major mode for the directory tree of a `code-review-mode' buffer."
  :interactive nil
  :group 'code-review
  (add-hook 'kill-buffer-hook #'code-review-changes--on-kill nil t))

;;; Building the tree

(defun code-review-changes--status-letter (heading)
  "Return the one-letter status at the start of file HEADING, or nil."
  (let ((status (string-trim (substring heading 0 (min 11 (length heading))))))
    (cdr (assoc status code-review-changes--status-letters))))

(defun code-review-changes--file-entries (review)
  "Return (PATH STATUS SEEN PINNED) for each file section in REVIEW."
  (with-current-buffer review
    (mapcar
     (lambda (sec)
       (list (oref sec value)
             (code-review-changes--status-letter
              (save-excursion
                (goto-char (oref sec start))
                (buffer-substring-no-properties (point) (pos-eol))))
             (and (code-review--section-seen-p sec) t)
             (and (code-review--section-pinned-p sec) t)))
     (code-review--diff-file-sections))))

(defun code-review-changes--build (entries)
  "Group ENTRIES of (PATH STATUS SEEN PINNED) into a sorted directory tree.
Each node is (dir PATH NAME CHILDREN) or (file PATH NAME STATUS SEEN PINNED).
Directories come before files.  Siblings are alphabetical."
  (let ((table (make-hash-table :test #'equal)))
    (puthash "" (cons nil nil) table)
    (dolist (entry entries)
      (pcase-let ((`(,path ,status ,seen ,pinned) entry))
        (let ((parts (split-string path "/" t))
              (dir ""))
          (when parts
            (while (cdr parts)
              (let* ((name (pop parts))
                     (child (if (string-empty-p dir) name (concat dir "/" name)))
                     (slot (gethash dir table)))
                (unless (member child (car slot))
                  (setcar slot (cons child (car slot))))
                (unless (gethash child table)
                  (puthash child (cons nil nil) table))
                (setq dir child)))
            (let ((slot (gethash dir table)))
              (setcdr slot
                      (cons (list 'file path (car parts) status seen pinned)
                            (cdr slot))))))))
    (code-review-changes--compose table "")))

(defun code-review-changes--compose (table dir)
  "Return the sorted child nodes of DIR in TABLE."
  (let* ((slot (gethash dir table))
         (subdirs
          (mapcar
           (lambda (child)
             (list 'dir child (file-name-nondirectory child)
                   (code-review-changes--compose table child)))
           (car slot)))
         (files (cdr slot)))
    (append
     (sort subdirs (lambda (a b) (string< (nth 2 a) (nth 2 b))))
     (sort files (lambda (a b) (string< (nth 2 a) (nth 2 b)))))))

(defun code-review-changes--indent (depth)
  "Return the indentation string for a node at DEPTH."
  (make-string (* 2 depth) ?\s))

(defun code-review-changes--file-heading (depth name status seen pinned)
  "Format a file node heading at DEPTH for NAME."
  (let ((face (if seen 'code-review-seen-heading 'default)))
    (concat
     (propertize (code-review-changes--indent depth) 'face face)
     (if status
         (propertize (concat status " ")
                     'face (if seen
                               'code-review-seen-heading
                             'code-review-changes-status))
       "")
     (propertize name 'face face)
     (or (and pinned
              (code-review--format-badge
               code-review-pinned-badge 'code-review-pinned-badge))
         ""))))

(defun code-review-changes--insert-nodes (nodes depth)
  "Insert NODES at DEPTH."
  (dolist (node nodes)
    (pcase node
      (`(dir ,path ,name ,children)
       (magit-insert-section (code-review-changes-dir path)
         (magit-insert-heading
           (concat (code-review-changes--indent depth) name "/"))
         (code-review-changes--insert-nodes children (1+ depth))))
      (`(file ,path ,name ,status ,seen ,pinned)
       (magit-insert-section (code-review-changes-file path)
         (magit-insert-heading
           (code-review-changes--file-heading
            depth name status seen pinned)))))))

(defun code-review-changes--find (path type)
  "Return the section of TYPE whose value is PATH, or nil."
  (let (found)
    (when magit-root-section
      (magit-map-sections
       (lambda (sec)
         (when (and (not found)
                    (eq (oref sec type) type)
                    (equal (oref sec value) path))
           (setq found sec)))
       magit-root-section))
    found))

(defun code-review-changes--collapsed-paths ()
  "Return directory paths whose nodes are currently collapsed."
  (let (paths)
    (when magit-root-section
      (magit-map-sections
       (lambda (sec)
         (when (and (eq (oref sec type) 'code-review-changes-dir)
                    (oref sec hidden))
           (push (oref sec value) paths)))
       magit-root-section))
    paths))

(defun code-review-changes--point-location ()
  "Return (TYPE . PATH) for the file or directory at point, or nil."
  (when-let* ((sec (and magit-root-section (magit-current-section))))
    (when (memq (oref sec type)
                '(code-review-changes-file code-review-changes-dir))
      (cons (oref sec type) (oref sec value)))))

(defun code-review-changes--review-file ()
  "Return the file path at point in the review buffer, or nil."
  (when (buffer-live-p code-review-changes--review-buffer)
    (with-current-buffer code-review-changes--review-buffer
      (when-let* ((sec (code-review--current-file-section)))
        (oref sec value)))))

(defun code-review-changes--set-current (path)
  "Highlight the node for PATH.  PATH nil clears the highlight."
  (unless (and (equal path code-review-changes--current-path)
               (or (null path)
                   (and (overlayp code-review-changes--current-overlay)
                        (overlay-buffer code-review-changes--current-overlay))))
    (when (overlayp code-review-changes--current-overlay)
      (delete-overlay code-review-changes--current-overlay))
    (setq code-review-changes--current-overlay nil
          code-review-changes--current-path path)
    (when path
      (when-let* ((sec (code-review-changes--find
                        path 'code-review-changes-file)))
        (save-excursion
          (goto-char (oref sec start))
          (setq code-review-changes--current-overlay
                (make-overlay (point) (pos-eol)))
          (overlay-put code-review-changes--current-overlay
                       'face 'code-review-changes-current)
          (overlay-put code-review-changes--current-overlay 'priority 70))))))

(defun code-review-changes-refresh ()
  "Rebuild the changes tree from its review buffer.
Collapsed directories and the node at point are kept."
  (interactive)
  (unless (buffer-live-p code-review-changes--review-buffer)
    (user-error "Review buffer is gone"))
  (let ((inhibit-read-only t)
        (collapsed (code-review-changes--collapsed-paths))
        (location (code-review-changes--point-location)))
    (when (overlayp code-review-changes--current-overlay)
      (delete-overlay code-review-changes--current-overlay))
    (setq code-review-changes--current-overlay nil
          code-review-changes--current-path nil)
    (erase-buffer)
    (setq magit-root-section nil)
    (let ((entries (code-review-changes--file-entries
                    code-review-changes--review-buffer)))
      (magit-insert-section (code-review-changes)
        (let ((nodes (code-review-changes--build entries)))
          (if nodes
              (code-review-changes--insert-nodes nodes 0)
            (magit-insert-heading
              (propertize "No changes." 'face 'shadow))))))
    (if-let* ((loc location)
              (sec (code-review-changes--find (cdr loc) (car loc))))
        (goto-char (oref sec start))
      (goto-char (point-min)))
    (dolist (path collapsed)
      (when-let* ((sec (code-review-changes--find
                        path 'code-review-changes-dir)))
        (magit-section-hide sec)))
    (code-review-changes--set-current
     (code-review-changes--review-file))))

(defun code-review-changes--follow ()
  "Highlight the changes-tree node for the file at point."
  (when (and (not code-review--pinned-buffer-p)
             (buffer-live-p code-review--changes-tree-buffer))
    (let ((path (when-let* ((sec (code-review--current-file-section)))
                  (oref sec value)))
          (tree code-review--changes-tree-buffer))
      (with-current-buffer tree
        (code-review-changes--set-current path)))))

;;; Visiting

(defun code-review-changes--jump (path select)
  "Move the review window to the file PATH.
When SELECT is non-nil, select that window afterwards."
  (let ((review code-review-changes--review-buffer))
    (unless (buffer-live-p review)
      (user-error "Review buffer is gone"))
    (let ((win (or (get-buffer-window review t)
                   (display-buffer review))))
      (unless (window-live-p win)
        (user-error "No window for the review buffer"))
      (with-current-buffer review
        (let ((sec (code-review--find-section-by-key (cons 'file path))))
          (unless sec
            (user-error "%s is not in this diff" path))
          (goto-char (oref sec start))
          (if (code-review--section-seen-p sec)
              (magit-section-hide sec)
            (magit-section-show sec))
          (goto-char (oref sec start))))
      (set-window-point win (with-current-buffer review (point)))
      (set-window-start win (window-point win) t)
      (code-review-changes--set-current path)
      (when select
        (select-window win)))))

(defun code-review-changes-visit ()
  "Toggle a directory, or move the review window to the file at point.
Point stays in the tree."
  (interactive)
  (let ((section (magit-current-section)))
    (cond
     ((and section (eq (oref section type) 'code-review-changes-dir))
      (magit-section-toggle section))
     ((and section (eq (oref section type) 'code-review-changes-file))
      (code-review-changes--jump (oref section value) nil))
     (t (user-error "No file at point")))))

(defun code-review-changes-visit-other ()
  "Like `code-review-changes-visit', and select the review window for a file."
  (interactive)
  (let ((section (magit-current-section)))
    (cond
     ((and section (eq (oref section type) 'code-review-changes-dir))
      (magit-section-toggle section))
     ((and section (eq (oref section type) 'code-review-changes-file))
      (code-review-changes--jump (oref section value) t))
     (t (user-error "No file at point")))))

(defun code-review-changes-mouse (event)
  "Visit the node clicked by EVENT."
  (interactive "e")
  (mouse-set-point event)
  (code-review-changes-visit))

;;; Window

(defun code-review-changes--current-review ()
  "Return the review buffer the current command should change, or nil."
  (cond
   ((derived-mode-p 'code-review-changes-mode)
    code-review-changes--review-buffer)
   ((and (derived-mode-p 'code-review-mode) code-review--pinned-buffer-p)
    code-review--source-buffer)
   ((derived-mode-p 'code-review-mode)
    (current-buffer))))

(defun code-review-changes--buffer-name (review)
  "Return the buffer name for REVIEW's changes tree."
  (with-current-buffer review
    (format "*code-review-changes: %s*"
            (or (and code-review--mr (code-review-mr-label code-review--mr))
                code-review--target
                (buffer-name review)))))

(defun code-review-changes--ensure (review)
  "Return REVIEW's changes tree buffer, creating it if needed."
  (let ((buf (buffer-local-value 'code-review--changes-tree-buffer review)))
    (unless (buffer-live-p buf)
      (setq buf (generate-new-buffer (code-review-changes--buffer-name review)))
      (with-current-buffer buf
        (code-review-changes-mode)
        (setq default-directory
              (buffer-local-value 'default-directory review))
        (setq code-review-changes--review-buffer review))
      (with-current-buffer review
        (setq code-review--changes-tree-buffer buf)
        (add-hook 'post-command-hook #'code-review-changes--follow nil t)
        (add-hook 'magit-refresh-buffer-hook #'code-review-changes--follow nil t)))
    buf))

(defun code-review-changes--tree-window ()
  "Return a window on this frame showing a changes tree, or nil."
  (cl-find-if
   (lambda (win)
     (with-current-buffer (window-buffer win)
       (derived-mode-p 'code-review-changes-mode)))
   (window-list (selected-frame) 'nomini)))

(defun code-review-changes--visible-p (review)
  "Return non-nil when REVIEW's changes tree is showing."
  (let ((buf (buffer-local-value 'code-review--changes-tree-buffer review)))
    (and (buffer-live-p buf) (get-buffer-window buf t))))

(defun code-review-changes--show (review)
  "Display REVIEW's changes tree in a left side window.
Return that window."
  (let ((buf (code-review-changes--ensure review)))
    (with-current-buffer buf
      (setq code-review-changes--review-buffer review)
      (code-review-changes-refresh))
    (or (let ((win (code-review-changes--tree-window)))
          (when (window-live-p win)
            (set-window-dedicated-p win nil)
            (set-window-buffer win buf)
            (set-window-dedicated-p win t)
            win))
        (display-buffer
         buf
         `((display-buffer-in-side-window)
           (side . left)
           (slot . 0)
           (window-width . ,code-review-changes-window-width)
           (dedicated . t)
           (preserve-size . (t . nil))
           (window-parameters . ((no-delete-other-windows . t))))))))

(defun code-review-changes--hide (review)
  "Stop showing REVIEW's changes tree."
  (let ((buf (buffer-local-value 'code-review--changes-tree-buffer review)))
    (when (buffer-live-p buf)
      (dolist (win (get-buffer-window-list buf nil t))
        (cond
         ((window-parent win)
          (delete-window win))
         ((buffer-live-p review)
          (set-window-buffer win review)))))))

(defun code-review-changes--kill (review)
  "Delete REVIEW's changes tree window and kill its buffer."
  (when (buffer-live-p review)
    (let ((buf (buffer-local-value 'code-review--changes-tree-buffer review)))
      (when (buffer-live-p buf)
        (dolist (win (get-buffer-window-list buf nil t))
          (when (and (window-live-p win) (window-parent win))
            (delete-window win)))
        (kill-buffer buf)))))

(defun code-review-changes--on-kill ()
  "Detach this tree from its review buffer."
  (let ((review code-review-changes--review-buffer)
        (tree (current-buffer)))
    (when (buffer-live-p review)
      (with-current-buffer review
        (remove-hook 'post-command-hook #'code-review-changes--follow t)
        (remove-hook 'magit-refresh-buffer-hook #'code-review-changes--follow t)
        (when (eq code-review--changes-tree-buffer tree)
          (setq code-review--changes-tree-buffer nil))))))

(defun code-review-changes--refresh-live ()
  "Refresh the current review buffer's changes tree when it exists."
  (when (buffer-live-p code-review--changes-tree-buffer)
    (with-current-buffer code-review--changes-tree-buffer
      (code-review-changes-refresh))))

(defun code-review-toggle-changes-tree ()
  "Show or hide the changes tree for the current review.
The tree lists the files in that diff.  It opens in a side window on
the left.  From a pinned companion buffer, this uses the source review."
  (interactive)
  (let ((review (code-review-changes--current-review)))
    (unless (buffer-live-p review)
      (user-error "No code review buffer"))
    (if (code-review-changes--visible-p review)
        (code-review-changes--hide review)
      (when-let* ((win (code-review-changes--show review)))
        (select-window win)))))

;;; Evil

(defun code-review-changes--setup-evil ()
  "Configure Evil keys for `code-review-changes-mode'."
  (when (fboundp 'evil-set-initial-state)
    (let ((state (if (boundp 'evil-collection-magit-state)
                     evil-collection-magit-state
                   'normal)))
      (evil-set-initial-state 'code-review-changes-mode state)))
  (when (fboundp 'evil-define-key*)
    (evil-define-key* '(normal motion visual) code-review-changes-mode-map
      "T" #'code-review-toggle-changes-tree
      "q" #'code-review-toggle-changes-tree
      (kbd "RET") #'code-review-changes-visit
      "o" #'code-review-changes-visit-other
      "j" #'magit-section-forward
      "k" #'magit-section-backward
      (kbd "<mouse-1>") #'code-review-changes-mouse)))

(with-eval-after-load 'evil
  (code-review-changes--setup-evil))

(provide 'code-review-changes)
;;; code-review-changes.el ends here
