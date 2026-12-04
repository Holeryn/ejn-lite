;;; ejn-lite.el --- Edit Jupyter notebooks with clickable cells  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: ejn-lite contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, languages
;; URL: https://example.invalid/ejn-lite

;; This file is not part of GNU Emacs.

;;; Commentary:

;; ejn-lite shows a Jupyter notebook (.ipynb) as a list of cells, VS
;; Code style: each cell has a header with buttons, an editable input
;; and its saved outputs below; a [+ Code] [+ Markdown] bar sits between
;; cells.  `C-x C-s' writes back a valid notebook formatted exactly like
;; Jupyter does, keeping every field ejn-lite does not understand.
;;
;; Opening a .ipynb file enables `ejn-lite-mode' automatically.
;;
;; Key bindings (buttons do the same things):
;;
;;   C-c C-c      run the cell (starts the kernel if needed)
;;   C-c C-v      run the cell and go to the next one (also S-<return>)
;;   C-c C-r      run all cells
;;   C-c C-z      interrupt the kernel
;;   C-c C-x C-r  restart the kernel
;;   C-c C-a      insert a code cell above
;;   C-c C-b      insert a code cell below
;;   C-c C-k      delete the cell
;;   C-c C-t      switch the cell between code and markdown
;;   M-<up>       move the cell up
;;   M-<down>     move the cell down
;;   C-c C-n      next cell
;;   C-c C-p      previous cell
;;   TAB          indent in a cell; elsewhere jump to the next button
;;
;; Files:
;;   ejn-lite-nb.el   the data model and .ipynb reading/writing
;;   ejn-lite-ui.el   drawing the notebook in a buffer
;;   ejn-lite-kernel.el  running cells in a Jupyter kernel
;;   ejn-lite-kernel.py  helper script that talks to the kernel
;;   ejn-lite.el      this file: the major mode and its commands
;;
;; Known limits of this version: structural commands (insert, delete,
;; move, change type) redraw the buffer and clear the undo history;
;; auto-save is off in notebook buffers, because the buffer text is the
;; rendered view, not JSON.

;;; Code:

(require 'cl-lib)
(require 'ejn-lite-nb)
(require 'ejn-lite-ui)
(require 'ejn-lite-kernel)

(defcustom ejn-lite-confirm-delete t
  "If non-nil, ask before deleting a cell that is not empty."
  :type 'boolean
  :group 'ejn-lite)

(defvar-local ejn-lite--rendered nil
  "Non-nil when the buffer shows the rendered notebook, not raw JSON.")

;;;; Structural edits

(defun ejn-lite--notebook ()
  "Return the notebook of the current buffer, or signal an error."
  (or ejn-lite--notebook (user-error "Not an ejn-lite notebook buffer")))

(defun ejn-lite--cell (cell)
  "Return CELL, or the cell at point when CELL is nil."
  (or cell (ejn-lite-ui-cell-at-point) (user-error "No cell here")))

(defun ejn-lite--restructure (thunk)
  "Apply a structural change to the notebook and redraw the buffer.
First the text typed in the buffer is copied into the model, then THUNK
is called with no arguments to change the model.  THUNK returns the cell
to put point in, or (CELL . OFFSET) to also keep point's offset inside
the cell.  The undo history is cleared: undoing text edits made before
the redraw would apply them to positions that no longer exist."
  (let ((nb (ejn-lite--notebook)))
    (ejn-lite-ui-sync nb)
    (let* ((focus (funcall thunk))
           (cell (if (consp focus) (car focus) focus))
           (offset (if (consp focus) (cdr focus) 0)))
      (ejn-lite-ui-render nb)
      (unless (eq buffer-undo-list t) (setq buffer-undo-list nil))
      (set-buffer-modified-p t)
      (ejn-lite-ui-goto-cell cell offset))))

(defun ejn-lite-add-cell (ref type)
  "Insert a new cell of TYPE after the cell REF (nil: at the top).
This is what the [+ Code] and [+ Markdown] buttons call."
  (ejn-lite--restructure
   (lambda () (ejn-lite-nb-insert-cell-after (ejn-lite--notebook) ref type))))

(defun ejn-lite-insert-cell-above (&optional type)
  "Insert a new cell above the current one.
With a prefix argument, or TYPE `markdown', insert a markdown cell."
  (interactive (list (if current-prefix-arg 'markdown 'code)))
  (let* ((nb (ejn-lite--notebook))
         (cell (ejn-lite-ui-cell-at-point))
         (index (if cell (ejn-lite-nb-cell-index nb cell) 0)))
    (ejn-lite--restructure
     (lambda () (ejn-lite-nb-insert-cell nb index (or type 'code))))))

(defun ejn-lite-insert-cell-below (&optional type)
  "Insert a new cell below the current one.
With a prefix argument, or TYPE `markdown', insert a markdown cell."
  (interactive (list (if current-prefix-arg 'markdown 'code)))
  (ejn-lite-add-cell (ejn-lite-ui-cell-at-point) (or type 'code)))

(defun ejn-lite-delete-cell (&optional cell)
  "Delete CELL, by default the cell at point.
Asks for confirmation if the cell is not empty and
`ejn-lite-confirm-delete' is non-nil."
  (interactive)
  (let* ((nb (ejn-lite--notebook))
         (cell (ejn-lite--cell cell)))
    (ejn-lite-ui-sync nb)
    (when (or (not ejn-lite-confirm-delete)
              (string-blank-p (ejn-lite-cell-source cell))
              (y-or-n-p "Delete this cell? "))
      (ejn-lite--restructure
       (lambda ()
         (let* ((cells (ejn-lite-notebook-cells nb))
                (i (ejn-lite-nb-cell-index nb cell))
                (focus (or (nth (1+ i) cells) (and (> i 0) (nth (1- i) cells)))))
           (ejn-lite-nb-delete-cell nb cell)
           focus))))))

(defun ejn-lite--move (cell delta)
  "Move CELL (default: the cell at point) by DELTA positions."
  (let* ((nb (ejn-lite--notebook))
         (cell (ejn-lite--cell cell))
         (offset (ejn-lite-ui-point-offset cell)))
    (if (not (ejn-lite-nb-move-cell nb cell delta))
        (message "Cell is already at the %s" (if (< delta 0) "top" "bottom"))
      ;; The model has already changed: redraw only.
      (ejn-lite--restructure (lambda () (cons cell offset))))))

(defun ejn-lite-move-cell-up (&optional cell)
  "Move CELL, by default the cell at point, one position up."
  (interactive)
  (ejn-lite--move cell -1))

(defun ejn-lite-move-cell-down (&optional cell)
  "Move CELL, by default the cell at point, one position down."
  (interactive)
  (ejn-lite--move cell 1))

(defun ejn-lite-toggle-cell-type (&optional cell)
  "Switch CELL, by default the cell at point, between code and markdown.
Turning a code cell into markdown discards its outputs."
  (interactive)
  (let* ((cell (ejn-lite--cell cell))
         (offset (ejn-lite-ui-point-offset cell)))
    (ejn-lite--restructure
     (lambda ()
       (ejn-lite-nb-toggle-cell-type cell)
       (cons cell offset)))))

;;;; Navigation

(defun ejn-lite--goto-relative (delta)
  "Move point to the cell DELTA positions away from the current one."
  (let* ((nb (ejn-lite--notebook))
         (cells (ejn-lite-notebook-cells nb))
         (cell (ejn-lite-ui-cell-at-point))
         (i (if cell (ejn-lite-nb-cell-index nb cell) -1))
         (target (nth (+ i delta) cells)))
    (if (and target (>= (+ i delta) 0))
        (ejn-lite-ui-goto-cell target)
      (message "No %s cell" (if (< delta 0) "previous" "next")))))

(defun ejn-lite-next-cell ()
  "Move point to the start of the next cell."
  (interactive)
  (ejn-lite--goto-relative 1))

(defun ejn-lite-previous-cell ()
  "Move point to the start of the previous cell."
  (interactive)
  (ejn-lite--goto-relative -1))

(defun ejn-lite-tab ()
  "Indent inside a cell input; elsewhere jump to the next button."
  (interactive)
  (if (ejn-lite-ui-in-input-p)
      (indent-for-tab-command)
    (forward-button 1 t)))

;;;; Saving, reverting, leaving the mode

(defun ejn-lite--write-contents ()
  "Write the notebook to its file as JSON.
Installed in `write-contents-functions': returning t tells `save-buffer'
the file is already written, so the rendered text is never saved."
  (let ((nb (ejn-lite--notebook)))
    (ejn-lite-ui-sync nb)
    (backup-buffer)
    (ejn-lite-nb-write-file nb buffer-file-name)
    (set-buffer-modified-p nil)
    (set-visited-file-modtime)
    t))

(defun ejn-lite--revert (&rest args)
  "Reload the notebook from its file; ARGS go to `revert-buffer--default'."
  ;; The buffer is full of read-only text that the default revert
  ;; needs to replace.
  (setq ejn-lite--rendered nil)
  (let ((inhibit-read-only t))
    (apply #'revert-buffer--default args))
  ;; With PRESERVE-MODES (auto-revert) the mode is not restarted, so
  ;; the buffer still holds raw JSON: render it again.
  (unless ejn-lite--rendered
    (ejn-lite-mode)))

(defun ejn-lite--restore-json ()
  "Put the notebook JSON back in the buffer when leaving `ejn-lite-mode'.
So that \\[js-json-mode] or \\[fundamental-mode] show the real file."
  (when (and ejn-lite--rendered ejn-lite--notebook)
    (ejn-lite-kernel-shutdown)
    (ejn-lite-ui-sync ejn-lite--notebook)
    (let ((inhibit-read-only t)
          (inhibit-modification-hooks t)
          (modified (buffer-modified-p)))
      (remove-overlays (point-min) (point-max) 'ejn-lite t)
      (erase-buffer)
      (insert (ejn-lite-nb-serialize ejn-lite--notebook))
      (goto-char (point-min))
      (set-buffer-modified-p modified)
      (setq ejn-lite--rendered nil))))

(defun ejn-lite--empty-notebook ()
  "Return a new notebook with one empty code cell."
  (let ((nb (ejn-lite-notebook-create
             :metadata '((kernelspec (display_name . "Python 3")
                                     (language . "python")
                                     (name . "python3"))
                         (language_info (name . "python"))))))
    (ejn-lite-nb-insert-cell nb 0 'code)
    nb))

(defun ejn-lite--header-line ()
  "Return the text of the header line."
  (let* ((nb ejn-lite--notebook)
         (kernel (alist-get 'display_name
                            (alist-get 'kernelspec (ejn-lite-notebook-metadata nb)))))
    (format " ejn-lite  ·  %s  ·  %d cells"
            (or kernel "no kernel")
            (length (ejn-lite-notebook-cells nb)))))

;;;; The mode

(defvar-keymap ejn-lite-mode-map
  :doc "Keymap for `ejn-lite-mode'."
  "C-c C-c" #'ejn-lite-run-cell
  "C-c C-v" #'ejn-lite-run-cell-and-advance
  "S-<return>" #'ejn-lite-run-cell-and-advance
  "C-c C-r" #'ejn-lite-run-all
  "C-c C-z" #'ejn-lite-interrupt
  "C-c C-x C-r" #'ejn-lite-restart
  "C-c C-a" #'ejn-lite-insert-cell-above
  "C-c C-b" #'ejn-lite-insert-cell-below
  "C-c C-k" #'ejn-lite-delete-cell
  "C-c C-t" #'ejn-lite-toggle-cell-type
  "M-<up>" #'ejn-lite-move-cell-up
  "M-<down>" #'ejn-lite-move-cell-down
  "C-c C-n" #'ejn-lite-next-cell
  "C-c C-p" #'ejn-lite-previous-cell
  "TAB" #'ejn-lite-tab
  "<backtab>" #'backward-button)

;;;###autoload
(define-derived-mode ejn-lite-mode fundamental-mode "EJN"
  "Major mode to edit a Jupyter notebook as clickable cells.
The buffer must contain the JSON of an nbformat 4 notebook (or be
empty, for a new notebook); it is replaced by the rendered cells.

\\{ejn-lite-mode-map}"
  ;; Parse before touching the buffer, so a bad file is left intact.
  (let* ((json (buffer-substring-no-properties (point-min) (point-max)))
         (nb (if (string-blank-p json)
                 (ejn-lite--empty-notebook)
               (ejn-lite-nb-parse-string json)))
         (modified (buffer-modified-p)))
    ;; font-lock would erase the faces we put on cells: neutralize it.
    (setq-local font-lock-fontify-region-function #'ignore)
    (setq-local font-lock-unfontify-region-function #'ignore)
    (setq-local buffer-file-coding-system 'utf-8-unix)
    ;; Auto-save would write the rendered view, not JSON.
    (setq-local buffer-auto-save-file-name nil)
    (setq-local revert-buffer-function #'ejn-lite--revert)
    (setq-local header-line-format '(:eval (ejn-lite--header-line)))
    (setq-local mode-line-process '(:eval (ejn-lite-kernel-mode-line)))
    (add-hook 'kill-buffer-hook #'ejn-lite-kernel-shutdown nil t)
    (add-hook 'write-contents-functions #'ejn-lite--write-contents nil t)
    (add-hook 'after-change-functions #'ejn-lite-ui--after-change nil t)
    (add-hook 'change-major-mode-hook #'ejn-lite--restore-json nil t)
    (ejn-lite-ui-render nb)
    (setq ejn-lite--rendered t)
    (unless (eq buffer-undo-list t) (setq buffer-undo-list nil))
    (set-buffer-modified-p (and modified (not (string-blank-p json))))
    (ejn-lite-ui-goto-cell (car (ejn-lite-notebook-cells nb)))))

;;;###autoload
(defun ejn-lite-auto-mode ()
  "Enable `ejn-lite-mode', or show raw JSON if the file is not a notebook.
Used in `auto-mode-alist' for .ipynb files."
  (condition-case err
      (ejn-lite-mode)
    (error
     ;; A warning, not a message: it stays visible in *Warnings*.
     (display-warning 'ejn-lite
                      (format "Cannot show %s as a notebook, showing JSON: %s"
                              (buffer-name) (error-message-string err)))
     (if (fboundp 'js-json-mode) (js-json-mode) (js-mode)))))

;;;###autoload
(defun ejn-lite-open (file)
  "Open the Jupyter notebook FILE in `ejn-lite-mode'."
  (interactive
   (list (read-file-name "Notebook: " nil nil nil nil
                         (lambda (f) (or (file-directory-p f)
                                         (string-suffix-p ".ipynb" f))))))
  (with-current-buffer (find-file file)
    (unless (derived-mode-p 'ejn-lite-mode)
      (ejn-lite-mode))))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.ipynb\\'" . ejn-lite-auto-mode))

(provide 'ejn-lite)
;;; ejn-lite.el ends here
