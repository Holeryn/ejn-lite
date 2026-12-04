;;; ejn-lite-kernel.el --- Run notebook cells in a Jupyter kernel  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: ejn-lite contributors
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, languages
;; URL: https://example.invalid/ejn-lite

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Each notebook buffer can own one kernel.  Emacs does not speak the
;; Jupyter protocol (ZeroMQ) itself: it starts the helper script
;; ejn-lite-kernel.py, which drives the kernel through the jupyter_client
;; Python package, and exchanges one JSON object per line with it over
;; the process's stdin/stdout.  The protocol is documented at the top of
;; the script.
;;
;; Everything is asynchronous: `ejn-lite-run-cell' only sends a request
;; and returns.  The process filter receives the events later, while
;; you keep editing, and updates the cell's outputs and header in place
;; (see "Partial redraws" in ejn-lite-ui.el).
;;
;; Requirements: a Python with `jupyter_client' and `ipykernel':
;;
;;   pip install jupyter_client ipykernel

;;; Code:

(require 'cl-lib)
(require 'ejn-lite-nb)
(require 'ejn-lite-ui)

(defcustom ejn-lite-python-command "python3"
  "Python interpreter used to run ejn-lite-kernel.py.
It must have the `jupyter_client' and `ipykernel' packages installed.
The kernel uses the same Python unless the notebook's kernel spec says
otherwise."
  :type 'string
  :group 'ejn-lite)

(defcustom ejn-lite-kernel-name nil
  "Name of the Jupyter kernel to start, such as \"python3\".
If nil, use the kernel named in the notebook metadata, or \"python3\"."
  :type '(choice (const :tag "From the notebook" nil) string)
  :group 'ejn-lite)

(defconst ejn-lite-kernel--helper
  (expand-file-name "ejn-lite-kernel.py"
                    (file-name-directory (or load-file-name buffer-file-name)))
  "Absolute file name of the helper script.")

;;;; Per-buffer state
;;
;; These variables are `permanent-local': reverting the buffer restarts
;; `ejn-lite-mode', which kills ordinary local variables, but the kernel
;; and its state should survive a revert.

(defvar-local ejn-lite-kernel--process nil
  "Process running ejn-lite-kernel.py for this notebook, or nil.")
(defvar-local ejn-lite-kernel--state nil
  "Kernel state as last reported: nil (no kernel), \"starting\",
\"idle\", \"busy\", \"restarting\" or \"dead\".")
(defvar-local ejn-lite-kernel--requests nil
  "Hash table: request id (a string) -> cell being run.")
(defvar-local ejn-lite-kernel--clear-on-next nil
  "Request ids that asked to clear their output at the next output.")
(defvar-local ejn-lite-kernel--counter 0
  "Last request id used.")

(dolist (var '(ejn-lite-kernel--process ejn-lite-kernel--state
               ejn-lite-kernel--requests ejn-lite-kernel--clear-on-next
               ejn-lite-kernel--counter))
  (put var 'permanent-local t))

;;;; Process management

(defun ejn-lite-kernel--name ()
  "Return the kernel name to start for the current notebook."
  (or ejn-lite-kernel-name
      (alist-get 'name (alist-get 'kernelspec
                                  (ejn-lite-notebook-metadata ejn-lite--notebook)))
      "python3"))

(defun ejn-lite-kernel--python ()
  "Return `ejn-lite-python-command', with ~ expanded if it is a path."
  (if (string-search "/" ejn-lite-python-command)
      (expand-file-name ejn-lite-python-command)
    ejn-lite-python-command))

(defun ejn-lite-kernel-live-p ()
  "Return non-nil if this buffer has a running helper process."
  (and ejn-lite-kernel--process (process-live-p ejn-lite-kernel--process)))

(defun ejn-lite-kernel-start ()
  "Start a kernel for the current notebook, unless one is running."
  (interactive)
  (unless ejn-lite--notebook (user-error "Not an ejn-lite notebook buffer"))
  (unless (ejn-lite-kernel-live-p)
    (let* ((buffer (current-buffer))
           (stderr (get-buffer-create
                    (format " *ejn-lite-kernel stderr: %s*" (buffer-name))))
           (proc (make-process
                  :name (format "ejn-lite-kernel<%s>" (buffer-name))
                  :command (list (ejn-lite-kernel--python) ejn-lite-kernel--helper
                                 "--kernel" (ejn-lite-kernel--name))
                  :connection-type 'pipe
                  :coding 'utf-8-unix
                  :noquery t
                  :stderr stderr
                  :filter #'ejn-lite-kernel--filter
                  :sentinel #'ejn-lite-kernel--sentinel)))
      (process-put proc 'ejn-lite-buffer buffer)
      (process-put proc 'ejn-lite-partial "")
      (process-put proc 'ejn-lite-stderr stderr)
      (setq ejn-lite-kernel--process proc
            ejn-lite-kernel--state "starting"
            ejn-lite-kernel--requests (make-hash-table :test #'equal)
            ejn-lite-kernel--clear-on-next nil)
      (force-mode-line-update))))

(defun ejn-lite-kernel--send (request)
  "Send REQUEST, an alist, to the helper as one JSON line."
  (ejn-lite-kernel-start)
  (process-send-string
   ejn-lite-kernel--process
   (concat (ejn-lite-kernel--json request) "\n")))

(defun ejn-lite-kernel--json (alist)
  "Return ALIST, a flat alist of symbols to strings, as compact JSON.
Written with our own string escaper, so it works without native JSON."
  (concat "{"
          (mapconcat (lambda (pair)
                       (concat (ejn-lite-nb--json-string (symbol-name (car pair)))
                               ":"
                               (ejn-lite-nb--json-string (cdr pair))))
                     alist ",")
          "}"))

(defun ejn-lite-kernel-shutdown ()
  "Stop the kernel of the current notebook.
The helper is asked to shut the kernel down cleanly; it exits by itself."
  (interactive)
  (when (ejn-lite-kernel-live-p)
    (let ((proc ejn-lite-kernel--process))
      (ignore-errors
        (process-send-string proc "{\"op\":\"shutdown\"}\n")
        (process-send-eof proc))))
  (ejn-lite-kernel--abort-all)
  (setq ejn-lite-kernel--process nil
        ejn-lite-kernel--state nil)
  (force-mode-line-update))

(defun ejn-lite-kernel--sentinel (proc _event)
  "Notice when the helper PROC exits."
  (unless (process-live-p proc)
    (let ((buffer (process-get proc 'ejn-lite-buffer)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (when (eq proc ejn-lite-kernel--process)
            (ejn-lite-kernel--abort-all)
            (setq ejn-lite-kernel--state "dead")
            (unless (zerop (process-exit-status proc))
              (message "ejn-lite: the kernel helper exited (status %d); see %s"
                       (process-exit-status proc)
                       (buffer-name (process-get proc 'ejn-lite-stderr))))
            (force-mode-line-update)))))))

;;;; Receiving events
;;
;; Output can arrive in arbitrary chunks: a chunk may hold half a line
;; or several lines.  The filter keeps the incomplete tail in a process
;; property and handles only complete lines.

(defun ejn-lite-kernel--filter (proc string)
  "Accumulate STRING from PROC and handle every complete line."
  (let ((buffer (process-get proc 'ejn-lite-buffer))
        (data (concat (process-get proc 'ejn-lite-partial) string))
        (start 0)
        pos)
    (while (setq pos (string-search "\n" data start))
      (let ((line (substring data start pos)))
        (setq start (1+ pos))
        (when (and (buffer-live-p buffer) (not (string-blank-p line)))
          (with-current-buffer buffer
            (condition-case err
                (ejn-lite-kernel--handle (ejn-lite-nb--parse-json line))
              (error (message "ejn-lite: bad kernel event: %s"
                              (error-message-string err))))))))
    (process-put proc 'ejn-lite-partial (substring data start))))

(defun ejn-lite-kernel--cell (id)
  "Return the cell running request ID, if it is still in the notebook."
  (let ((cell (and ejn-lite-kernel--requests
                   (gethash id ejn-lite-kernel--requests))))
    (and cell (memq cell (ejn-lite-notebook-cells ejn-lite--notebook)) cell)))

(defun ejn-lite-kernel--handle (event)
  "Apply one EVENT (parsed JSON alist) from the helper."
  (let* ((id (alist-get 'id event))
         (cell (and id (ejn-lite-kernel--cell id))))
    (pcase (alist-get 'type event)
      ("status"
       (setq ejn-lite-kernel--state (alist-get 'state event))
       (force-mode-line-update))
      ("running"
       (when cell
         (setf (ejn-lite-cell-state cell) 'running)
         (ejn-lite-ui-redraw-header cell)))
      ("clear_output"
       (when cell
         (if (eq (alist-get 'wait event) t)
             (push id ejn-lite-kernel--clear-on-next)
           (setf (ejn-lite-cell-outputs cell) nil)
           (ejn-lite-ui-redraw-outputs cell))))
      ("output"
       (when cell
         (when (member id ejn-lite-kernel--clear-on-next)
           (setq ejn-lite-kernel--clear-on-next
                 (delete id ejn-lite-kernel--clear-on-next))
           (setf (ejn-lite-cell-outputs cell) nil))
         (setf (ejn-lite-cell-outputs cell)
               (append (ejn-lite-cell-outputs cell)
                       (list (alist-get 'output event))))
         (ejn-lite-ui-redraw-outputs cell)))
      ("done"
       (when id (remhash id ejn-lite-kernel--requests))
       (when cell
         (setf (ejn-lite-cell-state cell) nil)
         (let ((count (alist-get 'execution_count event)))
           (setf (ejn-lite-cell-execution-count cell)
                 (if (integerp count) count :null)))
         (ejn-lite-ui-redraw-header cell)))
      ("fatal"
       (setq ejn-lite-kernel--state "dead")
       (display-warning 'ejn-lite (alist-get 'message event))
       (force-mode-line-update)))))

(defun ejn-lite-kernel--abort-all ()
  "Forget every running request and clear the run marks of their cells."
  (when ejn-lite-kernel--requests
    (maphash (lambda (_id cell)
               (when (and (ejn-lite-cell-state cell) ejn-lite--notebook
                          (memq cell (ejn-lite-notebook-cells ejn-lite--notebook)))
                 (setf (ejn-lite-cell-state cell) nil)
                 (ejn-lite-ui-redraw-header cell)))
             ejn-lite-kernel--requests)
    (clrhash ejn-lite-kernel--requests))
  (setq ejn-lite-kernel--clear-on-next nil))

;;;; Commands

(defun ejn-lite-kernel--execute (cell)
  "Queue CELL for execution in the kernel; return non-nil if queued."
  (when (eq (ejn-lite-cell-type cell) 'code)
    (ejn-lite-ui-sync ejn-lite--notebook)
    (ejn-lite-kernel-start)
    (let ((id (number-to-string (cl-incf ejn-lite-kernel--counter))))
      (puthash id cell ejn-lite-kernel--requests)
      (setf (ejn-lite-cell-outputs cell) nil
            (ejn-lite-cell-expanded cell) nil
            (ejn-lite-cell-state cell) 'queued)
      (ejn-lite-ui-redraw-outputs cell)
      (ejn-lite-ui-redraw-header cell)
      (ejn-lite-kernel--send `((op . "execute") (id . ,id)
                               (code . ,(ejn-lite-cell-source cell))))
      t)))

(defun ejn-lite-run-cell (&optional cell)
  "Run CELL, by default the cell at point, in the notebook's kernel.
The kernel is started if needed.  Markdown cells are ignored."
  (interactive)
  (let ((cell (or cell (ejn-lite-ui-cell-at-point)
                  (user-error "No cell here"))))
    (unless (ejn-lite-kernel--execute cell)
      (message "Only code cells can be run"))))

(defun ejn-lite-run-cell-and-advance ()
  "Run the cell at point and move to the next cell.
At the last cell, a new empty code cell is added, as in Jupyter."
  (interactive)
  (let* ((nb ejn-lite--notebook)
         (cell (or (ejn-lite-ui-cell-at-point) (user-error "No cell here")))
         (next (nth (1+ (ejn-lite-nb-cell-index nb cell))
                    (ejn-lite-notebook-cells nb))))
    (ejn-lite-kernel--execute cell)
    (if next
        (ejn-lite-ui-goto-cell next)
      (ejn-lite-add-cell cell 'code))))

(defun ejn-lite-run-all ()
  "Run every code cell of the notebook, from top to bottom."
  (interactive)
  (mapc #'ejn-lite-kernel--execute (ejn-lite-notebook-cells ejn-lite--notebook)))

(defun ejn-lite-interrupt ()
  "Interrupt the running cell; the queued cells are cancelled."
  (interactive)
  (if (ejn-lite-kernel-live-p)
      (ejn-lite-kernel--send '((op . "interrupt")))
    (message "No kernel is running")))

(defun ejn-lite-restart ()
  "Restart the kernel: all variables are lost, running cells cancelled."
  (interactive)
  (if (ejn-lite-kernel-live-p)
      (when (or (not (called-interactively-p 'any))
                (y-or-n-p "Restart the kernel? All variables will be lost. "))
        (ejn-lite-kernel--send '((op . "restart"))))
    (ejn-lite-kernel-start)))

;;;; Mode line

(defun ejn-lite-kernel-mode-line ()
  "Return the kernel indicator shown in the mode line."
  (let ((state ejn-lite-kernel--state))
    (if (null state)
        " [no kernel]"
      (concat " ["
              (propertize state 'face (pcase state
                                        ("idle" 'success)
                                        ("busy" 'warning)
                                        ("dead" 'error)
                                        (_ 'shadow)))
              "]"))))

(defun ejn-lite-kernel--shutdown-all ()
  "Shut down the kernels of all notebook buffers (when Emacs exits)."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (ejn-lite-kernel-live-p)
        (ejn-lite-kernel-shutdown)))))

(add-hook 'kill-emacs-hook #'ejn-lite-kernel--shutdown-all)

(declare-function ejn-lite-add-cell "ejn-lite" (ref type))

(provide 'ejn-lite-kernel)
;;; ejn-lite-kernel.el ends here
