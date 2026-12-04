;;; ejn-lite-kernel-test.el --- Kernel tests for ejn-lite  -*- lexical-binding: t; -*-

;;; Commentary:

;; These tests start real Jupyter kernels, so they need a Python with
;; jupyter_client and ipykernel; otherwise they are skipped.  Run with:
;;
;;   emacs --batch -L . -l test/ejn-lite-kernel-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ejn-lite)

(defun ejn-lite-ktest--jupyter-available-p ()
  "Return non-nil if the configured Python can import jupyter_client."
  (eq 0 (call-process ejn-lite-python-command nil nil nil
                      "-c" "import jupyter_client, ipykernel")))

(defun ejn-lite-ktest--wait (pred &optional timeout)
  "Process events until PRED returns non-nil, at most TIMEOUT seconds."
  (let ((deadline (+ (float-time) (or timeout 60))))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (should (funcall pred))))

(defun ejn-lite-ktest--notebook-json (sources)
  "Return the JSON of a notebook with one code cell per string in SOURCES."
  (let ((nb (ejn-lite-notebook-create
             :metadata '((kernelspec (name . "python3"))))))
    (dolist (source (reverse sources))
      (ejn-lite-nb-insert-cell nb 0 'code source))
    (ejn-lite-nb-serialize nb)))

(defmacro ejn-lite-ktest-with-notebook (spec &rest body)
  "Open a notebook made of code cells and run BODY in its buffer.
SPEC is (FILE-VAR SOURCES).  The buffer and its kernel are killed after."
  (declare (indent 1))
  (let ((file (car spec)) (sources (cadr spec)))
    `(progn
       (unless (ejn-lite-ktest--jupyter-available-p)
         (ert-skip "jupyter_client/ipykernel not installed"))
       (let* ((dir (make-temp-file "ejn-lite-ktest" t))
              (,file (expand-file-name "k.ipynb" dir))
              (make-backup-files nil))
         (with-temp-file ,file (insert (ejn-lite-ktest--notebook-json ,sources)))
         (let ((buffer (find-file-noselect ,file)))
           (unwind-protect
               (with-current-buffer buffer ,@body)
             (let ((proc (buffer-local-value 'ejn-lite-kernel--process buffer)))
               (with-current-buffer buffer (set-buffer-modified-p nil))
               (kill-buffer buffer)
               (when proc
                 (ejn-lite-ktest--wait (lambda () (not (process-live-p proc))) 20)))
             (delete-directory dir t)))))))

(defun ejn-lite-ktest--cell (n)
  (nth n (ejn-lite-notebook-cells ejn-lite--notebook)))

(defun ejn-lite-ktest--idle-p ()
  "Non-nil when nothing is queued or running."
  (and ejn-lite-kernel--requests
       (zerop (hash-table-count ejn-lite-kernel--requests))
       (equal ejn-lite-kernel--state "idle")))

(defun ejn-lite-ktest--output-types (cell)
  (mapcar (lambda (o) (alist-get 'output_type o)) (ejn-lite-cell-outputs cell)))

;;;; Pure test: the undo position shifter

(ert-deftest ejn-lite-ktest-shift-undo ()
  (with-temp-buffer
    (setq buffer-undo-list
          (list nil 50 '(10 . 20) '(60 . 70) '("abc" . 80) '("x" . -90)
                '(nil face bold 55 . 65) '(t . 0) 5))
    (ejn-lite-ui--shift-undo 50 7)
    (should (equal buffer-undo-list
                   (list nil 57 '(10 . 20) '(67 . 77) '("abc" . 87) '("x" . -97)
                         '(nil face bold 62 . 72) '(t . 0) 5)))))

;;;; Kernel tests

(ert-deftest ejn-lite-ktest-run-cell ()
  (ejn-lite-ktest-with-notebook (file '("print('ciao')\n6 * 7"))
    (ejn-lite-run-cell (ejn-lite-ktest--cell 0))
    ;; Queued: the header shows [*] at once.
    (should (string-search "[Code] [*]" (buffer-string)))
    (ejn-lite-ktest--wait #'ejn-lite-ktest--idle-p)
    (let ((cell (ejn-lite-ktest--cell 0)))
      (should (eql (ejn-lite-cell-execution-count cell) 1))
      (should (equal (ejn-lite-ktest--output-types cell) '("stream" "execute_result")))
      (should (null (ejn-lite-cell-state cell))))
    (should (string-search "[Code] [1]" (buffer-string)))
    (should (string-search "ciao\nOut[1]: 42" (buffer-string)))
    (should (string-match-p "idle" (ejn-lite-kernel-mode-line)))
    ;; Saved like Jupyter saves it.
    (save-buffer)
    (let ((text (with-temp-buffer (insert-file-contents file) (buffer-string))))
      (should (string-search "\"execution_count\": 1," text))
      (should (string-search "\"text\": [\n      \"ciao\\n\"\n     ]" text))
      (should (string-search "\"text/plain\": [\n       \"42\"\n      ]" text)))))

(ert-deftest ejn-lite-ktest-run-all-stops-at-error ()
  (ejn-lite-ktest-with-notebook (file '("a = 1" "1 / 0" "a + 1"))
    (ejn-lite-run-all)
    (ejn-lite-ktest--wait #'ejn-lite-ktest--idle-p)
    (should (eql (ejn-lite-cell-execution-count (ejn-lite-ktest--cell 0)) 1))
    (should (eql (ejn-lite-cell-execution-count (ejn-lite-ktest--cell 1)) 2))
    (should (equal (ejn-lite-ktest--output-types (ejn-lite-ktest--cell 1)) '("error")))
    ;; Cancelled after the error, like Jupyter does.
    (should (eq (ejn-lite-cell-execution-count (ejn-lite-ktest--cell 2)) :null))
    (should (null (ejn-lite-cell-outputs (ejn-lite-ktest--cell 2))))
    (should (string-search "ZeroDivisionError" (buffer-string)))
    (should-not (string-search "\e[" (buffer-string)))))

(ert-deftest ejn-lite-ktest-interrupt ()
  (ejn-lite-ktest-with-notebook (file '("import time\ntime.sleep(60)"))
    (ejn-lite-run-cell (ejn-lite-ktest--cell 0))
    (ejn-lite-ktest--wait (lambda () (eq (ejn-lite-cell-state (ejn-lite-ktest--cell 0))
                                         'running)))
    (accept-process-output nil 0.5)
    (let ((start (float-time)))
      (ejn-lite-interrupt)
      (ejn-lite-ktest--wait #'ejn-lite-ktest--idle-p 20)
      (should (< (- (float-time) start) 20)))
    (let ((err (car (ejn-lite-cell-outputs (ejn-lite-ktest--cell 0)))))
      (should (equal (alist-get 'ename err) "KeyboardInterrupt")))))

(ert-deftest ejn-lite-ktest-restart ()
  (ejn-lite-ktest-with-notebook (file '("x = 5" "x"))
    (ejn-lite-run-cell (ejn-lite-ktest--cell 0))
    (ejn-lite-ktest--wait #'ejn-lite-ktest--idle-p)
    (ejn-lite-restart)
    (ejn-lite-ktest--wait (lambda () (equal ejn-lite-kernel--state "restarting")) 20)
    (ejn-lite-ktest--wait #'ejn-lite-ktest--idle-p)
    (ejn-lite-run-cell (ejn-lite-ktest--cell 1))
    (ejn-lite-ktest--wait #'ejn-lite-ktest--idle-p)
    ;; Variables are gone and the counter starts again.
    (should (equal (alist-get 'ename (car (ejn-lite-cell-outputs (ejn-lite-ktest--cell 1))))
                   "NameError"))
    (should (eql (ejn-lite-cell-execution-count (ejn-lite-ktest--cell 1)) 1))))

(ert-deftest ejn-lite-ktest-undo-survives-outputs ()
  "Text typed below a cell can be undone after that cell printed output."
  (ejn-lite-ktest-with-notebook (file '("for i in range(5): print(i)" "b = 2"))
    (let ((below (ejn-lite-ktest--cell 1)))
      (ejn-lite-ui-goto-cell below 5)
      (undo-boundary)
      (insert " + 40")
      (undo-boundary)
      (ejn-lite-run-cell (ejn-lite-ktest--cell 0))
      (ejn-lite-ktest--wait #'ejn-lite-ktest--idle-p)
      (should (string-search "0\n1\n2\n3\n4\n" (buffer-string)))
      ;; The typed text moved down by the size of the output; undo must
      ;; still remove exactly it.
      (let ((last-command nil)) (undo))
      (ejn-lite-ui-sync ejn-lite--notebook)
      (should (equal (ejn-lite-cell-source below) "b = 2")))))

(ert-deftest ejn-lite-ktest-rich-and-cleared-output ()
  (ejn-lite-ktest-with-notebook
      (file '("from IPython.display import display\ndisplay({'image/png': 'iVBORw0KGgo='}, raw=True)"
              "from IPython.display import clear_output\nprint('one')\nclear_output(wait=True)\nprint('two')"))
    (ejn-lite-run-all)
    (ejn-lite-ktest--wait #'ejn-lite-ktest--idle-p)
    (should (equal (ejn-lite-ktest--output-types (ejn-lite-ktest--cell 0)) '("display_data")))
    (should (string-search "[image/png]" (buffer-string)))
    (let ((outs (ejn-lite-cell-outputs (ejn-lite-ktest--cell 1))))
      (should (= (length outs) 1))
      (should (equal (ejn-lite-nb--join (alist-get 'text (car outs))) "two\n")))))

(ert-deftest ejn-lite-ktest-editing-while-running ()
  "Typing and moving cells while a cell runs does not break anything."
  (ejn-lite-ktest-with-notebook (file '("import time\ntime.sleep(1)\nprint('done')" "y = 1"))
    (ejn-lite-run-cell (ejn-lite-ktest--cell 0))
    (ejn-lite-ui-goto-cell (ejn-lite-ktest--cell 1) 5)
    (insert "0")
    (ejn-lite-move-cell-up)
    (ejn-lite-ktest--wait #'ejn-lite-ktest--idle-p)
    ;; The running cell is now second and got its output.
    (should (equal (ejn-lite-ktest--output-types (ejn-lite-ktest--cell 1)) '("stream")))
    (should (equal (ejn-lite-cell-source (ejn-lite-ktest--cell 0)) "y = 10"))
    (should (string-search "done" (buffer-string)))))

(ert-deftest ejn-lite-ktest-bad-kernel-name ()
  (ejn-lite-ktest-with-notebook (file '("1"))
    (let ((ejn-lite-kernel-name "no-such-kernel")
          (warning-minimum-log-level :emergency))
      (ejn-lite-run-cell (ejn-lite-ktest--cell 0))
      (ejn-lite-ktest--wait (lambda () (equal ejn-lite-kernel--state "dead")) 30)
      (ejn-lite-ktest--wait (lambda () (not (ejn-lite-kernel-live-p))) 10)
      (should (null (ejn-lite-cell-state (ejn-lite-ktest--cell 0)))))))

(ert-deftest ejn-lite-ktest-kill-buffer-stops-kernel ()
  (ejn-lite-ktest-with-notebook (file '("1"))
    (ejn-lite-run-cell (ejn-lite-ktest--cell 0))
    (ejn-lite-ktest--wait #'ejn-lite-ktest--idle-p)
    (should (process-live-p ejn-lite-kernel--process))))
;; (the macro kills the buffer and checks that the process exits)

(provide 'ejn-lite-kernel-test)
;;; ejn-lite-kernel-test.el ends here
