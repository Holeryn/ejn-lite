;;; ejn-lite-test.el --- Tests for ejn-lite  -*- lexical-binding: t; -*-

;;; Commentary:

;; Run from the repository root with:
;;
;;   emacs --batch -L . -l test/ejn-lite-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'ejn-lite)

(defconst ejn-lite-test-dir
  (file-name-directory (or load-file-name buffer-file-name))
  "Directory holding the tests and sample.ipynb.")

(defconst ejn-lite-test-sample
  (expand-file-name "sample.ipynb" ejn-lite-test-dir))

(defun ejn-lite-test--file-string (file)
  "Return the contents of FILE decoded as UTF-8."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8)) (insert-file-contents file))
    (buffer-string)))

(defmacro ejn-lite-test-with-notebook (var &rest body)
  "Open a fresh copy of sample.ipynb, bind its file name to VAR, run BODY.
BODY runs in the notebook buffer, which is killed afterwards."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "ejn-lite-test" t))
          (,var (expand-file-name "nb.ipynb" dir))
          (make-backup-files nil)
          (ejn-lite-confirm-delete nil))
     (copy-file ejn-lite-test-sample ,var)
     (let ((buffer (find-file-noselect ,var)))
       (unwind-protect
           (with-current-buffer buffer ,@body)
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer)
         (delete-directory dir t)))))

(defun ejn-lite-test--cells ()
  "Return the cells of the current notebook buffer."
  (ejn-lite-notebook-cells ejn-lite--notebook))

(defun ejn-lite-test--input-bounds (n)
  "Return (START . END) of the input of cell number N."
  (let ((ov (ejn-lite-cell-overlay (nth n (ejn-lite-test--cells)))))
    (cons (overlay-start ov) (overlay-end ov))))

;;;; Model: reading and writing

(ert-deftest ejn-lite-test-round-trip-is-byte-identical ()
  "Reading and writing a Jupyter-written notebook changes nothing."
  (let ((out (make-temp-file "ejn-lite" nil ".ipynb")))
    (unwind-protect
        (progn
          (ejn-lite-nb-write-file (ejn-lite-nb-read-file ejn-lite-test-sample) out)
          (should (equal (ejn-lite-test--file-string ejn-lite-test-sample)
                         (ejn-lite-test--file-string out))))
      (delete-file out))))

(ert-deftest ejn-lite-test-round-trip-without-native-json ()
  "The json.el fallback (Emacs without libjansson) gives the same result."
  (let ((native (ejn-lite-nb-serialize (ejn-lite-nb-read-file ejn-lite-test-sample))))
    (cl-letf (((symbol-function 'json-available-p) #'ignore))
      (should (equal (ejn-lite-nb-serialize (ejn-lite-nb-read-file ejn-lite-test-sample))
                     native))
      (should (equal native (ejn-lite-test--file-string ejn-lite-test-sample))))))

(ert-deftest ejn-lite-test-parse ()
  (let* ((nb (ejn-lite-nb-read-file ejn-lite-test-sample))
         (cells (ejn-lite-notebook-cells nb)))
    (should (= (length cells) 8))
    (should (equal (mapcar #'ejn-lite-cell-type cells)
                   '(markdown code code code code code raw markdown)))
    (should (equal (ejn-lite-cell-source (nth 2 cells))
                   "print('ciao')\nimport sys; print('attenzione', file=sys.stderr)\narea(2)"))
    (should (= (length (ejn-lite-cell-outputs (nth 2 cells))) 3))
    (should (eq (ejn-lite-cell-execution-count (nth 5 cells)) :null))
    (should (equal (ejn-lite-cell-source (nth 5 cells)) ""))
    ;; Unknown cell key kept aside.
    (should (assq 'attachments (ejn-lite-cell-extra (nth 7 cells))))
    (should (= (ejn-lite-notebook-nbformat-minor nb) 5))))

(ert-deftest ejn-lite-test-rejects-non-notebooks ()
  (should-error (ejn-lite-nb-parse-string "{\"nbformat\": 3, \"worksheets\": []}"))
  (should-error (ejn-lite-nb-parse-string "[1, 2]"))
  (should-error (ejn-lite-nb-parse-string "not json")))

(ert-deftest ejn-lite-test-split-lines ()
  (should (equal (ejn-lite-nb--split-lines "") []))
  (should (equal (ejn-lite-nb--split-lines "a") ["a"]))
  (should (equal (ejn-lite-nb--split-lines "a\n") ["a\n"]))
  (should (equal (ejn-lite-nb--split-lines "a\nb") ["a\n" "b"]))
  (should (equal (ejn-lite-nb--split-lines "\n\nx\n") ["\n" "\n" "x\n"]))
  (dolist (s '("" "a" "a\n" "a\n\nb" "\n"))
    (should (equal (ejn-lite-nb--join (ejn-lite-nb--split-lines s)) s))))

(ert-deftest ejn-lite-test-json-writer ()
  (cl-flet ((w (v) (with-temp-buffer (ejn-lite-nb--json-insert v 0) (buffer-string))))
    (should (equal (w nil) "{}"))
    (should (equal (w []) "[]"))
    (should (equal (w '((b . 1) (a . :null))) "{\n \"a\": null,\n \"b\": 1\n}"))
    (should (equal (w [t :false 0.5]) "[\n true,\n false,\n 0.5\n]"))
    (should (equal (w "q\"b\\n\nt\tè✨\e") "\"q\\\"b\\\\n\\nt\\tè✨\\u001b\""))
    (should (equal (w '((x . ((y . []))))) "{\n \"x\": {\n  \"y\": []\n }\n}"))))

;;;; Model: operations

(defun ejn-lite-test--nb (&rest sources)
  "Return a notebook with one code cell per string in SOURCES."
  (let ((nb (ejn-lite-notebook-create)))
    (dolist (s (reverse sources)) (ejn-lite-nb-insert-cell nb 0 'code s))
    nb))

(defun ejn-lite-test--sources (nb)
  (mapcar #'ejn-lite-cell-source (ejn-lite-notebook-cells nb)))

(ert-deftest ejn-lite-test-insert-cell ()
  (let ((nb (ejn-lite-test--nb "a" "b")))
    (ejn-lite-nb-insert-cell nb 1 'markdown "x")
    (ejn-lite-nb-insert-cell nb 99 'code "end")   ; clamped
    (ejn-lite-nb-insert-cell nb -5 'code "start") ; clamped
    (should (equal (ejn-lite-test--sources nb) '("start" "a" "x" "b" "end")))
    (should (eq (ejn-lite-cell-type (nth 2 (ejn-lite-notebook-cells nb))) 'markdown))
    ;; nbformat 4.5 cells get a fresh 8-hex-digit id.
    (should (string-match-p "\\`[0-9a-f]\\{8\\}\\'"
                            (ejn-lite-cell-id (car (ejn-lite-notebook-cells nb)))))
    (let ((top (ejn-lite-nb-insert-cell-after nb nil 'markdown)))
      (should (eq (car (ejn-lite-notebook-cells nb)) top))
      (should (eq (ejn-lite-cell-type top) 'markdown)))))

(ert-deftest ejn-lite-test-delete-cell ()
  (let* ((nb (ejn-lite-test--nb "a" "b" "c"))
         (b (nth 1 (ejn-lite-notebook-cells nb))))
    (ejn-lite-nb-delete-cell nb b)
    (should (equal (ejn-lite-test--sources nb) '("a" "c")))))

(ert-deftest ejn-lite-test-move-cell ()
  (let* ((nb (ejn-lite-test--nb "a" "b" "c"))
         (cells (ejn-lite-notebook-cells nb))
         (a (nth 0 cells)) (c (nth 2 cells)))
    (should-not (ejn-lite-nb-move-cell nb a -1))   ; already at the top
    (should-not (ejn-lite-nb-move-cell nb c 1))    ; already at the bottom
    (should (ejn-lite-nb-move-cell nb a 1))
    (should (equal (ejn-lite-test--sources nb) '("b" "a" "c")))
    (should (ejn-lite-nb-move-cell nb c -2))
    (should (equal (ejn-lite-test--sources nb) '("c" "b" "a")))))

(ert-deftest ejn-lite-test-toggle-type ()
  (let* ((nb (ejn-lite-nb-read-file ejn-lite-test-sample))
         (code (nth 2 (ejn-lite-notebook-cells nb)))
         (md (nth 7 (ejn-lite-notebook-cells nb))))
    (ejn-lite-nb-toggle-cell-type code)
    (should (eq (ejn-lite-cell-type code) 'markdown))
    (should (null (ejn-lite-cell-outputs code)))
    (should-not (assq 'outputs (ejn-lite-nb--cell-to-json code)))
    (ejn-lite-nb-toggle-cell-type md)
    (should (eq (ejn-lite-cell-type md) 'code))
    (should-not (assq 'attachments (ejn-lite-nb--cell-to-json md)))
    (should (assq 'outputs (ejn-lite-nb--cell-to-json md)))))

;;;; Buffer

(ert-deftest ejn-lite-test-open-renders ()
  (ejn-lite-test-with-notebook file
    (should (eq major-mode 'ejn-lite-mode))
    (should-not (buffer-modified-p))
    (should (= (length (ejn-lite-test--cells)) 8))
    (should (= (length (seq-filter (lambda (o) (overlay-get o 'ejn-lite-input))
                                   (overlays-in (point-min) (point-max))))
               8))
    (let ((text (buffer-string)))
      (should (string-search "[Markdown]" text))
      (should (string-search "[Code] [2]" text))
      (should (string-search "[+ Code]" text))
      (should (string-search "Out[2]: 12.566370614359172" text))
      (should (string-search "[image/png 120x40]" text))
      (should (string-search "ZeroDivisionError" text))
      ;; ANSI escapes were turned into faces.
      (should-not (string-search "\e[" text)))
    ;; Point starts in the first cell.
    (should (= (point) (car (ejn-lite-test--input-bounds 0))))))

(ert-deftest ejn-lite-test-only-inputs-are-editable ()
  (ejn-lite-test-with-notebook file
    (pcase-let ((`(,beg . ,end) (ejn-lite-test--input-bounds 1)))
      ;; Start and end of an input: allowed, and stays inside the cell.
      (goto-char beg) (insert-and-inherit "# top\n")
      (goto-char (cdr (ejn-lite-test--input-bounds 1))) (insert-and-inherit "\n# end")
      (should (string-prefix-p "# top\nimport math"
                               (buffer-substring-no-properties
                                (car (ejn-lite-test--input-bounds 1))
                                (cdr (ejn-lite-test--input-bounds 1)))))
      ;; Header, separator, toolbar, outputs and the edges of the buffer:
      ;; refused.
      (dolist (pos (list (point-min) (point-max)
                         (- beg 1) (- beg 5)
                         (+ (cdr (ejn-lite-test--input-bounds 1)) 1)
                         (+ (car (ejn-lite-test--input-bounds 2)) -10)))
        (goto-char pos)
        (should-error (insert "x") :type 'text-read-only))
      ;; Deleting across the start of an input is refused too.
      (goto-char (car (ejn-lite-test--input-bounds 1)))
      (should-error (delete-char -1) :type 'text-read-only))))

(ert-deftest ejn-lite-test-empty-cell-is-editable ()
  (ejn-lite-test-with-notebook file
    (pcase-let ((`(,beg . ,end) (ejn-lite-test--input-bounds 5)))
      (should (= beg end))
      (goto-char beg)
      (insert-and-inherit "x = 1")
      (should (equal (buffer-substring-no-properties
                      (car (ejn-lite-test--input-bounds 5))
                      (cdr (ejn-lite-test--input-bounds 5)))
                     "x = 1"))
      (should (eq (ejn-lite-ui-cell-at-point) (nth 5 (ejn-lite-test--cells))))
      ;; Typed text inherited nothing from the read-only neighbours.
      (should-not (text-properties-at (1- (point)))))))

(ert-deftest ejn-lite-test-save-writes-edits-only ()
  (ejn-lite-test-with-notebook file
    (goto-char (cdr (ejn-lite-test--input-bounds 5)))
    (insert "x = 1")
    (should (buffer-modified-p))
    (save-buffer)
    (should-not (buffer-modified-p))
    (let ((saved (ejn-lite-nb-read-file file))
          (orig (ejn-lite-nb-read-file ejn-lite-test-sample)))
      (should (equal (ejn-lite-cell-source (nth 5 (ejn-lite-notebook-cells saved)))
                     "x = 1"))
      ;; Everything else is unchanged: put the edit back and compare text.
      (setf (ejn-lite-cell-source (nth 5 (ejn-lite-notebook-cells saved))) "")
      (should (equal (ejn-lite-nb-serialize saved) (ejn-lite-nb-serialize orig))))
    ;; The buffer still shows cells, not JSON.
    (should (string-search "[+ Markdown]" (buffer-string)))))

(ert-deftest ejn-lite-test-structural-commands-in-buffer ()
  (ejn-lite-test-with-notebook file
    ;; Insert below the first cell, type, move it down, toggle it.
    (ejn-lite-ui-goto-cell (nth 0 (ejn-lite-test--cells)))
    (ejn-lite-insert-cell-below)
    (should (= (length (ejn-lite-test--cells)) 9))
    (should (eq (ejn-lite-ui-cell-at-point) (nth 1 (ejn-lite-test--cells))))
    (insert "new = 42")
    (let ((new (ejn-lite-ui-cell-at-point)))
      (ejn-lite-move-cell-down)
      (should (eq (nth 2 (ejn-lite-test--cells)) new))
      ;; Point stayed at the same offset inside the moved cell.
      (should (= (ejn-lite-ui-point-offset new) 8))
      (should (eq (ejn-lite-ui-cell-at-point) new))
      (ejn-lite-toggle-cell-type)
      (should (eq (ejn-lite-cell-type new) 'markdown))
      (ejn-lite-insert-cell-above)
      (should (eq (nth 3 (ejn-lite-test--cells)) new))
      (ejn-lite-delete-cell)                      ; the empty one just added
      (should (eq (ejn-lite-ui-cell-at-point) new)))
    ;; A button does the same as the key.
    (goto-char (point-min))
    (search-forward "[+ Code]")                ; the bar at the top
    (push-button (button-at (match-beginning 0)))
    (should (= (length (ejn-lite-test--cells)) 10))
    (should (equal (ejn-lite-cell-source (car (ejn-lite-test--cells))) ""))
    (save-buffer)
    (let ((saved (ejn-lite-nb-read-file file)))
      (should (equal (mapcar #'ejn-lite-cell-source
                             (cl-subseq (ejn-lite-notebook-cells saved) 0 4))
                     (list "" (ejn-lite-cell-source
                               (nth 0 (ejn-lite-notebook-cells
                                       (ejn-lite-nb-read-file ejn-lite-test-sample))))
                           (ejn-lite-cell-source
                            (nth 1 (ejn-lite-notebook-cells
                                    (ejn-lite-nb-read-file ejn-lite-test-sample))))
                           "new = 42")))
      (should (eq (ejn-lite-cell-type (nth 3 (ejn-lite-notebook-cells saved)))
                  'markdown)))))

(ert-deftest ejn-lite-test-navigation ()
  (ejn-lite-test-with-notebook file
    (ejn-lite-ui-goto-cell (nth 0 (ejn-lite-test--cells)))
    (ejn-lite-next-cell)
    (ejn-lite-next-cell)
    (should (eq (ejn-lite-ui-cell-at-point) (nth 2 (ejn-lite-test--cells))))
    (ejn-lite-previous-cell)
    (should (eq (ejn-lite-ui-cell-at-point) (nth 1 (ejn-lite-test--cells))))))

(ert-deftest ejn-lite-test-fontify ()
  (ejn-lite-test-with-notebook file
    (let* ((beg (car (ejn-lite-test--input-bounds 1)))
           (def (save-excursion (goto-char beg) (search-forward "def ") (- (point) 4))))
      (should (eq (get-text-property def 'face) 'font-lock-keyword-face))
      ;; Fontifying does not mark the buffer modified.
      (should-not (buffer-modified-p)))))

(ert-deftest ejn-lite-test-revert ()
  (ejn-lite-test-with-notebook file
    (goto-char (cdr (ejn-lite-test--input-bounds 5)))
    (insert "edit")
    (revert-buffer t t)
    (should (eq major-mode 'ejn-lite-mode))
    (should-not (buffer-modified-p))
    (should (equal (ejn-lite-cell-source (nth 5 (ejn-lite-test--cells))) ""))))

(ert-deftest ejn-lite-test-leaving-mode-restores-json ()
  (ejn-lite-test-with-notebook file
    (fundamental-mode)
    (should (equal (buffer-string) (ejn-lite-test--file-string file)))
    (should-not (buffer-modified-p))))

(ert-deftest ejn-lite-test-bad-file-falls-back-to-json ()
  (let* ((file (make-temp-file "ejn-lite-bad" nil ".ipynb" "{\"nbformat\": 3}"))
         (buffer (find-file-noselect file)))
    (unwind-protect
        (with-current-buffer buffer
          (should-not (eq major-mode 'ejn-lite-mode))
          (should (equal (buffer-string) "{\"nbformat\": 3}")))
      (kill-buffer buffer)
      (delete-file file))))

(ert-deftest ejn-lite-test-new-notebook ()
  (let* ((dir (make-temp-file "ejn-lite-new" t))
         (file (expand-file-name "new.ipynb" dir))
         (buffer (find-file-noselect file)))
    (unwind-protect
        (with-current-buffer buffer
          (should (eq major-mode 'ejn-lite-mode))
          (should (= (length (ejn-lite-test--cells)) 1))
          (insert "print(1)")
          (save-buffer)
          (should (equal (ejn-lite-cell-source
                          (car (ejn-lite-notebook-cells (ejn-lite-nb-read-file file))))
                         "print(1)")))
      (kill-buffer buffer)
      (delete-directory dir t))))

;;;; Long outputs

(defun ejn-lite-test--stream (text)
  "Return an nbformat stream output holding TEXT."
  `((output_type . "stream") (name . "stdout")
    (text . ,(ejn-lite-nb--split-lines text))))

(defun ejn-lite-test--push (label)
  "Push the button whose text contains LABEL."
  (goto-char (point-min))
  (search-forward label)
  (push-button (button-at (match-beginning 0))))

(ert-deftest ejn-lite-test-long-output-is-truncated ()
  (ejn-lite-test-with-notebook file
    (let* ((cell (nth 2 (ejn-lite-test--cells)))
           (text (mapconcat (lambda (i) (format "line %d\n" i))
                            (number-sequence 1 100) "")))
      (setf (ejn-lite-cell-outputs cell) (list (ejn-lite-test--stream text)))
      (ejn-lite-ui-redraw-outputs cell)
      (should (string-search "line 30\n" (buffer-string)))
      (should-not (string-search "line 31\n" (buffer-string)))
      (should (string-search "… 70 more lines" (buffer-string)))
      ;; Show all, then collapse again.
      (ejn-lite-test--push "[▼ Show all]")
      (should (string-search "line 100\n" (buffer-string)))
      (should (string-search "[▲ Collapse]" (buffer-string)))
      (ejn-lite-test--push "[▲ Collapse]")
      (should-not (string-search "line 31\n" (buffer-string)))
      ;; The separate buffer has everything.
      (save-window-excursion
        (ejn-lite-test--push "[⧉ Open in buffer]")
        (with-current-buffer "*ejn-lite output*"
          (should (eq major-mode 'ejn-lite-output-mode))
          (should (string-search "line 100\n" (buffer-string)))))
      ;; Truncation is only visual: the file keeps the whole output.
      (save-buffer)
      (let ((saved (nth 2 (ejn-lite-notebook-cells (ejn-lite-nb-read-file file)))))
        (should (equal (ejn-lite-nb--join (alist-get 'text (car (ejn-lite-cell-outputs saved))))
                       text))))))

(ert-deftest ejn-lite-test-long-single-line-is-truncated ()
  (ejn-lite-test-with-notebook file
    (let ((cell (nth 2 (ejn-lite-test--cells))))
      (setf (ejn-lite-cell-outputs cell)
            (list (ejn-lite-test--stream (concat (make-string 10000 ?x) "END\n"))))
      (ejn-lite-ui-redraw-outputs cell)
      (should-not (string-search "END" (buffer-string)))
      (should (string-search "[▼ Show all]" (buffer-string))))))

(ert-deftest ejn-lite-test-short-output-is-not-truncated ()
  (ejn-lite-test-with-notebook file
    (should-not (string-search "Show all" (buffer-string)))
    (let ((ejn-lite-output-max-lines nil) (ejn-lite-output-max-chars nil)
          (cell (nth 2 (ejn-lite-test--cells))))
      (setf (ejn-lite-cell-outputs cell)
            (list (ejn-lite-test--stream (make-string 50000 ?y))))
      (ejn-lite-ui-redraw-outputs cell)
      (should-not (string-search "Show all" (buffer-string))))))

(provide 'ejn-lite-test)
;;; ejn-lite-test.el ends here
