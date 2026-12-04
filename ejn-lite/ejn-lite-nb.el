;;; ejn-lite-nb.el --- Notebook model and JSON I/O for ejn-lite  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: ejn-lite contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, languages
;; URL: https://example.invalid/ejn-lite

;; This file is not part of GNU Emacs.

;;; Commentary:

;; The data layer of ejn-lite.  Nothing in this file touches a buffer
;; that displays a notebook: it only converts between `.ipynb' JSON and
;; two structs, `ejn-lite-notebook' and `ejn-lite-cell', and offers pure
;; operations on them (insert, delete, move, change type).  This is what
;; makes it testable in batch mode.
;;
;; Lossless round trip
;; -------------------
;; Whatever we do not interpret is kept as the raw JSON value returned
;; by `json-parse-string' and written back unchanged:
;;
;;   JSON object  -> alist with symbol keys   (`{}' becomes nil)
;;   JSON array   -> vector
;;   true/false   -> t / :false
;;   null         -> :null
;;
;; Because arrays are vectors and false/null are keywords, nil can only
;; mean "empty object", so the writer can always tell them apart.
;;
;; The writer (`ejn-lite-nb-serialize') reproduces the exact layout that
;; Jupyter (nbformat) produces, i.e. Python's
;;
;;   json.dumps(nb, sort_keys=True, indent=1, ensure_ascii=False) + "\n"
;;
;; so opening and saving an untouched notebook gives an empty git diff.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)

;;;; Structs

(cl-defstruct (ejn-lite-notebook (:constructor ejn-lite-notebook-create)
                                 (:copier nil))
  "An nbformat 4 notebook."
  (cells nil :documentation "List of `ejn-lite-cell'.")
  (metadata nil :documentation "Raw JSON alist, never interpreted.")
  (nbformat 4)
  (nbformat-minor 5)
  (extra nil :documentation "Unknown top-level keys, raw JSON alist."))

(cl-defstruct (ejn-lite-cell (:constructor ejn-lite-cell-create)
                             (:copier nil))
  "One notebook cell."
  (id nil :documentation "Cell id (nbformat >= 4.5), a string or nil.")
  (type 'code :documentation "One of the symbols `code', `markdown', `raw'.")
  (source "" :documentation "Cell text as a single string.")
  (outputs nil :documentation "List of raw JSON output objects (alists).")
  (execution-count :null :documentation "Integer or :null.")
  (metadata nil :documentation "Raw JSON alist.")
  (extra nil :documentation "Unknown cell keys, raw JSON alist.")
  (overlay nil :documentation "UI only: overlay over the editable text.")
  (state nil :documentation "Runtime only: nil, or `queued'/`running'.")
  (expanded nil :documentation "UI only: show long outputs in full."))

;;;; Reading

(defconst ejn-lite-nb--cell-keys
  '(id cell_type source outputs execution_count metadata)
  "Cell keys that are stored in dedicated struct slots.")

(defconst ejn-lite-nb--notebook-keys
  '(cells metadata nbformat nbformat_minor)
  "Top-level keys that are stored in dedicated struct slots.")

(defun ejn-lite-nb--alist-without (alist keys)
  "Return ALIST without the entries whose key is in KEYS."
  (cl-remove-if (lambda (pair) (memq (car pair) keys)) alist))

(defun ejn-lite-nb--join (value)
  "Join a multiline JSON string VALUE (a string or a vector of lines)."
  (cond ((stringp value) value)
        ((vectorp value) (apply #'concat (append value nil)))
        (t "")))

(defun ejn-lite-nb--cell-from-json (obj)
  "Build an `ejn-lite-cell' from the raw JSON cell OBJ."
  (let ((type (intern (or (alist-get 'cell_type obj) "code"))))
    (ejn-lite-cell-create
     :id (alist-get 'id obj)
     :type type
     :source (ejn-lite-nb--join (alist-get 'source obj))
     :outputs (append (alist-get 'outputs obj) nil)
     :execution-count (or (alist-get 'execution_count obj) :null)
     :metadata (alist-get 'metadata obj)
     :extra (ejn-lite-nb--alist-without obj ejn-lite-nb--cell-keys))))

(defun ejn-lite-nb-from-json (obj)
  "Build an `ejn-lite-notebook' from the raw parsed JSON OBJ.
Signal an error unless OBJ is an nbformat 4 notebook."
  (unless (and (consp obj) (eql (alist-get 'nbformat obj) 4))
    (error "Not an nbformat 4 notebook (nbformat = %S)"
           (and (consp obj) (alist-get 'nbformat obj))))
  (ejn-lite-notebook-create
   :cells (mapcar #'ejn-lite-nb--cell-from-json (alist-get 'cells obj))
   :metadata (alist-get 'metadata obj)
   :nbformat 4
   :nbformat-minor (or (alist-get 'nbformat_minor obj) 0)
   :extra (ejn-lite-nb--alist-without obj ejn-lite-nb--notebook-keys)))

(defun ejn-lite-nb--parse-json (string)
  "Parse the JSON text STRING into the raw representation described above.
Uses the fast native parser when Emacs has one; Emacs 29 has it only
when built with libjansson, so otherwise fall back to json.el, set up
to return exactly the same values."
  (if (and (fboundp 'json-available-p) (json-available-p))
      (json-parse-string string
                         :object-type 'alist
                         :array-type 'array
                         :null-object :null
                         :false-object :false)
    (let ((json-object-type 'alist)
          (json-array-type 'vector)
          (json-key-type 'symbol)
          (json-null :null)
          (json-false :false))
      (json-read-from-string string))))

(defun ejn-lite-nb-parse-string (string)
  "Parse STRING, the contents of an .ipynb file, into a notebook."
  (ejn-lite-nb-from-json (ejn-lite-nb--parse-json string)))

(defun ejn-lite-nb-read-file (file)
  "Read the .ipynb FILE and return an `ejn-lite-notebook'."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents file))
    (ejn-lite-nb-parse-string (buffer-string))))

;;;; Writing

(defun ejn-lite-nb--split-lines (string)
  "Split STRING into a vector of lines, each keeping its final newline.
This is how nbformat stores multiline strings: \"a\\nb\" -> [\"a\\n\" \"b\"]."
  (let ((start 0) (lines nil) pos)
    (while (setq pos (string-search "\n" string start))
      (push (substring string start (1+ pos)) lines)
      (setq start (1+ pos)))
    (when (< start (length string))
      (push (substring string start) lines))
    (vconcat (nreverse lines))))

(defun ejn-lite-nb--cell-to-json (cell)
  "Convert CELL to a raw JSON alist."
  (append
   `((cell_type . ,(symbol-name (ejn-lite-cell-type cell)))
     (metadata . ,(ejn-lite-cell-metadata cell))
     (source . ,(ejn-lite-nb--split-lines (ejn-lite-cell-source cell))))
   (when (ejn-lite-cell-id cell)
     `((id . ,(ejn-lite-cell-id cell))))
   (when (eq (ejn-lite-cell-type cell) 'code)
     `((execution_count . ,(or (ejn-lite-cell-execution-count cell) :null))
       (outputs . ,(vconcat (ejn-lite-cell-outputs cell)))))
   (ejn-lite-cell-extra cell)))

(defun ejn-lite-nb-to-json (nb)
  "Convert the notebook NB to a raw JSON alist."
  (append
   `((cells . ,(vconcat (mapcar #'ejn-lite-nb--cell-to-json
                                (ejn-lite-notebook-cells nb))))
     (metadata . ,(ejn-lite-notebook-metadata nb))
     (nbformat . ,(ejn-lite-notebook-nbformat nb))
     (nbformat_minor . ,(ejn-lite-notebook-nbformat-minor nb)))
   (ejn-lite-notebook-extra nb)))

(defun ejn-lite-nb--json-string (string)
  "Return STRING as a JSON string literal, escaped like Python's json.
Only quote, backslash and control characters are escaped; non-ASCII
characters are written as they are (ensure_ascii=False)."
  (concat
   "\""
   (replace-regexp-in-string
    "[\"\\[:cntrl:]]"
    (lambda (match)
      (pcase (aref match 0)
        (?\" "\\\"")
        (?\\ "\\\\")
        (?\n "\\n")
        (?\r "\\r")
        (?\t "\\t")
        (?\b "\\b")
        (?\f "\\f")
        (c (format "\\u%04x" c))))
    string t t)
   "\""))

(defun ejn-lite-nb--key-name (key)
  "Return the JSON object KEY (a symbol or a string) as a string."
  (if (symbolp key) (symbol-name key) key))

(defun ejn-lite-nb--json-insert (value level)
  "Insert VALUE as JSON at point, LEVEL being the current nesting depth.
Objects and arrays put one element per line, indented by one space per
level; empty ones are written as {} and []."
  (cond
   ((eq value t) (insert "true"))
   ((eq value :false) (insert "false"))
   ((eq value :null) (insert "null"))
   ((stringp value) (insert (ejn-lite-nb--json-string value)))
   ((integerp value) (insert (number-to-string value)))
   ((floatp value) (insert (number-to-string value)))
   ((vectorp value)
    (if (zerop (length value))
        (insert "[]")
      (insert "[")
      (let ((first t))
        (mapc (lambda (elt)
                (insert (if first "\n" ",\n") (make-string (1+ level) ?\s))
                (setq first nil)
                (ejn-lite-nb--json-insert elt (1+ level)))
              value))
      (insert "\n" (make-string level ?\s) "]")))
   ((listp value)                      ; an object; nil is {}
    (if (null value)
        (insert "{}")
      (insert "{")
      (let ((first t)
            (sorted (sort (copy-sequence value)
                          (lambda (a b)
                            (string< (ejn-lite-nb--key-name (car a))
                                     (ejn-lite-nb--key-name (car b)))))))
        (dolist (pair sorted)
          (insert (if first "\n" ",\n") (make-string (1+ level) ?\s)
                  (ejn-lite-nb--json-string (ejn-lite-nb--key-name (car pair)))
                  ": ")
          (setq first nil)
          (ejn-lite-nb--json-insert (cdr pair) (1+ level))))
      (insert "\n" (make-string level ?\s) "}")))
   (t (error "Cannot serialize %S as JSON" value))))

(defun ejn-lite-nb-serialize (nb)
  "Return the notebook NB as a string in Jupyter's own .ipynb format."
  (with-temp-buffer
    (ejn-lite-nb--json-insert (ejn-lite-nb-to-json nb) 0)
    (insert "\n")
    (buffer-string)))

(defun ejn-lite-nb-write-file (nb file)
  "Write the notebook NB to FILE, encoded as UTF-8."
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region (ejn-lite-nb-serialize nb) nil file nil 'silent)))

;;;; Operations on the model

(defun ejn-lite-nb--new-id ()
  "Return a new random cell id: 8 hexadecimal digits, as nbformat does."
  (format "%04x%04x" (random #x10000) (random #x10000)))

(defun ejn-lite-nb-cell-index (nb cell)
  "Return the position of CELL in NB, or nil."
  (cl-position cell (ejn-lite-notebook-cells nb) :test #'eq))

(defun ejn-lite-nb-insert-cell (nb index &optional type source)
  "Insert a new cell of TYPE (default `code') at INDEX in NB.
INDEX is clamped to the valid range.  SOURCE is the initial text.
Return the new cell."
  (let* ((cells (ejn-lite-notebook-cells nb))
         (index (max 0 (min index (length cells))))
         (cell (ejn-lite-cell-create
                :type (or type 'code)
                :source (or source "")
                :id (when (>= (ejn-lite-notebook-nbformat-minor nb) 5)
                      (ejn-lite-nb--new-id)))))
    (setf (ejn-lite-notebook-cells nb)
          (append (cl-subseq cells 0 index) (list cell) (nthcdr index cells)))
    cell))

(defun ejn-lite-nb-insert-cell-after (nb ref &optional type)
  "Insert a new cell of TYPE after the cell REF in NB and return it.
If REF is nil the cell goes first."
  (ejn-lite-nb-insert-cell
   nb (if ref (1+ (ejn-lite-nb-cell-index nb ref)) 0) type))

(defun ejn-lite-nb-delete-cell (nb cell)
  "Remove CELL from NB."
  (setf (ejn-lite-notebook-cells nb)
        (delq cell (ejn-lite-notebook-cells nb))))

(defun ejn-lite-nb-move-cell (nb cell delta)
  "Move CELL by DELTA positions in NB (negative is up).
Return non-nil if it moved, nil if it was already at the edge."
  (let* ((cells (ejn-lite-notebook-cells nb))
         (from (ejn-lite-nb-cell-index nb cell))
         (to (and from (+ from delta))))
    (when (and to (/= from to) (<= 0 to) (< to (length cells)))
      (let ((rest (delq cell (copy-sequence cells))))
        (setf (ejn-lite-notebook-cells nb)
              (append (cl-subseq rest 0 to) (list cell) (nthcdr to rest))))
      t)))

(defun ejn-lite-nb-set-cell-type (cell type)
  "Change the type of CELL to TYPE, dropping data the new type cannot hold.
Only code cells have outputs and an execution count; only markdown and
raw cells have attachments."
  (setf (ejn-lite-cell-type cell) type)
  (unless (eq type 'code)
    (setf (ejn-lite-cell-outputs cell) nil
          (ejn-lite-cell-execution-count cell) :null))
  (when (eq type 'code)
    (setf (ejn-lite-cell-extra cell)
          (ejn-lite-nb--alist-without (ejn-lite-cell-extra cell) '(attachments))))
  cell)

(defun ejn-lite-nb-toggle-cell-type (cell)
  "Turn CELL from code into markdown and vice versa (raw becomes code)."
  (ejn-lite-nb-set-cell-type
   cell (if (eq (ejn-lite-cell-type cell) 'code) 'markdown 'code)))

(provide 'ejn-lite-nb)
;;; ejn-lite-nb.el ends here
