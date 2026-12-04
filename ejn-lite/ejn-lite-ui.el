;;; ejn-lite-ui.el --- Buffer rendering for ejn-lite  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: ejn-lite contributors
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, languages
;; URL: https://example.invalid/ejn-lite

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Draws an `ejn-lite-notebook' in the current buffer and reads the
;; edited text back.  Each cell is drawn as:
;;
;;   ──────────────────────────────          separator    } read-only,
;;   [Code] [5]  [▶ Run] [↑] [↓] ...          header       } text props
;;   print("hello")                           INPUT: editable, tracked by
;;                                            an overlay
;;   hello                                    outputs      } read-only
;;       [+ Code] [+ Markdown]                insertion bar}
;;
;; How the editable/read-only split works (the delicate part)
;; ----------------------------------------------------------
;; Everything except the cell inputs carries the text property
;; `read-only'.  Emacs refuses an insertion at a position when
;;
;;   - the character AFTER it is read-only and that property is
;;     front-sticky, or
;;   - the character BEFORE it is read-only and that property is
;;     rear-sticky (the default for every text property).
;;
;; So we mark all read-only text with `front-sticky (read-only)': no
;; position inside or around it accepts text.  Then we open exactly two
;; holes per cell:
;;
;;   A. the newline that ends the header gets `rear-nonsticky t', so
;;      text can be typed right after it (the start of the input);
;;   B. the newline that ends the input does NOT get `front-sticky', so
;;      text can be typed right before it (the end of the input).
;;
;; With an empty input A and B are adjacent and the single position
;; between them is still writable.
;;
;; The input text itself has no properties at all.  Its extent is
;; tracked by an overlay created with front-advance nil and rear-advance
;; t: text inserted at either edge, even into an empty overlay, ends up
;; inside it.  At save time we just read the text under each overlay
;; (`ejn-lite-ui-sync').
;;
;; Every read-only piece also carries the property `ejn-lite-cell' (the
;; cell struct), and so does the input overlay, so the cell at point is
;; a single `get-char-property' call away.
;;
;; Syntax highlighting
;; -------------------
;; font-lock is neutralized in the notebook buffer (it would erase our
;; faces).  Each cell is fontified on its own, the way Org fontifies
;; source blocks: its text is copied into a hidden buffer in
;; `python-mode' (or `markdown-mode'), fontified there, and the `face'
;; properties are copied back.  Edits mark the cell dirty and an idle
;; timer refontifies it.

;;; Code:

(require 'cl-lib)
(require 'button)
(require 'ansi-color)
(require 'ejn-lite-nb)

;;;; Customization

(defgroup ejn-lite nil
  "Edit Jupyter notebooks with clickable cells."
  :group 'tools
  :prefix "ejn-lite-")

(defcustom ejn-lite-separator-width 72
  "Width, in characters, of the line drawn above each cell."
  :type 'natnum)

(defcustom ejn-lite-code-mode 'python-mode
  "Major mode used to fontify code cells, or nil for no highlighting."
  :type '(choice function (const :tag "None" nil)))

(defcustom ejn-lite-markdown-mode 'markdown-mode
  "Major mode used to fontify markdown cells, if it is installed."
  :type '(choice function (const :tag "None" nil)))

(defcustom ejn-lite-image-max-width 600
  "Maximum width in pixels of images shown in outputs."
  :type 'natnum)

(defcustom ejn-lite-output-max-lines 30
  "Outputs longer than this many lines are shown truncated, or nil.
A [▼ Show all] button expands them; the file always keeps everything."
  :type '(choice natnum (const :tag "No limit" nil)))

(defcustom ejn-lite-output-max-chars 3000
  "Outputs longer than this many characters are shown truncated, or nil.
This catches huge single lines that the line limit misses."
  :type '(choice natnum (const :tag "No limit" nil)))

(defcustom ejn-lite-fontify-delay 0.2
  "Idle seconds before an edited cell is fontified again."
  :type 'number)

(defface ejn-lite-cell-separator
  '((t :inherit shadow))
  "Face of the line drawn above each cell.")

(defface ejn-lite-cell-header
  '((t :inherit font-lock-type-face :weight bold))
  "Face of the cell type label, such as [Code].")

(defface ejn-lite-button
  '((t :inherit custom-button))
  "Face of the clickable buttons.")

(defface ejn-lite-output
  '((((class color) (background light)) :background "#f2f2f2" :extend t)
    (((class color) (background dark)) :background "#2a2a2a" :extend t)
    (t :inherit shadow))
  "Face added to the output area of code cells.")

(defface ejn-lite-stderr
  '((t :inherit warning))
  "Face of text written to stderr.")

;;;; Buffer-local state

(defvar python-indent-guess-indent-offset)

(defvar-local ejn-lite--notebook nil
  "The `ejn-lite-notebook' shown in this buffer.")

(defvar ejn-lite-ui--pending-inputs nil
  "During rendering: (CELL BEG END) for each input drawn so far.")

(defvar-local ejn-lite--dirty-cells nil
  "Cells edited since they were last fontified.")

(defvar-local ejn-lite--fontify-timer nil
  "Idle timer that fontifies `ejn-lite--dirty-cells'.")

;;;; Small helpers

(defun ejn-lite-ui--protect (beg end cell)
  "Make the text between BEG and END read-only and tag it with CELL.
See the Commentary for why `front-sticky' is needed."
  (add-text-properties beg end `(read-only t
                                 front-sticky (read-only)
                                 ejn-lite-cell ,cell)))

(defun ejn-lite-ui--button (label action &optional face help)
  "Insert a button showing [LABEL] that calls ACTION with no arguments.
FACE defaults to `ejn-lite-button'; HELP is the tooltip."
  (insert-text-button (concat "[" label "]")
                      'face (or face 'ejn-lite-button)
                      'follow-link t
                      'help-echo help
                      'action (lambda (_button) (funcall action)))
  (insert " "))

(defun ejn-lite-ui--ansi (string)
  "Interpret the ANSI color codes in STRING and return the result.
`ansi-color-apply' sets `font-lock-face', which is ignored because
font-lock is off in notebook buffers, so we copy it to `face'."
  (let* ((s (ansi-color-apply string))
         (len (length s))
         (pos 0))
    (while (< pos len)
      (let ((next (next-single-property-change pos 'font-lock-face s len))
            (face (get-text-property pos 'font-lock-face s)))
        (when face (put-text-property pos next 'face face s))
        (setq pos next)))
    s))

(defun ejn-lite-ui--insert-text (string &optional face)
  "Insert STRING with ANSI colors and FACE, ending it with a newline."
  (let ((s (ejn-lite-ui--ansi string)))
    (when face (add-face-text-property 0 (length s) face t s))
    (insert s)
    (unless (or (string-empty-p s) (bolp)) (insert "\n"))))

;;;; Outputs

(defun ejn-lite-ui--mime (data type)
  "Return the joined value of MIME TYPE (a string) in the bundle DATA."
  (let ((value (alist-get (intern type) data)))
    (and value (ejn-lite-nb--join value))))

(defun ejn-lite-ui--insert-png (base64 metadata)
  "Insert the PNG image encoded as BASE64, or a placeholder in a terminal.
METADATA is the output metadata, used for the size in the placeholder."
  (let* ((size (alist-get 'image/png metadata))
         (label (if (and (alist-get 'width size) (alist-get 'height size))
                    (format "[image/png %sx%s]"
                            (alist-get 'width size) (alist-get 'height size))
                  "[image/png]"))
         (image (and (display-images-p)
                     (image-type-available-p 'png)
                     (ignore-errors
                       (create-image
                        (base64-decode-string
                         (replace-regexp-in-string "[ \t\r\n]" "" base64))
                        'png t :max-width ejn-lite-image-max-width)))))
    (if image
        (insert-image image label)
      (insert (propertize label 'face 'shadow)))
    (insert "\n")))

(defun ejn-lite-ui--insert-bundle (output &optional prompt)
  "Insert the richest displayable entry of the mime bundle of OUTPUT.
PROMPT, if non-nil, is inserted first (such as \"Out[3]: \")."
  (let* ((data (alist-get 'data output))
         (png (ejn-lite-ui--mime data "image/png"))
         (text (ejn-lite-ui--mime data "text/plain")))
    (when prompt (insert (propertize prompt 'face 'shadow)))
    (cond (png (ejn-lite-ui--insert-png png (alist-get 'metadata output)))
          (text (ejn-lite-ui--insert-text text))
          (t (insert (propertize
                      (format "[%s]\n" (mapconcat (lambda (p) (symbol-name (car p)))
                                                  data ", "))
                      'face 'shadow))))))

(defun ejn-lite-ui--insert-output (output)
  "Insert one raw nbformat OUTPUT object."
  (pcase (alist-get 'output_type output)
    ("stream"
     (ejn-lite-ui--insert-text (ejn-lite-nb--join (alist-get 'text output))
                               (and (equal (alist-get 'name output) "stderr")
                                    'ejn-lite-stderr)))
    ("execute_result"
     (let ((n (alist-get 'execution_count output)))
       (ejn-lite-ui--insert-bundle
        output (format "Out[%s]: " (if (integerp n) n " ")))))
    ("display_data"
     (ejn-lite-ui--insert-bundle output))
    ("error"
     (ejn-lite-ui--insert-text
      (mapconcat #'identity (alist-get 'traceback output) "\n")))
    (type
     (insert (propertize (format "[unsupported output: %s]\n" type)
                         'face 'shadow)))))

;;;; Drawing cells

(defun ejn-lite-ui--type-label (cell)
  "Return the label shown in the header of CELL."
  (pcase (ejn-lite-cell-type cell)
    ('code "[Code]") ('markdown "[Markdown]") ('raw "[Raw]")
    (type (format "[%s]" type))))

(defun ejn-lite-ui--insert-header (cell)
  "Insert the header line of CELL (without the final newline)."
  (let ((start (point)))
    (insert (propertize (ejn-lite-ui--type-label cell) 'face 'ejn-lite-cell-header))
    (when (eq (ejn-lite-cell-type cell) 'code)
      (let ((n (ejn-lite-cell-execution-count cell)))
        (insert (propertize (format " [%s]" (cond ((ejn-lite-cell-state cell) "*")
                                                  ((integerp n) n)
                                                  (t " ")))
                            'face 'shadow))))
    ;; Pad to a fixed width so the buttons line up in every cell.
    (insert (make-string (max 2 (- 12 (- (point) start))) ?\s)))
  (if (eq (ejn-lite-cell-type cell) 'code)
      (ejn-lite-ui--button "▶ Run" (lambda () (ejn-lite-run-cell cell))
                           nil "Run this cell (C-c C-c)")
    (insert (make-string 8 ?\s)))
  (ejn-lite-ui--button "↑" (lambda () (ejn-lite-move-cell-up cell))
                       nil "Move cell up (M-<up>)")
  (ejn-lite-ui--button "↓" (lambda () (ejn-lite-move-cell-down cell))
                       nil "Move cell down (M-<down>)")
  (ejn-lite-ui--button "⇄ Toggle type" (lambda () (ejn-lite-toggle-cell-type cell))
                       nil "Switch between code and markdown (C-c C-t)")
  (ejn-lite-ui--button "✕ Delete" (lambda () (ejn-lite-delete-cell cell))
                       nil "Delete cell (C-c C-k)"))

(defun ejn-lite-ui--insert-toolbar (after)
  "Insert the [+ Code] [+ Markdown] bar that adds a cell after AFTER.
AFTER is a cell, or nil for the bar at the top of the buffer."
  (let ((beg (point)))
    (insert "    ")
    (ejn-lite-ui--button "+ Code" (lambda () (ejn-lite-add-cell after 'code))
                         nil "Insert a code cell here")
    (ejn-lite-ui--button "+ Markdown" (lambda () (ejn-lite-add-cell after 'markdown))
                         nil "Insert a markdown cell here")
    (insert "\n")
    (ejn-lite-ui--protect beg (point) after)))

(defun ejn-lite-ui--insert-kernel-bar ()
  "Insert the bar of notebook-wide kernel buttons."
  (let ((beg (point)))
    (insert "    ")
    (ejn-lite-ui--button "▶▶ Run all" #'ejn-lite-run-all
                         nil "Run every code cell (C-c C-r)")
    (ejn-lite-ui--button "■ Interrupt" #'ejn-lite-interrupt
                         nil "Interrupt the kernel (C-c C-z)")
    (ejn-lite-ui--button "↻ Restart" #'ejn-lite-restart
                         nil "Restart the kernel (C-c C-x C-r)")
    (insert "\n")
    (ejn-lite-ui--protect beg (point) nil)))

(defun ejn-lite-ui--outputs-string (cell)
  "Return all the outputs of CELL rendered as one propertized string."
  (with-temp-buffer
    (mapc #'ejn-lite-ui--insert-output (ejn-lite-cell-outputs cell))
    (buffer-string)))

(defun ejn-lite-ui--truncation-point (string)
  "Return where to cut STRING to respect the output limits, or nil.
See `ejn-lite-output-max-lines' and `ejn-lite-output-max-chars'."
  (let ((cut nil))
    (when ejn-lite-output-max-lines
      ;; Position just after the Nth newline, if there is more after it.
      (let ((pos 0) (lines 0))
        (while (and pos (< lines ejn-lite-output-max-lines))
          (setq pos (string-search "\n" string pos))
          (when pos (setq pos (1+ pos) lines (1+ lines))))
        (when (and pos (< pos (length string)))
          (setq cut pos))))
    (when (and ejn-lite-output-max-chars
               (> (length string) ejn-lite-output-max-chars)
               (or (null cut) (> cut ejn-lite-output-max-chars)))
      (setq cut ejn-lite-output-max-chars))
    cut))

(defun ejn-lite-ui--count-lines (string)
  "Return the number of lines in STRING (a last line without newline counts)."
  (+ (cl-count ?\n string)
     (if (or (string-empty-p string) (string-suffix-p "\n" string)) 0 1)))

(defun ejn-lite-ui--toggle-expanded (cell)
  "Show CELL's long output in full, or truncated again."
  (setf (ejn-lite-cell-expanded cell) (not (ejn-lite-cell-expanded cell)))
  (ejn-lite-ui-redraw-outputs cell))

(define-derived-mode ejn-lite-output-mode special-mode "EJN-Output"
  "Mode of the buffer showing one cell's full output.  \\[quit-window] closes it."
  ;; The text carries its own faces (ANSI colors): keep font-lock off it.
  (setq-local font-lock-fontify-region-function #'ignore)
  (setq-local font-lock-unfontify-region-function #'ignore))

(defun ejn-lite-ui-show-output (cell)
  "Show the full output of CELL in a separate read-only buffer."
  (let ((text (ejn-lite-ui--outputs-string cell))
        (buffer (get-buffer-create "*ejn-lite output*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (ejn-lite-output-mode)
        (erase-buffer)
        (insert text)
        (goto-char (point-min))))
    (pop-to-buffer buffer)))

(defun ejn-lite-ui--insert-outputs (cell)
  "Insert the outputs of CELL, marked with the property `ejn-lite-output'.
The property is how `ejn-lite-ui-redraw-outputs' finds them again.
Long outputs are cut, followed by a line of buttons to see them all."
  (let* ((beg (point))
         (text (ejn-lite-ui--outputs-string cell))
         (cut (ejn-lite-ui--truncation-point text)))
    (insert (if (and cut (not (ejn-lite-cell-expanded cell)))
                (substring text 0 cut)
              text))
    (when cut
      (unless (bolp) (insert "\n"))
      (if (ejn-lite-cell-expanded cell)
          (ejn-lite-ui--button "▲ Collapse"
                               (lambda () (ejn-lite-ui--toggle-expanded cell))
                               nil "Show this output truncated again")
        (insert (propertize
                 (format "… %d more lines, %d characters hidden  "
                         (ejn-lite-ui--count-lines (substring text cut))
                         (- (length text) cut))
                 'face 'shadow))
        (ejn-lite-ui--button "▼ Show all"
                             (lambda () (ejn-lite-ui--toggle-expanded cell))
                             nil "Show the whole output here"))
      (ejn-lite-ui--button "⧉ Open in buffer"
                           (lambda () (ejn-lite-ui-show-output cell))
                           nil "Show the whole output in a separate buffer")
      (insert "\n"))
    (when (< beg (point))
      (add-face-text-property beg (point) 'ejn-lite-output t)
      (put-text-property beg (point) 'ejn-lite-output t))))

(defun ejn-lite-ui--insert-cell (cell)
  "Insert CELL at point and attach its input overlay."
  ;; Separator and header: read-only, with hole A at the end.
  (let ((beg (point)))
    (insert (propertize (make-string ejn-lite-separator-width ?─)
                        'face 'ejn-lite-cell-separator)
            "\n")
    (ejn-lite-ui--insert-header cell)
    (insert "\n")
    (ejn-lite-ui--protect beg (point) cell)
    (put-text-property (1- (point)) (point) 'rear-nonsticky t))
  ;; Input: plain editable text.  Its overlay is created later, see
  ;; `ejn-lite-ui-render'.
  (let ((beg (point)))
    (insert (ejn-lite-cell-source cell))
    (push (list cell beg (point)) ejn-lite-ui--pending-inputs))
  ;; Newline ending the input (hole B) and outputs: read-only.
  (let ((beg (point)))
    (insert "\n")
    (ejn-lite-ui--insert-outputs cell)
    (ejn-lite-ui--protect beg (point) cell)
    (remove-text-properties beg (1+ beg) '(front-sticky nil))))

(defun ejn-lite-ui--make-input-overlay (cell beg end)
  "Create the overlay that tracks the input of CELL, from BEG to END.
front-advance nil and rear-advance t: text typed at either edge, even
into an empty input, goes inside the overlay (see Commentary)."
  (let ((ov (make-overlay beg end nil nil t)))
    (overlay-put ov 'ejn-lite t)
    (overlay-put ov 'ejn-lite-input t)
    (overlay-put ov 'ejn-lite-cell cell)
    (setf (ejn-lite-cell-overlay cell) ov)))

(defun ejn-lite-ui-render (nb)
  "Erase the current buffer and draw the notebook NB in it."
  (setq ejn-lite--notebook nb)
  (let ((inhibit-read-only t)
        (inhibit-modification-hooks t)
        (ejn-lite-ui--pending-inputs nil))
    (remove-overlays (point-min) (point-max) 'ejn-lite t)
    (erase-buffer)
    (ejn-lite-ui--insert-kernel-bar)
    (ejn-lite-ui--insert-toolbar nil)
    (dolist (cell (ejn-lite-notebook-cells nb))
      (ejn-lite-ui--insert-cell cell)
      (ejn-lite-ui--insert-toolbar cell))
    ;; The overlays are created only now that all the text is in place:
    ;; because of rear-advance, an overlay that existed while we kept
    ;; inserting after it would swallow everything that follows.
    (pcase-dolist (`(,cell ,beg ,end) ejn-lite-ui--pending-inputs)
      (ejn-lite-ui--make-input-overlay cell beg end)))
  (setq ejn-lite--dirty-cells nil)
  (mapc #'ejn-lite-ui-fontify-cell (ejn-lite-notebook-cells nb)))

(defun ejn-lite-ui-sync (nb)
  "Copy the text of each cell input in the buffer into the model NB."
  (dolist (cell (ejn-lite-notebook-cells nb))
    (let ((ov (ejn-lite-cell-overlay cell)))
      (when (and ov (overlay-buffer ov))
        (setf (ejn-lite-cell-source cell)
              (buffer-substring-no-properties (overlay-start ov)
                                              (overlay-end ov)))))))

;;;; Partial redraws (used while a kernel runs cells)
;;
;; Outputs arrive while the user keeps typing, so redrawing the whole
;; buffer is not an option, and neither is clearing the undo history.
;; We replace just the header or the outputs of one cell, WITHOUT
;; recording it in the undo list (undoing an output makes no sense),
;; and then fix the positions stored in the undo list: an entry that
;; says "delete 120..125" must become "delete 140..145" if 20
;; characters of output appeared before position 120.

(defun ejn-lite-ui--shift-undo (from delta)
  "Shift the positions >= FROM in `buffer-undo-list' by DELTA.
Call this after a change made with undo recording turned off.
The list cells are changed in place, so `pending-undo-list', which
shares them during a sequence of undos, stays right too."
  (unless (or (eq buffer-undo-list t) (zerop delta))
    (cl-flet ((shift (pos) (if (>= pos from) (+ pos delta) pos)))
      (let ((tail buffer-undo-list))
        (while (consp tail)
          (let ((entry (car tail)))
            (setcar tail
                    (pcase entry
                      ;; POSITION: where point was.
                      ((pred integerp) (shift entry))
                      ;; (BEG . END): text was inserted there.
                      (`(,(and beg (pred integerp)) . ,(and end (pred integerp)))
                       (cons (shift beg) (shift end)))
                      ;; (TEXT . POSITION): text was deleted; a negative
                      ;; POSITION means point was at the end.
                      (`(,(and text (pred stringp)) . ,(and pos (pred integerp)))
                       (cons text (if (< pos 0) (- (shift (- pos))) (shift pos))))
                      ;; (nil PROP VAL BEG . END): a property change.
                      (`(nil ,prop ,val ,(and beg (pred integerp))
                             . ,(and end (pred integerp)))
                       `(nil ,prop ,val ,(shift beg) . ,(shift end)))
                      ;; Boundaries, (t . TIME), marker adjustments...
                      (_ entry))))
          (setq tail (cdr tail)))))))

(defun ejn-lite-ui--replace (beg end inserter)
  "Replace the text from BEG to END with what INSERTER inserts at point.
The change is not recorded for undo; `ejn-lite-ui--shift-undo' keeps
the rest of the undo history valid."
  (let ((old-len (- end beg))
        new-end)
    (save-excursion
      (let ((buffer-undo-list t)
            (inhibit-read-only t)
            (inhibit-modification-hooks t))
        (goto-char beg)
        (delete-region beg end)
        (funcall inserter)
        (setq new-end (point))))
    (ejn-lite-ui--shift-undo end (- (- new-end beg) old-len))))

(defun ejn-lite-ui--live-p (cell)
  "Return non-nil if CELL is currently drawn in this buffer."
  (let ((ov (and (ejn-lite-cell-p cell) (ejn-lite-cell-overlay cell))))
    (and ov (eq (overlay-buffer ov) (current-buffer)))))

(defun ejn-lite-ui-redraw-header (cell)
  "Draw the header line of CELL again (execution count, run state)."
  (when (ejn-lite-ui--live-p cell)
    ;; The header is the line that ends right before the input; its
    ;; final newline (hole A) is left alone.
    (let* ((end (1- (overlay-start (ejn-lite-cell-overlay cell))))
           (beg (save-excursion (goto-char end) (line-beginning-position))))
      (ejn-lite-ui--replace
       beg end
       (lambda ()
         (let ((start (point)))
           (ejn-lite-ui--insert-header cell)
           (ejn-lite-ui--protect start (point) cell)))))))

(defun ejn-lite-ui-redraw-outputs (cell)
  "Draw the outputs of CELL again."
  (when (ejn-lite-ui--live-p cell)
    ;; Outputs start right after the newline that ends the input and
    ;; run as long as the `ejn-lite-output' property does.
    (let* ((beg (1+ (overlay-end (ejn-lite-cell-overlay cell))))
           (end (or (text-property-not-all beg (point-max) 'ejn-lite-output t)
                    (point-max))))
      (ejn-lite-ui--replace
       beg end
       (lambda ()
         (let ((start (point)))
           (ejn-lite-ui--insert-outputs cell)
           (ejn-lite-ui--protect start (point) cell)))))))

;;;; Point and cells

(defun ejn-lite-ui-cell-at-point ()
  "Return the cell at point, or nil.
In an insertion bar this is the cell above the bar."
  (or (get-char-property (point) 'ejn-lite-cell)
      (and (> (point) (point-min))
           (get-char-property (1- (point)) 'ejn-lite-cell))))

(defun ejn-lite-ui-in-input-p (&optional pos)
  "Return non-nil if POS (default point) is in an editable cell input."
  (let ((pos (or pos (point))))
    (cl-some (lambda (ov)
               (and (overlay-get ov 'ejn-lite-input)
                    (<= (overlay-start ov) pos (overlay-end ov))))
             (overlays-in (max (point-min) (1- pos))
                          (min (point-max) (1+ pos))))))

(defun ejn-lite-ui-point-offset (cell)
  "Return the offset of point inside the input of CELL, or 0."
  (let ((ov (ejn-lite-cell-overlay cell)))
    (if (and ov (overlay-buffer ov)
             (<= (overlay-start ov) (point) (overlay-end ov)))
        (- (point) (overlay-start ov))
      0)))

(defun ejn-lite-ui-goto-cell (cell &optional offset)
  "Move point into the input of CELL, OFFSET characters from its start."
  (let ((ov (and cell (ejn-lite-cell-overlay cell))))
    (if (and ov (overlay-buffer ov))
        (goto-char (min (+ (overlay-start ov) (or offset 0))
                        (overlay-end ov)))
      (goto-char (point-min)))))

;;;; Per-cell fontification

(defun ejn-lite-ui--cell-mode (cell)
  "Return the major mode used to fontify CELL, or nil."
  (let ((mode (pcase (ejn-lite-cell-type cell)
                ('code ejn-lite-code-mode)
                ('markdown ejn-lite-markdown-mode))))
    (and mode (fboundp mode) mode)))

(defun ejn-lite-ui--fontify-buffer (mode)
  "Return a hidden buffer in MODE used to fontify cell text."
  (let ((buffer (get-buffer-create (format " *ejn-lite-fontify:%s*" mode))))
    (with-current-buffer buffer
      (unless (eq major-mode mode)
        ;; `delay-mode-hooks' keeps the user's mode hooks (LSP clients,
        ;; linters...) from starting in this scratch buffer.
        (let ((python-indent-guess-indent-offset nil))
          (delay-mode-hooks (funcall mode)))))
    buffer))

(defun ejn-lite-ui-fontify-cell (cell)
  "Apply syntax highlighting to the input of CELL."
  (let ((ov (ejn-lite-cell-overlay cell))
        (mode (ejn-lite-ui--cell-mode cell)))
    (when (and ov (overlay-buffer ov))
      (let* ((beg (overlay-start ov))
             (end (overlay-end ov))
             (text (buffer-substring-no-properties beg end))
             (runs nil))
        (when (and mode (< beg end))
          (with-demoted-errors "ejn-lite fontification: %S"
            (with-current-buffer (ejn-lite-ui--fontify-buffer mode)
              (let ((inhibit-read-only t))
                (erase-buffer)
                (insert text)
                (font-lock-ensure)
                (let ((pos (point-min)))
                  (while (< pos (point-max))
                    (let ((next (next-property-change pos nil (point-max)))
                          (face (or (get-text-property pos 'face)
                                    (get-text-property pos 'font-lock-face))))
                      (when face (push (list (1- pos) (1- next) face) runs))
                      (setq pos next))))))))
        ;; Silent: no undo entry, no "modified" flag, no hooks.
        (with-silent-modifications
          (remove-text-properties beg end '(face nil))
          (pcase-dolist (`(,s ,e ,face) runs)
            (put-text-property (+ beg s) (+ beg e) 'face face)))))))

(defun ejn-lite-ui--fontify-pending (buffer)
  "Fontify the dirty cells of BUFFER (run from an idle timer)."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq ejn-lite--fontify-timer nil)
      (let ((cells (delete-dups ejn-lite--dirty-cells)))
        (setq ejn-lite--dirty-cells nil)
        (mapc #'ejn-lite-ui-fontify-cell cells)))))

(defun ejn-lite-ui--after-change (beg _end _len)
  "Mark the cell edited at BEG for fontification."
  (let ((cell (get-char-property beg 'ejn-lite-cell)))
    (when (ejn-lite-cell-p cell)
      (push cell ejn-lite--dirty-cells)
      (unless ejn-lite--fontify-timer
        (setq ejn-lite--fontify-timer
              (run-with-idle-timer ejn-lite-fontify-delay nil
                                   #'ejn-lite-ui--fontify-pending
                                   (current-buffer)))))))

;; Commands defined in ejn-lite.el and ejn-lite-kernel.el, called by
;; the buttons.
(declare-function ejn-lite-run-all "ejn-lite-kernel" ())
(declare-function ejn-lite-interrupt "ejn-lite-kernel" ())
(declare-function ejn-lite-restart "ejn-lite-kernel" ())
(declare-function ejn-lite-run-cell "ejn-lite-kernel" (&optional cell))
(declare-function ejn-lite-move-cell-up "ejn-lite" (&optional cell))
(declare-function ejn-lite-move-cell-down "ejn-lite" (&optional cell))
(declare-function ejn-lite-toggle-cell-type "ejn-lite" (&optional cell))
(declare-function ejn-lite-delete-cell "ejn-lite" (&optional cell))
(declare-function ejn-lite-add-cell "ejn-lite" (ref type))

(provide 'ejn-lite-ui)
;;; ejn-lite-ui.el ends here
