# ejn-lite

Jupyter notebooks (`.ipynb`) in Emacs, with visible cells and clickable buttons, VS Code style.
Written in pure Emacs Lisp, with no dependencies (Emacs ≥ 29.1).

**Status:** phase 1, which covers opening, editing and saving. Running cells comes with phase 2.

## Installation

With `load-path` + `require`:

```elisp
(add-to-list 'load-path "~/path/to/ejn-lite")
(require 'ejn-lite)
```

With `use-package`:

```elisp
(use-package ejn-lite
  :load-path "~/path/to/ejn-lite"
  :mode ("\\.ipynb\\'" . ejn-lite-auto-mode)
  :commands (ejn-lite-open ejn-lite-mode))
```

From then on, every `.ipynb` file opens as a notebook. If the file is not a valid
nbformat 4 notebook, you see it as JSON in `js-json-mode`. You can also use
`M-x ejn-lite-open`. Opening a `.ipynb` file that does not exist gives you a new
notebook with one empty cell.

Highlighting in Markdown cells requires the `markdown-mode` package, which is optional.
Code cells use the `python-mode` built into Emacs.

## Usage

| Key | Button | Action |
|---|---|---|
| `C-c C-c` | `[▶ Run]` | run the cell *(phase 2)* |
| `C-c C-a` / `C-c C-b` | `[+ Code]` | insert a code cell above/below (with `C-u`: markdown) |
| | `[+ Markdown]` | insert a markdown cell at that point |
| `C-c C-k` | `[✕ Delete]` | delete the cell (asks for confirmation if it is not empty) |
| `C-c C-t` | `[⇄ Toggle type]` | switch between code and markdown |
| `M-<up>` / `M-<down>` | `[↑]` / `[↓]` | move the cell |
| `C-c C-n` / `C-c C-p` | | next / previous cell |
| `TAB` / `S-TAB` | | inside a cell, indent; elsewhere, jump between buttons |
| `C-x C-s` | | save the `.ipynb` |

The buttons work with the mouse and, even in `emacs -nw`, with `RET`.

## What is preserved

The file is rewritten with the same formatting Jupyter uses: 1-space indentation,
sorted keys and unescaped Unicode characters. Metadata, outputs and unknown fields
are kept unchanged. Opening and saving a notebook without editing it produces a
byte-for-byte identical file, and a test checks this.

## Known limitations of the current version

- Structural operations (insert, delete, move, change type) clear the `undo`
  history. Text edits inside cells can still be undone.
- Auto-save is disabled in notebook buffers, because the buffer holds the rendered
  view, not the JSON.
- PNG images are shown inline only in graphical Emacs; in a terminal you see
  `[image/png WxH]`. HTML outputs and other MIME types appear as placeholders, but
  they stay in the file.
- Indentation in a Code cell is "relative" (`indent-relative`) and does not know
  about Python.

## Structure

| File | Contents |
|---|---|
| `ejn-lite-nb.el` | data model, `.ipynb` reading and writing, cell operations (no UI) |
| `ejn-lite-ui.el` | buffer rendering, buttons, read-only regions, per-cell font-lock |
| `ejn-lite.el` | major mode, commands, key bindings, saving and reverting |
| `test/` | ERT tests and `sample.ipynb` |

## Tests

```bash
emacs --batch -L . -l test/ejn-lite-test.el -f ert-run-tests-batch-and-exit
```