# org-tufte-mode

A Tufte-style reading and writing layout for Org mode in Emacs. It centers your prose at a comfortable reading width and shows footnotes as sidenotes in the right margin while keeping your buffer plain text and leaving your active theme untouched.

### Before

![Stock Org mode](screenshots/before.png)

### After

![Org mode with org-tufte-mode enabled](screenshots/after.png)

## Features

- Comfortable reading width: frames your prose at 70 columns (configurable) with room beside it for sidenotes, and falls back to a single centered column automatically when your window is narrow or split.
- Footnotes as sidenotes: shows your Org footnotes right next to where you reference them in the margin, so you can read notes in context without jumping to the bottom of the file. Links inside footnotes display as readable text.
- Edit in plain text without leaving the mode: footnotes remain in your normal `* Footnotes` section, hidden while you read. Jump to a footnote with `C-c C-c` (`org-footnote-action`), add one with `org-footnote-new`, or search into it, and `* Footnotes` unfolds automatically for editing, then folds back away when you return.
- Full-width tables and code blocks: add `#+attr_html: :class fullwidth` above a wide table or code block to let it expand across the right margin instead of wrapping tightly inside the prose column. Moving into a line to edit temporarily wraps that line so every character stays visible.
- Plain Emacs, anywhere: hides buffer clutter like the mode line and line numbers while active, leaves your headings and colors untouched, works in terminal Emacs over SSH as well as GUI Emacs, and requires zero external packages.

## Install

Requires GNU Emacs 30.1 or newer.

### Doom Emacs

```elisp
;; packages.el
(package! org-tufte-mode
  :recipe (:host github
           :repo "cashpw/org-tufte-mode"))

;; config.el
(use-package! org-tufte-mode
  :commands (org-tufte-mode org-tufte-refresh))
```

### Vanilla Emacs (30.1+)

```elisp
(use-package org-tufte-mode
  :vc (:url "https://github.com/cashpw/org-tufte-mode"
       :rev :newest)
  :commands (org-tufte-mode org-tufte-refresh))
```

Toggle in any Org buffer with `M-x org-tufte-mode`.

## Customization

| Option | Default | Description |
| :--- | :--- | :--- |
| `org-tufte-prose-width` | `70` | Target prose column width in characters (minimum 20). |
| `org-tufte-min-sidenote-width` | `30` | Minimum sidenote width before collapsing; `nil` disables sidenotes. |
| `org-tufte-hidden-chrome` | `'(mode-line line-numbers)` | Buffer-local chrome hidden while active. |
| `org-tufte-fold-footnotes` | `t` | Fold `* Footnotes` while point is outside it. |
| `org-tufte-fullwidth-class` | `"fullwidth"` | `#+attr_html: :class` token for full-width blocks, or `nil`. |

Faces (footnote body text keeps its native Org faces):

- `org-tufte-sidenote`: optional base face for sidenote text in the right margin (unstyled by default).
- `org-tufte-sidenote-number` (inherits `org-footnote`): leading sidenote label in the right margin.

## Development

```sh
make check
```

## License

GNU General Public License v3.0 or later. See [LICENSE](LICENSE).
