;;; org-tufte-mode.el --- Tufte-style layout and margin sidenotes for Org -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver

;; Author: Cash Prokop-Weaver <cashbweaver@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1"))
;; Keywords: outlines, faces, wp
;; URL: https://github.com/cashpw/org-tufte-mode
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Plain-text Tufte layout minor mode for Org buffers, built for monospace
;; SSH/TTY sessions and GUI frames without remapping your theme's Org faces.
;;
;; Provides asymmetric 10:1:5 prose, gutter, and right-margin sidenote
;; columns that collapse into a centered single column on narrow windows;
;; right-margin sidenotes from native Org footnotes; auto-folded `* Footnotes'
;; sections editable via standard Org commands; and lean `:class fullwidth'
;; split-bridge breakouts for wide line-oriented blocks.

;;; Code:

(require 'cl-lib)
(require 'ol)
(require 'org)
(require 'org-element)
(require 'org-footnote)
(require 'subr-x)

(defvar org-tufte-mode)
(defvar display-line-numbers)
(defvar evil-local-mode)
(defvar evil-state)
(defvar flymake-autoresize-margins)
(defvar org-fold-reveal-start-hook)

;;; Section 1: Customization, faces, overlay categories, structs, and state

(defgroup org-tufte nil
  "Tufte-style column layout and right-margin sidenotes for Org."
  :group 'org
  :prefix "org-tufte-")

(defcustom org-tufte-prose-width 70
  "Target width in columns for the main prose column (clamped >= 20)."
  :type 'natnum
  :group 'org-tufte)

(defcustom org-tufte-min-sidenote-width 30
  "Minimum width in columns for right-margin sidenotes (clamped >= 10).
When nil, disable sidenotes and use centered single-column margins."
  :type '(choice (const :tag "Disable sidenotes" nil) natnum)
  :group 'org-tufte)

(defcustom org-tufte-hidden-chrome '(mode-line line-numbers)
  "Buffer-local UI chrome elements to hide while `org-tufte-mode' is active."
  :type '(set (const :tag "Mode line" mode-line)
              (const :tag "Line numbers" line-numbers))
  :group 'org-tufte)

(defcustom org-tufte-fold-footnotes t
  "Non-nil means fold the footnotes section while point is outside it."
  :type 'boolean
  :group 'org-tufte)

(defcustom org-tufte-fullwidth-class "fullwidth"
  "HTML `:class' token enabling full-width margin bridging, or nil."
  :type '(choice (const :tag "Disable full-width bridging" nil) string)
  :group 'org-tufte)

(defface org-tufte-sidenote
  '((t))
  "Face for sidenote body text in the right margin."
  :group 'org-tufte)

(defface org-tufte-sidenote-number
  '((t :inherit org-footnote))
  "Face for sidenote numbers in the right margin."
  :group 'org-tufte)

(defconst org-tufte--idle-delay 0.08
  "Idle debounce delay in seconds for viewport overlay refreshes.")

(defconst org-tufte--max-sidenote-lines 20
  "Maximum wrapped lines displayed for a single sidenote.")

(defconst org-tufte--lookback-lines 35
  "Visual lines above `window-start' scanned to anchor tall sidenotes.")

(defconst org-tufte--invisibility-spec 'org-tufte-footnotes
  "Invisibility symbol used for folded footnotes sections.")

(defconst org-tufte--fullwidth-types
  '(table src-block example-block export-block fixed-width)
  "Line-oriented Org element types eligible for `:class' full-width bridging.")

(defconst org-tufte--body-ref-types
  '(paragraph table-row verse-block headline)
  "Org element types in which footnote references are scanned.")

(defconst org-tufte--structural-change-re
  "\\[fn:\\|^[ \t]*#\\+\\(?:attr_html:\\|begin_\\|end_\\)\\|^\\*+[ \t]"
  "Regexp matching lines whose modification invalidates the document cache.")

(defun org-tufte--isearch-open-fold (ov)
  "Permanently reveal footnote fold overlay OV for `isearch'."
  (overlay-put ov 'invisible nil))

(defun org-tufte--isearch-open-fold-temp (ov hidep)
  "Temporarily reveal or hide footnote fold overlay OV based on HIDEP."
  (overlay-put ov 'invisible (when hidep org-tufte--invisibility-spec)))

(setplist 'org-tufte--sidenote-category '(org-tufte sidenote priority 5))
(setplist 'org-tufte--wrap-space-category
          '(org-tufte wrap-space priority 15 evaporate t face (:underline nil)))
(setplist 'org-tufte--bridge-category '(org-tufte bridge priority 20 evaporate t))
(setplist 'org-tufte--fold-category
          `(org-tufte footnote-fold evaporate t
            isearch-open-invisible ,#'org-tufte--isearch-open-fold
            isearch-open-invisible-temporary ,#'org-tufte--isearch-open-fold-temp))

(cl-defstruct (org-tufte--layout (:constructor org-tufte--make-layout) (:copier nil))
  "Computed column geometry for a single window."
  mode avail left prose gutter sidenote right-margin fullwidth)

(cl-defstruct (org-tufte--ref (:constructor org-tufte--make-ref) (:copier nil))
  "A single Org footnote reference in document order."
  beg end label body inline-p repeated-p undefined-p)

(cl-defstruct (org-tufte--doc (:constructor org-tufte--make-doc) (:copier nil))
  "Widened document cache of footnotes and full-width block bounds."
  tick def-spans refs fold-bounds fullwidth-spans)

(defvar-local org-tufte--active nil "Non-nil while `org-tufte-mode' is initialized.")
(defvar-local org-tufte--doc-cache nil "Cached `org-tufte--doc' for current buffer.")
(defvar-local org-tufte--fold-overlays nil "Overlays managing folded footnotes.")
(defvar-local org-tufte--saved-state nil "Saved `buffer-local-set-state' alist.")
(defvar-local org-tufte--saved-visual-line nil "Non-nil if we enabled `visual-line-mode'.")
(defvar-local org-tufte--suspended-modes nil "Conflicting modes disabled on enable.")
(defvar-local org-tufte--idle-timer nil "Debounced viewport refresh idle timer.")
(defvar org-tufte--active-buffer-count 0 "Count of active `org-tufte-mode' buffers.")

;;; Section 2: Pure core (layout, formatting, wrapping, placement, tail)

(defun org-tufte--compute-layout (avail target-prose min-sidenote)
  "Compute an `org-tufte--layout' for AVAIL columns.
Clamp TARGET-PROSE to at least 20 and non-nil MIN-SIDENOTE to at least
10.  When MIN-SIDENOTE is nil or space is tight, return a collapsed
single-column layout."
  (let* ((avail (max 1 (or avail 1)))
         (target (max 20 (or target-prose 70)))
         (min-side (when min-sidenote (max 10 min-sidenote)))
         (max-fw (- avail 4))
         (p-fit (if (> max-fw 0) (floor (/ (float max-fw) 1.6)) 0))
         (prose (min target p-fit))
         (gutter (max 4 (round (* prose 0.1))))
         (fw (round (* prose 1.6)))
         (side (- fw prose gutter))
         (outer (- avail fw)))
    (if (and min-side (>= prose 20) (>= side min-side) (>= gutter 4) (>= outer 4))
        (let* ((left (/ outer 2))
               (right-margin (+ gutter side (- outer left))))
          (org-tufte--make-layout
           :mode 'tufte :avail avail :left left :prose prose
           :gutter gutter :sidenote side :right-margin right-margin :fullwidth fw))
      (let* ((pad (if (<= avail 44) 0 (max 2 (round (* avail 0.06)))))
             (c-prose (min avail target (max 40 (- avail (* 2 pad)))))
             (c-outer (- avail c-prose))
             (left (/ c-outer 2)))
        (org-tufte--make-layout
         :mode 'collapsed :avail avail :left left :prose c-prose
         :gutter 0 :sidenote 0 :right-margin (- c-outer left) :fullwidth c-prose)))))

(defun org-tufte--strip-face (face target)
  "Remove face symbol TARGET from FACE specification."
  (cond
   ((or (null face) (null target)) face)
   ((eq face target) nil)
   ((and (consp face) (not (keywordp (car face))))
    (let ((rem (delq nil (mapcar (lambda (f) (org-tufte--strip-face f target)) face))))
      (cond ((null rem) nil)
            ((null (cdr rem)) (car rem))
            (t rem))))
   (t face)))

(defun org-tufte--uniform-face (str beg end)
  "Return the single `face' property shared across [BEG, END) in STR, or nil."
  (when (< beg end)
    (let ((face (get-text-property beg 'face str)))
      (when (and face
                 (= (or (next-single-property-change beg 'face str end) end) end))
        face))))

(defun org-tufte--format-sidenote-body (raw &optional strip-face)
  "Format RAW Org footnote text by collapsing links and whitespace.
Preserve visible text faces while stripping buffer-only text properties.
When STRIP-FACE is non-nil, remove that face symbol from extracted spans."
  (let* ((linked (org-link-display-format (or raw "")))
         (len (length linked))
         (pos 0)
         parts)
    (while (< pos len)
      (cond
       ((and (get-text-property pos 'org-emphasis linked)
             (get-text-property pos 'invisible linked))
        (setq pos (1+ pos)))
       ((when-let* ((comp (find-composition pos len linked t)))
          (when (= (car comp) pos)
            (let* ((c (nth 2 comp))
                   (text (cond ((stringp c) c)
                               ((or (vectorp c) (listp c))
                                (concat (cl-remove-if-not #'characterp c)))
                               (t "")))
                   (face (org-tufte--strip-face
                          (or (get-text-property pos 'face linked)
                              (get-text-property pos 'font-lock-face linked))
                          strip-face)))
              (unless (string-empty-p text)
                (push (if face (propertize text 'face face) text) parts))
              (setq pos (min len (max (1+ pos) (cadr comp))))
              t))))
       ((let ((disp (get-text-property pos 'display linked)))
          (when (stringp disp)
            (let* ((next (or (next-single-property-change pos 'display linked len) len))
                   (face (org-tufte--strip-face
                          (or (get-text-property 0 'face disp)
                              (get-text-property pos 'face linked)
                              (get-text-property pos 'font-lock-face linked))
                          strip-face))
                   (text (substring-no-properties disp)))
              (unless (string-empty-p text)
                (push (if face (propertize text 'face face) text) parts))
              (setq pos (min len (max (1+ pos) next)))
              t))))
       (t
        (let* ((next (or (next-property-change pos linked len) len))
               (comp (find-composition pos next linked t))
               (seg-end (if (and comp (> (car comp) pos)) (min next (car comp)) next))
               (face (org-tufte--strip-face
                      (or (get-text-property pos 'face linked)
                          (get-text-property pos 'font-lock-face linked))
                      strip-face))
               (text (substring-no-properties linked pos seg-end)))
          (push (if face (propertize text 'face face) text) parts)
          (setq pos (max (1+ pos) seg-end))))))
    (let ((sanitized (apply #'concat (nreverse parts))))
      (string-trim
       (replace-regexp-in-string
        "[ \t\n\r]+"
        (lambda (m)
          (if-let* ((f (org-tufte--uniform-face m 0 (length m))))
              (propertize " " 'face f)
            " "))
        sanitized t t)))))

(defun org-tufte--ref-prefix (label)
  "Return the margin prefix string for footnote LABEL (or nil if anonymous).
Numeric labels render as \"N.\", named labels as \"LABEL:\", and
anonymous inline footnotes as \"·\" so the margin always matches the
plain-text reference before and after `org-footnote-normalize'."
  (cond
   ((or (null label) (string-empty-p label)) "·")
   ((string-match-p "\\`[0-9]+\\'" label) (concat label "."))
   (t (concat label ":"))))

(defun org-tufte--take-width-prefix (str limit)
  "Return the character end index of the longest prefix of STR within LIMIT."
  (if (<= limit 0)
      0
    (let ((len (length str))
          (idx 0)
          (width 0))
      (while (and (< idx len) (<= (+ width (char-width (aref str idx))) limit))
        (cl-incf width (char-width (aref str idx)))
        (cl-incf idx))
      idx)))

(defun org-tufte--wrap-text (text width &optional max-lines)
  "Wrap TEXT to lines whose `string-width' is strictly at most WIDTH.
Truncate to MAX-LINES (default `org-tufte--max-sidenote-lines') with an
ellipsis when longer."
  (let ((limit (or max-lines org-tufte--max-sidenote-lines))
        lines)
    (when (and (stringp text) (> width 0) (> limit 0))
      (dolist (para (split-string text "\n"))
        (let ((pos 0)
              (plen (length para))
              (cur "")
              (cur-w 0))
          (while (and (< pos plen) (string-match "[^ \t]+" para pos))
            (let* ((wb (match-beginning 0))
                   (we (match-end 0))
                   (word (substring para wb we))
                   (sep (if-let* ((f (org-tufte--uniform-face para pos wb)))
                            (propertize " " 'face f)
                          " "))
                   (word-w (string-width word)))
              (setq pos we)
              (cond
               ((and (> cur-w 0) (<= (+ cur-w 1 word-w) width))
                (setq cur (concat cur sep word) cur-w (+ cur-w 1 word-w)))
               ((<= word-w width)
                (when (> cur-w 0) (push cur lines))
                (setq cur word cur-w word-w))
               (t
                (when (> cur-w 0)
                  (let ((cut (org-tufte--take-width-prefix word (- width cur-w 1))))
                    (if (> cut 0)
                        (progn (push (concat cur sep (substring word 0 cut)) lines)
                               (setq word (substring word cut)))
                      (push cur lines))))
                (while (> (string-width word) width)
                  (let ((cut (org-tufte--take-width-prefix word width)))
                    (if (= cut 0)
                        (setq word (substring word 1))
                      (push (substring word 0 cut) lines)
                      (setq word (substring word cut)))))
                (setq cur word cur-w (string-width word))))))
          (unless (string-empty-p cur) (push cur lines))))
      (setq lines (nreverse lines))
      (when (> (length lines) limit)
        (let* ((kept (seq-take lines limit))
               (last-cell (last kept))
               (ell-w (string-width "…"))
               (cut (org-tufte--take-width-prefix (car last-cell) (- width ell-w)))
               (trimmed (string-trim-right (substring (car last-cell) 0 cut))))
          (setcar last-cell (if (<= ell-w width) (concat trimmed "…") ""))
          (setq lines kept))))
    lines))

(defun org-tufte--attr-has-class-p (attr-val class-name)
  "Return non-nil if ATTR-VAL has an HTML `:class' token equal to CLASS-NAME.
ATTR-VAL may be a single `#+attr_html:' value string or a list of strings."
  (when (and attr-val (stringp class-name) (not (string-empty-p class-name)))
    (let ((case-fold-search t))
      (cl-some
       (lambda (str)
         (when (stringp str)
           (let ((pos 0) found)
             (while (and (not found)
                         (string-match "\\(?:^\\|[ \t]\\):class[ \t]+" str pos))
               (let* ((vs (match-end 0))
                      (ch (and (< vs (length str)) (aref str vs)))
                      (quoted (memq ch '(?\" ?')))
                      (end (if quoted
                               (cl-position ch str :start (1+ vs))
                             (string-match "[ \t]+:[^ \t]" str vs)))
                      (val (substring str (if quoted (1+ vs) vs) end)))
                 (setq pos (cond ((and quoted end) (1+ end))
                                 (end end)
                                 (t (length str)))
                       found (member class-name (split-string val "[ \t]+" t)))))
             found)))
       (if (listp attr-val) attr-val (list attr-val))))))

(defun org-tufte--place-sidenotes (notes total-rows blocked-rows)
  "Assign sidenote lines from NOTES to rows in [0, TOTAL-ROWS).
NOTES is a list of `(ANCHOR-ROW . LINES)' in document order.
BLOCKED-ROWS is a hash-table or list of row indices occupied by bridged
full-width lines.  Return `(:placements ALIST :eof-overflow LIST)'."
  (let ((blocked (if (hash-table-p blocked-rows)
                     blocked-rows
                   (let ((ht (make-hash-table :test #'eql)))
                     (dolist (r blocked-rows) (puthash r t ht))
                     ht)))
        (next-free 0)
        placements
        eof-overflow)
    (dolist (note notes)
      (let* ((lines (cdr note))
             (len (length lines))
             (start (max 0 (car note) next-free)))
        (while (and (< start total-rows)
                    (when-let* ((hit (cl-loop for r from start
                                              below (min total-rows (+ start len))
                                              when (gethash r blocked) return r)))
                      (setq start (1+ hit)))))
        (let ((row start)
              (rem lines))
          (while (and rem (< row total-rows))
            (push (cons row (pop rem)) placements)
            (cl-incf row))
          (when rem
            (when eof-overflow (push "" eof-overflow))
            (dolist (line rem) (push line eof-overflow)))
          (setq next-free
                (cond ((>= row total-rows) total-rows)
                      ((gethash row blocked) row)
                      (t (1+ row)))))))
    (list :placements (nreverse placements) :eof-overflow (nreverse eof-overflow))))

(defun org-tufte--flatten-display-tail (spans max-width &optional start-col tab-w)
  "Flatten display SPANS into a single propertized string within MAX-WIDTH.
SPANS is a list of `(TEXT . FACE)' cons cells.  Optional START-COL and
TAB-W control tab expansion.  Truncate with an ellipsis when wider than
MAX-WIDTH."
  (when (> max-width 0)
    (cl-flet ((paint (s f) (if f (propertize s 'face f) s)))
      (let ((col (or start-col 0))
            (tw (max 1 (or tab-w 8)))
            (total-w 0)
            expanded)
        (pcase-dolist (`(,raw . ,face) spans)
          (let* ((raw (or raw ""))
                 (text (if (not (string-search "\t" raw))
                           (prog1 raw (cl-incf col (string-width raw)))
                         (mapconcat
                          (lambda (ch)
                            (if (= ch ?\t)
                                (let ((n (- tw (mod col tw))))
                                  (cl-incf col n)
                                  (make-string n ?\s))
                              (cl-incf col (char-width ch))
                              (char-to-string ch)))
                          raw ""))))
            (cl-incf total-w (string-width text))
            (unless (string-empty-p text)
              (push (cons text face) expanded))))
        (setq expanded (nreverse expanded))
        (if (<= total-w max-width)
            (mapconcat (lambda (s) (paint (car s) (cdr s))) expanded "")
          (let* ((ell-w (string-width "…"))
                 (budget (max 0 (- max-width ell-w)))
                 (used 0)
                 last-face
                 parts)
            (while (and expanded (< used budget))
              (pcase-let* ((`(,text . ,face) (pop expanded))
                           (w (string-width text)))
                (setq last-face face)
                (if (<= (+ used w) budget)
                    (progn (push (paint text face) parts)
                           (cl-incf used w))
                  (let ((sub (substring text 0
                                        (org-tufte--take-width-prefix
                                         text (- budget used)))))
                    (unless (string-empty-p sub)
                      (push (paint sub face) parts))
                    (setq used budget)))))
            (when (<= ell-w max-width)
              (push (paint "…" last-face) parts))
            (apply #'concat (nreverse parts))))))))

;;; Section 3: Widened Org document cache and selective invalidation

(defun org-tufte--element-at (pos &optional context)
  "Return Org element at POS, using `org-element-context' if CONTEXT is non-nil."
  (save-match-data
    (save-excursion
      (goto-char pos)
      (if context (org-element-context) (org-element-at-point)))))

(defun org-tufte--scan-footnotes ()
  "Scan widened buffer for footnote definitions and references.
Return `(DEF-SPANS . REFS)'."
  (let ((defs (make-hash-table :test #'equal))
        (seen (make-hash-table :test #'equal))
        def-spans
        refs)
    (goto-char (point-min))
    (while (re-search-forward org-footnote-definition-re nil t)
      (let ((elem (org-tufte--element-at (match-beginning 0))))
        (when (eq (org-element-type elem) 'footnote-definition)
          (let* ((label (org-element-property :label elem))
                 (el-beg (org-element-property :begin elem))
                 (el-end (org-element-property :end elem)))
            (when (and label (not (gethash label defs)))
              (let ((raw (if-let* ((cb (org-element-property :contents-begin elem))
                                   (ce (org-element-property :contents-end elem)))
                             (progn
                               (save-excursion
                                 (save-match-data
                                   (font-lock-ensure el-beg ce)))
                               (buffer-substring cb ce))
                           "")))
                (puthash label (org-tufte--format-sidenote-body raw) defs)))
            (push (cons el-beg el-end) def-spans)
            (goto-char (max (point) el-end))))))
    (goto-char (point-min))
    (while (re-search-forward org-footnote-re nil t)
      (let* ((mb (match-beginning 0))
             (me (match-end 0))
             (m1 (match-string-no-properties 1))
             (inline-colon (match-beginning 2))
             (elem (org-tufte--element-at mb)))
        (when (and (memq (org-element-type elem) org-tufte--body-ref-types)
                   (not (org-element-lineage elem '(footnote-definition) t)))
          (let* ((lpre (buffer-substring-no-properties
                        (save-excursion (goto-char mb) (line-beginning-position)) mb))
                 (need-ctx (or inline-colon (string-search "~" lpre)
                               (string-search "=" lpre) (string-search "[[" lpre)))
                 (ctx (when need-ctx (org-tufte--element-at mb t))))
            (when (or (not need-ctx) (eq (org-element-type ctx) 'footnote-reference))
              (let* ((label (if ctx (org-element-property :label ctx) m1))
                     (inline-p (and ctx (eq (org-element-property :type ctx) 'inline)))
                     (ref-end (if ctx
                                  (- (org-element-property :end ctx)
                                     (or (org-element-property :post-blank ctx) 0))
                                me))
                     (prev-seen (and label (gethash label seen)))
                     body repeated-p undefined-p)
                (cond
                 (prev-seen
                  (setq repeated-p t
                        body (format "see note %s" label)))
                 (inline-p
                  (let ((raw (if-let* ((cb (org-element-property :contents-begin ctx))
                                       (ce (org-element-property :contents-end ctx)))
                                 (progn
                                   (save-excursion
                                     (save-match-data
                                       (font-lock-ensure (org-element-property :begin ctx)
                                                         (org-element-property :end ctx))))
                                   (buffer-substring cb ce))
                               "")))
                    (setq body (org-tufte--format-sidenote-body raw 'org-footnote))
                    (when label
                      (puthash label t seen)
                      (unless (gethash label defs) (puthash label body defs)))))
                 (t
                  (when label (puthash label t seen))
                  (if-let* ((def-body (and label (gethash label defs))))
                      (setq body def-body)
                    (setq body "(undefined)" undefined-p t))))
                (push (org-tufte--make-ref
                       :beg mb :end ref-end :label label :body body
                       :inline-p inline-p :repeated-p repeated-p :undefined-p undefined-p)
                      refs)
                (when (and ctx (> (org-element-property :end ctx) (point)))
                  (goto-char (org-element-property :end ctx)))))))))
    (cons (nreverse def-spans) (nreverse refs))))

(defun org-tufte--scan-structure ()
  "Scan widened buffer for footnote fold bounds and full-width spans.
Return `(FOLD-BOUNDS . FULLWIDTH-SPANS)'."
  (let (fold-bounds fullwidth-spans)
    (when (and (stringp org-footnote-section) (not (string-empty-p org-footnote-section)))
      (let ((re (concat "^\\*+[ \t]+" (regexp-quote org-footnote-section)
                        "\\(?:[ \t]*\\|$\\|[ \t]+:\\)")))
        (goto-char (point-min))
        (while (re-search-forward re nil t)
          (let ((el (org-tufte--element-at (match-beginning 0))))
            (when (and (eq (org-element-type el) 'headline)
                       (equal (org-element-property :raw-value el) org-footnote-section))
              (let ((sb (org-element-property :begin el))
                    (se (org-element-property :end el)))
                (when (or (= (org-element-property :level el) 1)
                          (save-match-data
                            (save-excursion
                              (goto-char sb)
                              (re-search-forward org-footnote-definition-re se t))))
                  (let ((fb (max (point-min) (1- sb)))
                        (fe (if (< se (point-max)) (1- se) se)))
                    (when (< fb fe) (push (cons fb fe) fold-bounds))))
                (goto-char (max (point) se))))))))
    (when (and (stringp org-tufte-fullwidth-class)
               (not (string-empty-p org-tufte-fullwidth-class)))
      (let ((case-fold-search t))
        (goto-char (point-min))
        (while (re-search-forward "^[ \t]*#\\+attr_html:" nil t)
          (let* ((mb (match-beginning 0))
                 (el (org-tufte--element-at mb))
                 (post-aff (org-element-property :post-affiliated el))
                 (el-end (org-element-property :end el)))
            (when (and post-aff (< mb post-aff)
                       (memq (org-element-type el) org-tufte--fullwidth-types)
                       (org-tufte--attr-has-class-p
                        (org-element-property :attr_html el) org-tufte-fullwidth-class))
              (let ((last-eol (save-excursion
                                (goto-char el-end)
                                (skip-chars-backward " \t\n")
                                (line-end-position))))
                (when (<= post-aff last-eol)
                  (push (cons (org-element-property :begin el) (cons post-aff last-eol))
                        fullwidth-spans))))
            (when (and el-end (> el-end (point))) (goto-char el-end))))))
    (cons (nreverse fold-bounds) (nreverse fullwidth-spans))))

(defun org-tufte--ensure-doc-cache ()
  "Return an up-to-date `org-tufte--doc' cache for the current buffer."
  (let ((tick (buffer-chars-modified-tick)))
    (if (and org-tufte--doc-cache (eql (org-tufte--doc-tick org-tufte--doc-cache) tick))
        org-tufte--doc-cache
      (save-excursion
        (save-restriction
          (widen)
          (let ((fn (org-tufte--scan-footnotes))
                (st (org-tufte--scan-structure)))
            (setq org-tufte--doc-cache
                  (org-tufte--make-doc
                   :tick tick :def-spans (car fn) :refs (cdr fn)
                   :fold-bounds (car st) :fullwidth-spans (cdr st)))))))))

(defun org-tufte--after-change (beg end old-len)
  "Selectively invalidate or shift the doc cache after edit [BEG, END].
OLD-LEN is the replaced character count."
  (when org-tufte--active
    (when-let* ((doc org-tufte--doc-cache))
      (let* ((pre-end (+ beg old-len))
             (delta (- (- end beg) old-len))
             (lb (save-excursion (goto-char beg) (line-beginning-position)))
             (le (save-excursion (goto-char end) (line-end-position)))
             (hit (lambda (a b) (and (<= beg b) (<= a pre-end))))
             (structural
              (or (save-excursion
                    (let ((case-fold-search t))
                      (goto-char lb)
                      (re-search-forward org-tufte--structural-change-re le t)))
                  (cl-some (lambda (s) (funcall hit (car s) (cdr s)))
                           (org-tufte--doc-def-spans doc))
                  (cl-some (lambda (r) (funcall hit (org-tufte--ref-beg r)
                                                (org-tufte--ref-end r)))
                           (org-tufte--doc-refs doc))
                  (cl-some (lambda (s)
                             (let ((fb (if (and (< (car s) (cdr s))
                                                (eq (char-after (car s)) ?\n))
                                           (1+ (car s))
                                         (car s))))
                               (funcall hit fb (cdr s))))
                           (org-tufte--doc-fold-bounds doc))
                  (cl-some (lambda (s) (funcall hit (car s) (cddr s)))
                           (org-tufte--doc-fullwidth-spans doc)))))
        (if structural
            (setq org-tufte--doc-cache nil)
          (unless (zerop delta)
            (dolist (spans (list (org-tufte--doc-def-spans doc)
                                 (org-tufte--doc-fold-bounds doc)))
              (dolist (s spans)
                (when (>= (car s) beg) (cl-incf (car s) delta))
                (when (>= (cdr s) beg) (cl-incf (cdr s) delta))))
            (dolist (r (org-tufte--doc-refs doc))
              (when (>= (org-tufte--ref-beg r) beg) (cl-incf (org-tufte--ref-beg r) delta))
              (when (>= (org-tufte--ref-end r) beg) (cl-incf (org-tufte--ref-end r) delta)))
            (dolist (s (org-tufte--doc-fullwidth-spans doc))
              (when (>= (car s) beg) (cl-incf (car s) delta))
              (when (>= (cadr s) beg) (cl-incf (cadr s) delta))
              (when (>= (cddr s) beg) (cl-incf (cddr s) delta))))
          (setf (org-tufte--doc-tick doc) (buffer-chars-modified-tick)))))
    (org-tufte--schedule-refresh)))

;;; Section 4: Plain overlay footnote folding

(defun org-tufte--point-in-fold-ov-p (pt ov)
  "Return non-nil if buffer position PT lies inside footnote fold overlay OV."
  (let* ((beg (overlay-start ov))
         (end (overlay-end ov))
         (entry (if (and (< beg end) (eq (char-after beg) ?\n)) (1+ beg) beg)))
    (and (<= entry pt) (<= pt end))))

(defun org-tufte--apply-footnote-folds (doc)
  "Synchronize plain footnote fold overlays from DOC."
  (save-restriction
    (widen)
    (remove-overlays (point-min) (point-max) 'org-tufte 'footnote-fold)
    (setq org-tufte--fold-overlays nil)
    (when org-tufte-fold-footnotes
      (let ((pts (if-let* ((wins (get-buffer-window-list (current-buffer) nil t)))
                     (mapcar #'window-point wins)
                   (list (point)))))
        (dolist (span (org-tufte--doc-fold-bounds doc))
          (let* ((ov (make-overlay (car span) (cdr span) nil t t))
                 (inside (cl-some (lambda (p) (org-tufte--point-in-fold-ov-p p ov)) pts)))
            (overlay-put ov 'category 'org-tufte--fold-category)
            (overlay-put ov 'invisible (unless inside org-tufte--invisibility-spec))
            (push ov org-tufte--fold-overlays)))))))

(defun org-tufte--sync-footnote-fold ()
  "Reveal or re-fold footnote overlays symmetrically based on cursor points."
  (when org-tufte--fold-overlays
    (setq org-tufte--fold-overlays
          (cl-remove-if-not #'overlay-buffer org-tufte--fold-overlays))
    (let ((pts (if-let* ((wins (get-buffer-window-list (current-buffer) nil t)))
                   (mapcar #'window-point wins)
                 (list (point))))
          refolded)
      (dolist (ov org-tufte--fold-overlays)
        (if (cl-some (lambda (p) (org-tufte--point-in-fold-ov-p p ov)) pts)
            (when (overlay-get ov 'invisible) (overlay-put ov 'invisible nil))
          (when (and org-tufte--doc-cache (not (overlay-get ov 'invisible)))
            (overlay-put ov 'invisible org-tufte--invisibility-spec)
            (setq refolded t))))
      (when refolded (org-tufte--schedule-refresh)))))

;;; Section 5: Window layout and margin lifecycle

(defun org-tufte--apply-window-layout (win)
  "Compute and apply Tufte margins for live window WIN.
Return the computed `org-tufte--layout'."
  (let* ((buf (window-buffer win))
         (margins (window-margins win))
         (cur-l (or (car margins) 0))
         (cur-r (or (cdr margins) 0))
         (ln-cols (if (buffer-local-value 'display-line-numbers buf)
                      (with-selected-window win
                        (ceiling (line-number-display-width 'columns)))
                    0))
         (avail (- (+ (window-body-width win) cur-l cur-r) ln-cols))
         (layout (org-tufte--compute-layout
                  avail org-tufte-prose-width org-tufte-min-sidenote-width))
         (want-l (org-tufte--layout-left layout))
         (want-r (org-tufte--layout-right-margin layout))
         (ml (and (> want-l 0) want-l))
         (mr (and (> want-r 0) want-r)))
    (unless (window-parameter win 'org-tufte-saved-min-margins)
      (let ((cur-mm (window-parameter win 'min-margins)))
        (set-window-parameter win 'org-tufte-saved-min-margins
                              (cons t (if (equal cur-mm '(0 . 0)) nil cur-mm)))))
    (unless (equal (window-parameter win 'min-margins) '(0 . 0))
      (set-window-parameter win 'min-margins '(0 . 0)))
    (set-window-parameter win 'org-tufte-owner buf)
    (set-window-parameter win 'org-tufte-layout layout)
    (unless (equal margins (cons ml mr))
      (set-window-margins win ml mr))
    layout))

(defun org-tufte--reap-overlays (buf &optional target-win)
  "Delete stale viewport overlays in BUF, plus those of TARGET-WIN if given."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (save-restriction
        (widen)
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when (memq (overlay-get ov 'org-tufte) '(sidenote bridge wrap-space))
            (let ((w (overlay-get ov 'window)))
              (when (or (and target-win (eq w target-win))
                        (not (window-live-p w))
                        (not (eq (window-buffer w) buf)))
                (delete-overlay ov)))))))))

(defun org-tufte--cleanup-window (win &optional reset-margins)
  "Restore saved `min-margins' and clear `org-tufte' parameters on WIN.
When RESET-MARGINS is non-nil, clear WIN's window margins."
  (when (window-live-p win)
    (when-let* ((saved (window-parameter win 'org-tufte-saved-min-margins)))
      (set-window-parameter win 'min-margins (cdr saved))
      (set-window-parameter win 'org-tufte-saved-min-margins nil))
    (dolist (param '(org-tufte-owner org-tufte-layout org-tufte-render-key
                     org-tufte-last-end org-tufte-unbridged-bol))
      (set-window-parameter win param nil))
    (when reset-margins (set-window-margins win nil nil))))

(defun org-tufte--on-window-buffer-change (frame-or-win)
  "Clean up windows on FRAME-OR-WIN that switched away from `org-tufte-mode'."
  (dolist (win (if (windowp frame-or-win)
                   (list frame-or-win)
                 (window-list frame-or-win 'no-minibuf)))
    (when-let* ((owner (window-parameter win 'org-tufte-owner)))
      (let ((cur-buf (window-buffer win)))
        (unless (eq cur-buf owner)
          (org-tufte--reap-overlays owner)
          (unless (buffer-local-value 'org-tufte--active cur-buf)
            (org-tufte--cleanup-window win)))))))

;;; Section 6: 4-stage viewport renderer and lean C split-bridge

(defun org-tufte--evil-editing-p ()
  "Return non-nil when Evil is active in an editing or selection state."
  (and (bound-and-true-p evil-local-mode)
       (not (memq (bound-and-true-p evil-state) '(normal motion operator)))))

(defun org-tufte--should-unbridge-p (pt split-pos)
  "Return non-nil if a bridged line at PT with SPLIT-POS should unbridge."
  (or (>= pt split-pos) (org-tufte--evil-editing-p)))

(defun org-tufte--extract-tail-spans (split-pos eol win)
  "Extract visible `(TEXT . FACE)' spans on [SPLIT-POS, EOL) for WIN."
  (let ((pos split-pos)
        (frame-cw (max 1 (frame-char-width (window-frame win))))
        spans)
    (while (< pos eol)
      (cond
       ((invisible-p pos)
        (setq pos (or (next-single-char-property-change pos 'invisible nil eol) eol)))
       ((when-let* ((comp (find-composition pos eol nil t)))
          (when (= (car comp) pos)
            (let* ((c (nth 2 comp))
                   (text (cond ((stringp c) c)
                               ((or (vectorp c) (listp c))
                                (concat (cl-remove-if-not #'characterp c)))
                               (t ""))))
              (unless (string-empty-p text)
                (push (cons text (get-char-property pos 'face win)) spans))
              (setq pos (min eol (max (1+ pos) (cadr comp))))
              t))))
       ((when-let* ((disp (get-char-property pos 'display win)))
          (let ((face (get-char-property pos 'face win))
                (next (or (next-single-char-property-change pos 'display nil eol) eol)))
            (cond
             ((stringp disp)
              (push (cons (substring-no-properties disp)
                          (or (get-text-property 0 'face disp) face))
                    spans))
             ((and (consp disp) (eq (car disp) 'space))
              (let* ((ws (plist-get (cdr disp) :width))
                     (cols (cond ((numberp ws) (max 0 (round ws)))
                                 ((and (consp ws) (numberp (car ws)))
                                  (max 0 (ceiling (car ws) frame-cw)))
                                 (t 1))))
                (when (> cols 0) (push (cons (make-string cols ?\s) face) spans)))))
            (setq pos (min eol (max (1+ pos) next)))
            t)))
       (t
        (let* ((next (min eol (next-char-property-change pos eol)))
               (comp (find-composition pos next nil t))
               (seg-end (if (and comp (> (car comp) pos)) (min next (car comp)) next)))
          (push (cons (buffer-substring-no-properties pos seg-end)
                      (get-char-property pos 'face win))
                spans)
          (setq pos (max (1+ pos) seg-end))))))
    (nreverse spans)))

(defun org-tufte--bridge-line (win layout bol eol &optional check-pt)
  "Bridge physical line [BOL, EOL) into WIN's right margin under LAYOUT.
When CHECK-PT lies on [BOL, EOL] and satisfies `org-tufte--should-unbridge-p',
leave the line unbridged and record it on WIN.  Return the overlay or nil."
  (let* ((bridge-split (max 1 (1- (org-tufte--layout-prose layout))))
         (tail-max (+ (org-tufte--layout-gutter layout)
                      (org-tufte--layout-sidenote layout)))
         (split-pos
          (save-excursion
            (let ((word-wrap nil) (truncate-lines t))
              (goto-char bol)
              (vertical-motion (cons bridge-split 0) win)
              (point)))))
    (when (and (> split-pos bol) (< split-pos eol))
      (if (and check-pt (<= bol check-pt) (<= check-pt eol)
               (org-tufte--should-unbridge-p check-pt split-pos))
          (progn (set-window-parameter win 'org-tufte-unbridged-bol bol) nil)
        (let* ((tail (org-tufte--flatten-display-tail
                      (org-tufte--extract-tail-spans split-pos eol win)
                      tail-max bridge-split tab-width))
               (ov (make-overlay split-pos eol)))
          (overlay-put ov 'category 'org-tufte--bridge-category)
          (overlay-put ov 'window win)
          (overlay-put ov 'display (list '(margin right-margin) (or tail "")))
          (overlay-put ov 'org-tufte-split-pos split-pos)
          (overlay-put ov 'org-tufte-line-bol bol)
          ov)))))

(defun org-tufte--render-bridges (win layout doc beg end)
  "Emit bridge overlays for full-width lines in [BEG, END] on WIN.
LAYOUT is the window's `org-tufte--layout' and DOC is the document cache.
Return a hash-table of bridged line `bol' positions."
  (let ((bridged (make-hash-table :test #'eql))
        (win-pt (window-point win)))
    (set-window-parameter win 'org-tufte-unbridged-bol nil)
    (when org-tufte-fullwidth-class
      (save-excursion
        (dolist (span (org-tufte--doc-fullwidth-spans doc))
          (let ((sb (max beg (cadr span)))
                (se (min end (cddr span))))
            (when (<= sb se)
              (goto-char sb)
              (beginning-of-line)
              (while (<= (point) se)
                (let ((bol (point)) (eol (line-end-position)))
                  (when (and (< bol eol) (not (invisible-p bol))
                             (org-tufte--bridge-line win layout bol eol win-pt))
                    (puthash bol t bridged))
                  (goto-char (if (< eol (point-max)) (1+ eol) (1+ se))))))))))
    bridged))

(defun org-tufte--scan-visual-rows (win start end bridged-bols)
  "Scan visual rows on WIN from START through END after bridging.
BRIDGED-BOLS is the hash-table of bridged physical line starts.
Return `(ROWS-VECTOR . BLOCKED-ROWS-HT)'."
  (let ((blocked (make-hash-table :test #'eql))
        (max-rows (+ org-tufte--lookback-lines (window-body-height win) 20))
        (idx 0)
        rows)
    (save-excursion
      (goto-char start)
      (vertical-motion 0 win)
      (let (done)
        (while (and (not done) (< idx max-rows) (<= (point) end))
          (when (and (< (point) (point-max)) (invisible-p (point)))
            (while (and (< (point) (point-max)) (invisible-p (point)))
              (goto-char (or (next-single-char-property-change (point) 'invisible)
                             (point-max))))
            (when (or (>= (point) (point-max)) (> (point) end))
              (setq done t)))
          (unless done
            (let* ((rbeg (point))
                   (bol (line-beginning-position))
                   (phys-eol (line-end-position))
                   (moved (vertical-motion 1 win))
                   (next-pt (point))
                   (rend (if (and (> moved 0) (> next-pt rbeg))
                             (min next-pt phys-eol)
                           phys-eol)))
              (push (vector rbeg rend phys-eol) rows)
              (when (gethash bol bridged-bols) (puthash idx t blocked))
              (cl-incf idx)
              (when (or (zerop moved) (<= next-pt rbeg) (>= rbeg (point-max)))
                (setq done t)))))))
    (cons (vconcat (nreverse rows)) blocked)))

(defun org-tufte--at-visible-eob-p (pos)
  "Return non-nil when no visible buffer text follows POS before `point-max'."
  (let ((p (min (point-max) (1+ pos))))
    (while (and (< p (point-max)) (invisible-p p))
      (setq p (or (next-single-char-property-change p 'invisible) (point-max))))
    (>= p (point-max))))

(defun org-tufte--row-anchor-bounds (win rbeg rend phys-eol)
  "Return safe end-of-row anchor `(BEG . END)' on [RBEG, REND] for WIN.
PHYS-EOL is the physical line end.  Anchoring at the visual row's safe end
keeps `after-string' overlays outside the preceding row's `word-wrap'
lookahead while avoiding invisible, `composition', and `display' spans."
  (let ((pos (if (= rend phys-eol) phys-eol rend)))
    ;; Walk back past trailing invisible characters before a wrap boundary
    ;; (e.g., an invisible `[[url][' prefix for row r+1) or an invisible PHYS-EOL.
    (when (or (< rend phys-eol) (invisible-p pos))
      (while (and (> pos rbeg) (invisible-p (1- pos)))
        (setq pos (1- pos))))
    ;; If POS itself is invisible (e.g., a fold starting at PHYS-EOL or an
    ;; invisible link prefix/suffix), step back to the start of the last
    ;; visible display/composition unit on [RBEG, POS).
    (when (and (> pos rbeg) (invisible-p pos))
      (let ((beg (1- pos)))
        (when-let* ((comp (find-composition beg pos nil t)))
          (when (< (car comp) pos)
            (setq beg (min beg (max rbeg (car comp))))))
        (when (get-text-property beg 'display)
          (when-let* ((ps (previous-single-property-change pos 'display nil rbeg)))
            (setq beg (min beg (max rbeg ps)))))
        (dolist (ov (overlays-at beg))
          (when (and (overlay-get ov 'display)
                     (let ((ow (overlay-get ov 'window)))
                       (or (null ow) (eq ow win))))
            (setq beg (min beg (max rbeg (overlay-start ov))))))
        (setq pos beg)))
    ;; Never split a composition or display unit spanning across POS.
    (when (and (> pos rbeg) (< pos phys-eol))
      (when-let* ((comp (find-composition (1- pos) (1+ pos) nil t)))
        (when (and (< (car comp) pos) (> (cadr comp) pos))
          (setq pos (max rbeg (car comp)))))
      (let ((d1 (get-text-property (1- pos) 'display))
            (d2 (get-text-property pos 'display)))
        (when (and d1 (eq d1 d2))
          (when-let* ((ps (previous-single-property-change pos 'display nil rbeg)))
            (setq pos (max rbeg ps)))))
      (dolist (ov (overlays-at (1- pos)))
        (when (and (overlay-get ov 'display)
                   (< (overlay-start ov) pos)
                   (> (overlay-end ov) pos)
                   (let ((ow (overlay-get ov 'window)))
                     (or (null ow) (eq ow win))))
          (setq pos (max rbeg (overlay-start ov))))))
    (cons pos pos)))

(defun org-tufte--render-sidenotes (win layout doc rows blocked win-start win-end)
  "Render sidenote overlays on WIN for DOC using ROWS and BLOCKED.
LAYOUT supplies column geometry; WIN-START and WIN-END bound overlays."
  (let* ((total-rows (length rows))
         (side-w (org-tufte--layout-sidenote layout))
         (pad (propertize (make-string (org-tufte--layout-gutter layout) ?\s)
                          'face 'default))
         (row-idx 0)
         notes)
    (when (> total-rows 0)
      (let ((scan-beg (aref (aref rows 0) 0))
            (scan-end (aref (aref rows (1- total-rows)) 1)))
        (dolist (ref (org-tufte--doc-refs doc))
          (let ((rb (org-tufte--ref-beg ref)))
            (when (and (>= rb scan-beg) (< rb scan-end) (not (invisible-p rb)))
              (while (and (< (1+ row-idx) total-rows)
                          (<= (aref (aref rows (1+ row-idx)) 0) rb))
                (cl-incf row-idx))
              (let* ((prefix (org-tufte--ref-prefix (org-tufte--ref-label ref)))
                     (body (org-tufte--ref-body ref))
                     (full (if (string-empty-p body) prefix (concat prefix " " body)))
                     (wrapped (org-tufte--wrap-text full side-w)))
                (when wrapped
                  (let ((styled (mapcar (lambda (l)
                                          (let ((copy (copy-sequence l)))
                                            (add-face-text-property 0 (length copy)
                                                                    'org-tufte-sidenote t copy)
                                            (add-face-text-property 0 (length copy)
                                                                    'default t copy)
                                            copy))
                                        wrapped)))
                    (add-face-text-property 0 (min (length prefix) (length (car styled)))
                                            'org-tufte-sidenote-number nil (car styled))
                    (push (cons row-idx styled) notes))))))))
      (when notes
        (cl-flet ((margin-str (s)
                    (propertize " " 'face 'default
                                'display (list '(margin right-margin) (concat pad s)))))
          (let* ((plan (org-tufte--place-sidenotes (nreverse notes) total-rows blocked))
                 (overflow (plist-get plan :eof-overflow)))
            (pcase-dolist (`(,ridx . ,line) (plist-get plan :placements))
              (let* ((row (aref rows ridx))
                     (rbeg (aref row 0))
                     (rend (aref row 1))
                     (phys-eol (aref row 2)))
                (when (and (>= rend win-start) (<= rbeg win-end))
                  (let* ((bounds (org-tufte--row-anchor-bounds win rbeg rend phys-eol))
                         (ov (make-overlay (car bounds) (cdr bounds))))
                    (overlay-put ov 'category 'org-tufte--sidenote-category)
                    (overlay-put ov 'window win)
                    (overlay-put ov 'after-string (margin-str line))))))
            (when overflow
              (let* ((last-row (aref rows (1- total-rows)))
                     (last-rend (aref last-row 1))
                     (last-eol (aref last-row 2)))
                (when (and (= last-rend last-eol)
                           (>= last-eol win-start)
                           (<= last-eol win-end)
                           (org-tufte--at-visible-eob-p last-eol))
                  (let* ((ovf-pos (if (invisible-p last-eol) (point-max) last-eol))
                         (nl (propertize "\n" 'face 'default))
                         (ov (make-overlay ovf-pos ovf-pos)))
                    (overlay-put ov 'category 'org-tufte--sidenote-category)
                    (overlay-put ov 'priority 4)
                    (overlay-put ov 'window win)
                    (overlay-put
                     ov 'after-string
                     (mapconcat (lambda (line)
                                  (if (string-empty-p line)
                                      nl
                                    (concat nl (margin-str line))))
                                overflow ""))))))))))))

(defun org-tufte--face-underlined-p (face)
  "Return non-nil when FACE specification enables underlining."
  (cond
   ((null face) nil)
   ((symbolp face)
    (and (facep face)
         (not (memq (face-attribute face :underline nil t)
                    '(nil unspecified)))))
   ((and (consp face) (keywordp (car face)))
    (let ((u (plist-get face :underline)))
      (and u (not (eq u 'unspecified)))))
   ((listp face)
    (cl-some #'org-tufte--face-underlined-p face))))

(defun org-tufte--hide-wrap-underlines (win rows win-start win-end)
  "Suppress dangling underline on trailing wrap spaces in ROWS on WIN.
Emacs `word-wrap' leaves the breaking space at the end of a wrapped visual
row, which shows as a 1-column trailing underline inside `org-link'.
WIN-START and WIN-END bound emitted overlays to the visible viewport."
  (dotimes (i (length rows))
    (let* ((row (aref rows i))
           (rbeg (aref row 0))
           (rend (aref row 1))
           (phys-eol (aref row 2)))
      (when (and (< rend phys-eol) (>= rend win-start) (<= rbeg win-end))
        (let ((end rend))
          (while (and (> end rbeg) (invisible-p (1- end)))
            (setq end (1- end)))
          (when (and (> end rbeg)
                     (eq (char-before end) ?\s)
                     (org-tufte--face-underlined-p
                      (get-char-property (1- end) 'face win)))
            (let ((beg (1- end)))
              (while (and (> beg rbeg)
                          (eq (char-before beg) ?\s)
                          (not (invisible-p (1- beg))))
                (setq beg (1- beg)))
              (let ((ov (make-overlay beg end)))
                (overlay-put ov 'category 'org-tufte--wrap-space-category)
                (overlay-put ov 'window win)))))))))

(defun org-tufte--refresh-window (win doc &optional force)
  "Refresh viewport overlays on live window WIN using DOC.
When FORCE is non-nil, bypass the memoized render key."
  (when (and (window-live-p win) (eq (window-buffer win) (current-buffer)))
    (let* ((buf (current-buffer))
           (layout (org-tufte--apply-window-layout win))
           (ws (window-start win))
           (we (window-end win t))
           (base-key (list buf ws we layout (org-tufte--doc-tick doc)
                           (buffer-chars-modified-tick) (point-min) (point-max)))
           (rkey (cons (window-parameter win 'org-tufte-unbridged-bol) base-key)))
      (if (and (not force) (equal rkey (window-parameter win 'org-tufte-render-key)))
          (org-tufte--reap-overlays buf)
        (org-tufte--reap-overlays buf win)
        (if (eq (org-tufte--layout-mode layout) 'tufte)
            (let ((lookback (save-excursion
                              (goto-char ws)
                              (vertical-motion (- org-tufte--lookback-lines) win)
                              (point))))
              (font-lock-ensure lookback we)
              (let* ((bridged (org-tufte--render-bridges win layout doc lookback we))
                     (scan (org-tufte--scan-visual-rows win lookback we bridged)))
                (org-tufte--hide-wrap-underlines win (car scan) ws we)
                (org-tufte--render-sidenotes win layout doc (car scan) (cdr scan) ws we)))
          (font-lock-ensure ws we)
          (let ((scan (org-tufte--scan-visual-rows
                       win ws we (make-hash-table :test #'eql))))
            (org-tufte--hide-wrap-underlines win (car scan) ws we)))
        (set-window-parameter win 'org-tufte-last-end we)
        (set-window-parameter
         win 'org-tufte-render-key
         (cons (window-parameter win 'org-tufte-unbridged-bol) base-key))))))

;;; Section 7: Editing hooks, idle scheduler, and mode lifecycle

(defun org-tufte--sync-active-bridge (win)
  "Synchronously unbridge or re-slice the active full-width line on WIN."
  (let ((layout (window-parameter win 'org-tufte-layout)))
    (when (and org-tufte-fullwidth-class layout
               (eq (org-tufte--layout-mode layout) 'tufte))
      (let ((pt (point))
            (cur-bol (line-beginning-position))
            (cur-eol (line-end-position))
            (prev-bol (window-parameter win 'org-tufte-unbridged-bol)))
        (cl-flet ((rebridge (target-bol check-pt)
                    (save-excursion
                      (goto-char (min (point-max) (max (point-min) target-bol)))
                      (let ((bol (line-beginning-position))
                            (eol (line-end-position)))
                        (if (and org-tufte--doc-cache
                                 (not (cl-some (lambda (s)
                                                 (and (<= (cadr s) bol) (<= bol (cddr s))))
                                               (org-tufte--doc-fullwidth-spans
                                                org-tufte--doc-cache))))
                            (set-window-parameter win 'org-tufte-unbridged-bol nil)
                          (when (or (org-tufte--bridge-line win layout bol eol check-pt)
                                    (null check-pt))
                            (set-window-parameter win 'org-tufte-unbridged-bol nil)
                            (set-window-parameter win 'org-tufte-render-key nil)
                            (org-tufte--schedule-refresh)))))))
          ;; Re-slice a previously unbridged line when point left it.
          (when (and prev-bol (/= prev-bol cur-bol))
            (rebridge prev-bol nil)
            (setq prev-bol nil))
          ;; Unbridge current line or re-slice it when leaving tail/Insert state.
          (if-let* ((cur-ov (cl-find-if
                             (lambda (ov)
                               (and (eq (overlay-get ov 'org-tufte) 'bridge)
                                    (eq (overlay-get ov 'window) win)))
                             (overlays-in cur-bol cur-eol))))
              (when (org-tufte--should-unbridge-p
                     pt (overlay-get cur-ov 'org-tufte-split-pos))
                (delete-overlay cur-ov)
                (set-window-parameter win 'org-tufte-unbridged-bol cur-bol)
                (set-window-parameter win 'org-tufte-render-key nil)
                (org-tufte--schedule-refresh))
            (when (and prev-bol (= prev-bol cur-bol) (not (org-tufte--evil-editing-p)))
              (rebridge cur-bol pt))))))))

(defun org-tufte--post-command ()
  "Run lightweight O(1) synchronization after each command."
  (when org-tufte--active
    (org-tufte--sync-footnote-fold)
    (let ((win (selected-window)))
      (when (and (window-live-p win) (eq (window-buffer win) (current-buffer)))
        (org-tufte--sync-active-bridge win)
        (let ((cur-end (window-end win)))
          (when (or (and cur-end
                         (not (eql cur-end (window-parameter win 'org-tufte-last-end))))
                    (memq this-command
                          '(evil-close-fold evil-open-fold evil-close-folds
                            evil-open-folds evil-toggle-fold org-overview
                            org-fold-hide-subtree org-fold-show-subtree
                            org-fold-show-all)))
            (set-window-parameter win 'org-tufte-last-end cur-end)
            (set-window-parameter win 'org-tufte-render-key nil)
            (org-tufte--schedule-refresh)))))))

(defun org-tufte--on-fold-change (&rest _)
  "Invalidate viewport render keys and schedule refresh after Org folding."
  (when org-tufte--active
    (dolist (win (get-buffer-window-list (current-buffer) nil t))
      (set-window-parameter win 'org-tufte-render-key nil))
    (org-tufte--schedule-refresh)))

(defun org-tufte--schedule-refresh (&rest _)
  "Schedule a debounced idle refresh for the current buffer."
  (when org-tufte--active
    (when (timerp org-tufte--idle-timer) (cancel-timer org-tufte--idle-timer))
    (let ((buf (current-buffer)))
      (setq org-tufte--idle-timer
            (run-with-idle-timer
             org-tufte--idle-delay nil
             (lambda ()
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (setq org-tufte--idle-timer nil)
                   (when org-tufte--active (org-tufte-refresh))))))))))

(defun org-tufte--on-window-size-change (win)
  "Update margins and schedule overlay refresh after a size change on WIN."
  (when (and org-tufte--active (window-live-p win)
             (eq (window-buffer win) (current-buffer)))
    (org-tufte--apply-window-layout win)
    (org-tufte--schedule-refresh)))

(defun org-tufte--on-window-scroll (win _start)
  "Schedule viewport refresh after scrolling WIN."
  (when (and org-tufte--active (window-live-p win))
    (org-tufte--schedule-refresh)))

(defun org-tufte--on-line-numbers-change ()
  "Recompute window margins after toggling `display-line-numbers-mode'."
  (when org-tufte--active
    (dolist (win (get-buffer-window-list (current-buffer) nil t))
      (org-tufte--apply-window-layout win))
    (org-tufte--schedule-refresh)))

(defconst org-tufte--local-hooks
  `((window-size-change-functions . ,#'org-tufte--on-window-size-change)
    (window-scroll-functions . ,#'org-tufte--on-window-scroll)
    (after-change-functions . ,#'org-tufte--after-change)
    (post-command-hook . ,#'org-tufte--post-command)
    (display-line-numbers-mode-hook . ,#'org-tufte--on-line-numbers-change)
    (org-cycle-hook . ,#'org-tufte--on-fold-change)
    (org-fold-reveal-start-hook . ,#'org-tufte--on-fold-change)
    (change-major-mode-hook . ,#'org-tufte--disable)
    (kill-buffer-hook . ,#'org-tufte--on-kill-buffer)
    (clone-indirect-buffer-hook . ,#'org-tufte--on-clone-indirect))
  "Buffer-local hook pairs installed while `org-tufte-mode' is active.")

(defun org-tufte--teardown-buffer ()
  "Clear buffer-local hooks, overlays, and saved state for `org-tufte-mode'."
  (dolist (h org-tufte--local-hooks) (remove-hook (car h) (cdr h) t))
  (remove-from-invisibility-spec org-tufte--invisibility-spec)
  (save-restriction
    (widen)
    (dolist (kind '(footnote-fold sidenote bridge wrap-space))
      (remove-overlays (point-min) (point-max) 'org-tufte kind)))
  (when org-tufte--saved-visual-line
    (visual-line-mode -1)
    (setq org-tufte--saved-visual-line nil))
  (when org-tufte--saved-state
    (buffer-local-restore-state org-tufte--saved-state)
    (setq org-tufte--saved-state nil))
  (setq org-tufte--fold-overlays nil
        org-tufte--suspended-modes nil
        org-tufte--doc-cache nil
        org-tufte--active nil
        org-tufte-mode nil))

(defun org-tufte--on-clone-indirect ()
  "Strip inherited `org-tufte-mode' state from a newly cloned indirect buffer."
  (when org-tufte--active
    (setq org-tufte--idle-timer nil)
    (org-tufte--teardown-buffer)))

(defun org-tufte--on-kill-buffer ()
  "Tear down `org-tufte-mode' cleanly when the buffer is killed."
  (org-tufte--disable t))

(defun org-tufte--enable ()
  "Initialize `org-tufte-mode' in the current Org buffer."
  (if org-tufte--active
      (org-tufte-refresh)
    ;; Suspend writeroom-mode FIRST so it restores mode-line and
    ;; visual-fill-column-mode before we inspect or save local chrome.
    (setq org-tufte--suspended-modes nil)
    (dolist (mode '(writeroom-mode visual-fill-column-mode))
      (when (and (boundp mode) (symbol-value mode) (fboundp mode))
        (funcall mode -1)
        (push mode org-tufte--suspended-modes)))
    (setq org-tufte--saved-state
          (nconc (buffer-local-set-state flymake-autoresize-margins nil)
                 (when (memq 'mode-line org-tufte-hidden-chrome)
                   (buffer-local-set-state mode-line-format nil))
                 (when (memq 'line-numbers org-tufte-hidden-chrome)
                   (buffer-local-set-state display-line-numbers nil))))
    (setq org-tufte--saved-visual-line (not visual-line-mode))
    (unless visual-line-mode (visual-line-mode 1))
    (setq org-tufte--active t)
    (cl-incf org-tufte--active-buffer-count)
    (when (= org-tufte--active-buffer-count 1)
      (add-hook 'window-buffer-change-functions #'org-tufte--on-window-buffer-change))
    (dolist (h org-tufte--local-hooks) (add-hook (car h) (cdr h) nil t))
    (add-to-invisibility-spec org-tufte--invisibility-spec)
    (org-tufte-refresh t)))

(defun org-tufte--disable (&optional skip-restore-modes)
  "Tear down `org-tufte-mode' in the current buffer.
When SKIP-RESTORE-MODES is non-nil, do not re-enable suspended modes."
  (when org-tufte--active
    (let ((buf (current-buffer))
          (suspended org-tufte--suspended-modes))
      (when (timerp org-tufte--idle-timer)
        (cancel-timer org-tufte--idle-timer)
        (setq org-tufte--idle-timer nil))
      (org-tufte--teardown-buffer)
      (dolist (win (window-list-1 nil nil t))
        (let ((showing (eq (window-buffer win) buf)))
          (when (or showing (eq (window-parameter win 'org-tufte-owner) buf))
            (org-tufte--cleanup-window win showing))))
      (setq org-tufte--active-buffer-count
            (max 0 (1- org-tufte--active-buffer-count)))
      (when (zerop org-tufte--active-buffer-count)
        (remove-hook 'window-buffer-change-functions
                     #'org-tufte--on-window-buffer-change))
      (unless skip-restore-modes
        (dolist (mode suspended)
          (when (fboundp mode) (funcall mode 1)))))))

;;;###autoload
(defun org-tufte-refresh (&optional force)
  "Refresh `org-tufte-mode' layout, footnote folds, and viewport overlays.
With prefix argument FORCE, rebuild the document cache and redraw all
windows displaying the current buffer."
  (interactive "P")
  (when org-tufte--active
    (let ((was-dirty (or force (null org-tufte--doc-cache))))
      (when force (setq org-tufte--doc-cache nil))
      (let ((doc (org-tufte--ensure-doc-cache)))
        (when (or was-dirty
                  (and org-tufte-fold-footnotes
                       (org-tufte--doc-fold-bounds doc)
                       (null org-tufte--fold-overlays)))
          (org-tufte--apply-footnote-folds doc))
        (dolist (win (get-buffer-window-list (current-buffer) nil t))
          (org-tufte--refresh-window win doc force))))))

;;;###autoload
(define-minor-mode org-tufte-mode
  "Toggle Tufte-style column layout and right-margin sidenotes in Org."
  :lighter " Tufte"
  :group 'org-tufte
  (if org-tufte-mode
      (if (derived-mode-p 'org-mode)
          (org-tufte--enable)
        (setq org-tufte-mode nil)
        (user-error "Mode `org-tufte-mode' can only be enabled in Org buffers"))
    (org-tufte--disable)))

(provide 'org-tufte-mode)
;;; org-tufte-mode.el ends here
