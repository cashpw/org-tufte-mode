;;; org-tufte-mode-test.el --- Tests for org-tufte-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Cash Prokop-Weaver
;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Layer 1 (pure unit + property) and Layer 2 (Org 9.7.11 / 10.0 buffer
;; integration) ERT test suite for `org-tufte-mode'.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'ert-x)
(require 'org)
(require 'org-footnote)
(require 'org-tufte-mode)

(defvar evil-local-mode)
(defvar evil-state)
(defvar flymake-autoresize-margins)

;;; Layer 1: Pure unit and property tests

(ert-deftest org-tufte-test-compute-layout-property-sweep ()
  "Sweep layout inputs and assert width conservation and floor invariants."
  (dolist (target '(0 10 20 30 55 70 100))
    (dolist (min-side '(nil 0 10 15 30 36))
      (let ((clamped-min (when min-side (max 10 min-side))))
        (dotimes (i 240)
          (let* ((avail (1+ i))
                 (l (org-tufte--compute-layout avail target min-side))
                 (mode (org-tufte--layout-mode l))
                 (left (org-tufte--layout-left l))
                 (prose (org-tufte--layout-prose l))
                 (gutter (org-tufte--layout-gutter l))
                 (side (org-tufte--layout-sidenote l))
                 (rm (org-tufte--layout-right-margin l)))
            (should (> prose 0))
            (should (>= left 0))
            (should (>= rm 0))
            (should (= (+ left prose rm) avail))
            (if (eq mode 'tufte)
                (progn
                  (should clamped-min)
                  (should (>= prose 20))
                  (should (>= gutter 4))
                  (should (>= side clamped-min))
                  (should (>= left 2))
                  (should (>= (- rm gutter side) 2)))
              (should (eq mode 'collapsed))
              (should (= gutter 0))
              (should (= side 0)))))))))

(ert-deftest org-tufte-test-compute-layout-golden-and-regressions ()
  "Verify golden column layouts and Critic P1-4 / P1-7 edge cases."
  ;; W = 80 -> collapsed 5 | 70 | 5.
  (let ((l (org-tufte--compute-layout 80 70 30)))
    (should (eq (org-tufte--layout-mode l) 'collapsed))
    (should (= (org-tufte--layout-left l) 5))
    (should (= (org-tufte--layout-prose l) 70))
    (should (= (org-tufte--layout-right-margin l) 5)))
  ;; W = 99 -> collapses just below 100.
  (should (eq (org-tufte--layout-mode (org-tufte--compute-layout 99 70 30)) 'collapsed))
  ;; W = 100 -> 2 | 60 | 38 (gutter 6, sidenote 30, fullwidth 96).
  (let ((l (org-tufte--compute-layout 100 70 30)))
    (should (eq (org-tufte--layout-mode l) 'tufte))
    (should (= (org-tufte--layout-left l) 2))
    (should (= (org-tufte--layout-prose l) 60))
    (should (= (org-tufte--layout-gutter l) 6))
    (should (= (org-tufte--layout-sidenote l) 30))
    (should (= (org-tufte--layout-right-margin l) 38))
    (should (= (org-tufte--layout-fullwidth l) 96)))
  ;; W = 120 -> 4 | 70 | 46 (gutter 7, sidenote 35, fullwidth 112).
  (let ((l (org-tufte--compute-layout 120 70 30)))
    (should (eq (org-tufte--layout-mode l) 'tufte))
    (should (= (org-tufte--layout-left l) 4))
    (should (= (org-tufte--layout-prose l) 70))
    (should (= (org-tufte--layout-gutter l) 7))
    (should (= (org-tufte--layout-sidenote l) 35))
    (should (= (org-tufte--layout-right-margin l) 46)))
  ;; W = 160 -> 24 | 70 | 66.
  (let ((l (org-tufte--compute-layout 160 70 30)))
    (should (eq (org-tufte--layout-mode l) 'tufte))
    (should (= (org-tufte--layout-left l) 24))
    (should (= (org-tufte--layout-prose l) 70))
    (should (= (org-tufte--layout-right-margin l) 66)))
  ;; Critic regressions: small target-prose or avail=0 never violate invariants.
  (should (eq (org-tufte--layout-mode (org-tufte--compute-layout 120 30 15)) 'collapsed))
  (should (eq (org-tufte--layout-mode (org-tufte--compute-layout 99 55 30)) 'collapsed))
  (let ((l0 (org-tufte--compute-layout 0 0 0)))
    (should (= (org-tufte--layout-prose l0) 1))
    (should (= (+ (org-tufte--layout-left l0)
                  (org-tufte--layout-prose l0)
                  (org-tufte--layout-right-margin l0))
               1))))

(ert-deftest org-tufte-test-format-sidenote-body ()
  "Verify link collapsing, literal escaping, and whitespace normalization."
  (should (equal (org-tufte--format-sidenote-body "[[id:uuid-1][Write to think]]")
                 "Write to think"))
  (should (equal (org-tufte--format-sidenote-body "See [[https://a.com][Site]] and [[https://b.com]].")
                 "See Site and https://b.com."))
  (should (equal (org-tufte--format-sidenote-body "[[https://a.com][A & B \\1 \\&]]")
                 "A & B \\1 \\&"))
  (should (equal (org-tufte--format-sidenote-body "  Line one\n\t  line two  \n")
                 "Line one line two"))
  (should (equal (org-tufte--format-sidenote-body "") ""))
  (should (equal (org-tufte--format-sidenote-body nil) "")))

(ert-deftest org-tufte-test-wrap-text-strict-width ()
  "Verify strict `string-width' bounds across URLs, CJK, kinsoku, emoji, and caps."
  ;; Empty input.
  (should (null (org-tufte--wrap-text "" 30)))
  ;; Unbreakable 90-char URL with leading number prefix.
  (let* ((url (concat "1. https://example.com/" (make-string 70 ?a)))
         (lines (org-tufte--wrap-text url 20)))
    (should (> (length lines) 4))
    (should (string-prefix-p "1. https://" (car lines)))
    (dolist (l lines) (should (<= (string-width l) 20))))
  ;; CJK kinsoku punctuation (where `string-fill' overflows).
  (let ((lines (org-tufte--wrap-text "あああああああああ。いいいいいいいいい。" 18)))
    (should (>= (length lines) 2))
    (dolist (l lines) (should (<= (string-width l) 18))))
  ;; Odd width with CJK double-width chars.
  (let ((lines (org-tufte--wrap-text "1. 中文测试中文测试中文测试中文" 15)))
    (should (>= (length lines) 2))
    (dolist (l lines) (should (<= (string-width l) 15))))
  ;; Unspaced wide emoji.
  (let ((lines (org-tufte--wrap-text "a 🚀🚀🚀🚀🚀🚀🚀🚀🚀🚀🚀 b" 15)))
    (should (>= (length lines) 2))
    (dolist (l lines) (should (<= (string-width l) 15))))
  ;; Max-lines truncation appends ellipsis while staying within width.
  (let* ((long (mapconcat #'number-to-string (number-sequence 1 100) " word "))
         (lines (org-tufte--wrap-text long 15 20)))
    (should (= (length lines) 20))
    (should (string-suffix-p "…" (car (last lines))))
    (dolist (l lines) (should (<= (string-width l) 15)))))

(ert-deftest org-tufte-test-attr-has-class-p ()
  "Verify quote-stripping, case-insensitive key, exact token `:class' matching."
  (should (org-tufte--attr-has-class-p ":class fullwidth" "fullwidth"))
  (should (org-tufte--attr-has-class-p ":class \"a fullwidth b\"" "fullwidth"))
  (should (org-tufte--attr-has-class-p ":class 'a fullwidth b'" "fullwidth"))
  (should (org-tufte--attr-has-class-p ":class foo fullwidth bar :id t1" "fullwidth"))
  (should (org-tufte--attr-has-class-p ":id t1 :CLASS fullwidth" "fullwidth"))
  (should (org-tufte--attr-has-class-p '(":id t1" ":class fullwidth") "fullwidth"))
  (should-not (org-tufte--attr-has-class-p ":class fullwidth-extra" "fullwidth"))
  (should-not (org-tufte--attr-has-class-p ":my-class fullwidth" "fullwidth"))
  (should-not (org-tufte--attr-has-class-p ":id fullwidth" "fullwidth"))
  (should-not (org-tufte--attr-has-class-p nil "fullwidth"))
  (should-not (org-tufte--attr-has-class-p ":class fullwidth" nil)))

(ert-deftest org-tufte-test-place-sidenotes ()
  "Verify collision stacking, 1-row spacing, blocked rows, and EOF overflow."
  ;; 3 notes anchored on row 0: 1-row gap between notes.
  (let* ((notes '((0 "1. a" "b") (0 "2. c") (0 "3. d" "e")))
         (plan (org-tufte--place-sidenotes notes 10 nil))
         (pl (plist-get plan :placements)))
    (should (equal pl '((0 . "1. a") (1 . "b") (3 . "2. c") (5 . "3. d") (6 . "e"))))
    (should (null (plist-get plan :eof-overflow))))
  ;; Multi-line note skips blocked full-width rows without splitting across them.
  (let* ((notes '((0 "1. a" "b" "c") (1 "2. d")))
         (plan (org-tufte--place-sidenotes notes 10 '(2 3 4)))
         (pl (plist-get plan :placements)))
    (should (equal pl '((5 . "1. a") (6 . "b") (7 . "c") (9 . "2. d"))))
    (should (null (plist-get plan :eof-overflow))))
  ;; Footnote inside blocked rows at EOF overflows cleanly (Critic P1-3).
  (let* ((notes '((2 "1. inside" "table") (3 "2. second")))
         (plan (org-tufte--place-sidenotes notes 5 '(0 1 2 3 4))))
    (should (null (plist-get plan :placements)))
    (should (equal (plist-get plan :eof-overflow)
                   '("1. inside" "table" "" "2. second")))))

(ert-deftest org-tufte-test-flatten-display-tail ()
  "Verify display-tail flattening, face preservation, tabs, and CJK bounds."
  ;; Fits without truncation and keeps faces.
  (let ((res (org-tufte--flatten-display-tail
              '(("foo" . bold) ("bar" . italic)) 10)))
    (should (equal res "foobar"))
    (should (eq (get-text-property 0 'face res) 'bold))
    (should (eq (get-text-property 3 'face res) 'italic)))
  ;; Truncation respects CJK double-width boundary.
  (let ((res (org-tufte--flatten-display-tail
              '(("abc" . bold) ("日日日" . nil)) 5)))
    (should (<= (string-width res) 5))
    (should (equal res "abc…"))
    (should (eq (get-text-property 0 'face res) 'bold)))
  (let ((res (org-tufte--flatten-display-tail
              '(("abc" . bold) ("日日日" . nil)) 6)))
    (should (<= (string-width res) 6))
    (should (equal res "abc日…")))
  ;; Tab expansion honors start-col and tab-width.
  (let ((res (org-tufte--flatten-display-tail '(("\tX" . nil)) 10 6 8)))
    (should (equal res "  X"))))

;;; Layer 2: Buffer integration tests (Org 9.7.11 and Org 10.0)

(ert-deftest org-tufte-test-ref-prefix ()
  "Verify margin prefixes for numeric, named, and anonymous labels."
  (should (equal (org-tufte--ref-prefix "1") "1."))
  (should (equal (org-tufte--ref-prefix "3") "3."))
  (should (equal (org-tufte--ref-prefix "42") "42."))
  (should (equal (org-tufte--ref-prefix "alpha") "alpha:"))
  (should (equal (org-tufte--ref-prefix "fn-1") "fn-1:"))
  (should (equal (org-tufte--ref-prefix nil) "·"))
  (should (equal (org-tufte--ref-prefix "") "·")))

(ert-deftest org-tufte-test-face-underlined-p ()
  "Verify underline detection for symbols, plists, and face lists."
  (should (org-tufte--face-underlined-p 'org-link))
  (should (org-tufte--face-underlined-p '(:underline t)))
  (should (org-tufte--face-underlined-p '(shadow org-link)))
  (should-not (org-tufte--face-underlined-p nil))
  (should-not (org-tufte--face-underlined-p 'default))
  (should-not (org-tufte--face-underlined-p '(:underline nil)))
  (should-not (org-tufte--face-underlined-p '(:foreground "gray"))))

(ert-deftest org-tufte-test-scan-all-footnote-forms-and-decoys ()
  "Verify out-of-order, named, inline, anonymous, repeated, undefined, empty, and decoys."
  (ert-with-test-buffer (:name "fn-forms")
    (insert
     (concat
      "#+title: [fn:title]\n"
      "# comment [fn:comment]\n"
      "* Heading [fn:3]\n"
      "Para [fn:1] and [fn:alpha] and [fn:inl:inline [[https://x.com][link]]] and "
      "[fn::anon note] and repeat [fn:3] and [fn:missing] and [fn:empty].\n"
      "Code ~[fn:code]~ and =[fn:verb]= ignored.\n"
      "#+begin_src text\n"
      "[fn:src] decoy\n"
      "#+end_src\n"
      "#+begin_example\n"
      "[fn:example] decoy\n"
      "#+end_example\n\n"
      "* Footnotes\n\n"
      "[fn:1] First note referencing [fn:nested].\n\n"
      "[fn:3] Third note placed first.\n\n"
      "[fn:alpha] Named [[id:abc][alpha]] note.\n\n"
      "[fn:empty] \n"))
    (org-mode)
    (let* ((doc (org-tufte--ensure-doc-cache))
           (refs (org-tufte--doc-refs doc)))
      (should (= (length refs) 8))
      ;; 0: out-of-order [fn:3]
      (should (equal (org-tufte--ref-label (nth 0 refs)) "3"))
      (should (equal (org-tufte--ref-prefix (org-tufte--ref-label (nth 0 refs))) "3."))
      (should (equal (org-tufte--ref-body (nth 0 refs)) "Third note placed first."))
      ;; 1: [fn:1]
      (should (equal (org-tufte--ref-label (nth 1 refs)) "1"))
      (should (equal (org-tufte--ref-body (nth 1 refs))
                     "First note referencing [fn:nested]."))
      ;; 2: [fn:alpha]
      (should (equal (org-tufte--ref-label (nth 2 refs)) "alpha"))
      (should (equal (org-tufte--ref-prefix (org-tufte--ref-label (nth 2 refs))) "alpha:"))
      (should (equal (org-tufte--ref-body (nth 2 refs)) "Named alpha note."))
      ;; 3: [fn:inl:...]
      (should (equal (org-tufte--ref-label (nth 3 refs)) "inl"))
      (should (org-tufte--ref-inline-p (nth 3 refs)))
      (should (equal (org-tufte--ref-body (nth 3 refs)) "inline link"))
      ;; 4: [fn::...]
      (should (null (org-tufte--ref-label (nth 4 refs))))
      (should (equal (org-tufte--ref-prefix (org-tufte--ref-label (nth 4 refs))) "·"))
      (should (equal (org-tufte--ref-body (nth 4 refs)) "anon note"))
      ;; 5: repeated [fn:3]
      (should (equal (org-tufte--ref-label (nth 5 refs)) "3"))
      (should (org-tufte--ref-repeated-p (nth 5 refs)))
      (should (equal (org-tufte--ref-body (nth 5 refs)) "see note 3"))
      ;; 6: undefined [fn:missing]
      (should (equal (org-tufte--ref-label (nth 6 refs)) "missing"))
      (should (org-tufte--ref-undefined-p (nth 6 refs)))
      (should (equal (org-tufte--ref-body (nth 6 refs)) "(undefined)"))
      ;; 7: empty [fn:empty]
      (should (equal (org-tufte--ref-label (nth 7 refs)) "empty"))
      (should (equal (org-tufte--ref-body (nth 7 refs)) "")))))

(ert-deftest org-tufte-test-scan-fullwidth-dedup-and-exclusions ()
  "Verify fullwidth scanning restricts types, deduplicates attrs, and skips decoys."
  (ert-with-test-buffer (:name "fw-scan")
    (insert
     (concat
      "#+attr_html: :id t1\n"
      "#+attr_html: :class fullwidth\n"
      "| a | b |\n"
      "| 1 | 2 |\n\n"
      "#+attr_html: :class fullwidth\n"
      "A paragraph must NOT be bridged.\n\n"
      "#+attr_html: :class fullwidth\n"
      "#+begin_src org\n"
      "#+attr_html: :class fullwidth\n"
      "| inside | src |\n"
      "#+end_src\n\n"
      "#+attr_html: :class fullwidth-other\n"
      "| no | match |\n"))
    (org-mode)
    (let* ((doc (org-tufte--ensure-doc-cache))
           (spans (org-tufte--doc-fullwidth-spans doc)))
      ;; Exactly 2 spans: the table and the src-block (no duplicate, no paragraph).
      (should (= (length spans) 2))
      (should (string-prefix-p "| a | b |"
                               (buffer-substring-no-properties
                                (cadr (nth 0 spans)) (cddr (nth 0 spans)))))
      (should (string-prefix-p "#+begin_src org"
                               (buffer-substring-no-properties
                                (cadr (nth 1 spans)) (cddr (nth 1 spans))))))))

(ert-deftest org-tufte-test-narrowed-scan-and-teardown ()
  "Verify widened footnote resolution and zero-leak teardown when narrowed."
  (ert-with-test-buffer (:name "narrowed")
    (insert "* Section\nProse with note.[fn:1]\n\n* Footnotes\n\n[fn:1] Hidden def.\n")
    (org-mode)
    (goto-char (point-min))
    (org-narrow-to-subtree)
    (org-tufte-mode 1)
    (unwind-protect
        (let* ((doc (org-tufte--ensure-doc-cache))
               (ref (car (org-tufte--doc-refs doc))))
          (should ref)
          (should (equal (org-tufte--ref-body ref) "Hidden def."))
          (should (= (length org-tufte--fold-overlays) 1)))
      (org-tufte-mode -1))
    (widen)
    (should-not (cl-some (lambda (ov) (overlay-get ov 'org-tufte))
                         (overlays-in (point-min) (point-max))))
    (should-not (memq 'org-tufte-footnotes buffer-invisibility-spec))))

(ert-deftest org-tufte-test-selective-invalidation-and-5k-perf ()
  "Verify 0-rebuild prose edits with offset shifting and < 100 ms 5k-line scan."
  (ert-with-test-buffer (:name "perf-5k")
    (insert "* Top\nOrdinary prose line here.\n\n")
    (dotimes (i 100)
      (insert (format "* Section %d\n" (1+ i)))
      (dotimes (_ 48)
        (insert "Regular body text without footnotes or attributes.\n"))
      (insert (format "Reference here.[fn:%d]\n" (1+ i))))
    (insert "\n* Footnotes\n\n")
    (dotimes (i 100)
      (insert (format "[fn:%d] Definition number %d.\n" (1+ i) (1+ i))))
    (org-mode)
    (org-tufte-mode 1)
    (unwind-protect
        (progn
          ;; Cold rebuild benchmark on > 5,000 lines.
          (setq org-tufte--doc-cache nil)
          (let* ((t0 (float-time))
                 (doc (org-tufte--ensure-doc-cache))
                 (elapsed-ms (* 1000.0 (- (float-time) t0)))
                 (first-beg (org-tufte--ref-beg (car (org-tufte--doc-refs doc)))))
            (should (= (length (org-tufte--doc-refs doc)) 100))
            (should (< elapsed-ms 100.0))
            ;; Ordinary prose edit keeps the exact same cache object and shifts offsets.
            (goto-char (point-min))
            (forward-line 1)
            (insert "ADDED ")
            (should (eq org-tufte--doc-cache doc))
            (should (eq (org-tufte--ensure-doc-cache) doc))
            (should (= (org-tufte--ref-beg (car (org-tufte--doc-refs doc)))
                       (+ first-beg 6)))
            ;; Structural edit invalidates cache.
            (insert "[fn:new] ")
            (should (null org-tufte--doc-cache))))
      (org-tufte-mode -1))))

(ert-deftest org-tufte-test-footnote-folding-and-editing ()
  "Verify plain overlay folding, trailing headings, typing edges, and Org commands."
  (ert-with-test-buffer (:name "fn-fold")
    (insert
     (concat
      "* Post\n"
      "Body text.[fn:1]\n"
      "** Footnotes\n"
      "Prose subsection without definitions.\n\n"
      "* Footnotes\n\n"
      "[fn:1] Original definition.\n\n"
      "* TODO [#2] Flashcards :noexport:\n"
      "Flashcard body.\n"))
    (org-mode)
    (set-buffer-modified-p nil)
    (setq buffer-undo-list nil)
    (goto-char (point-min))
    (org-tufte-mode 1)
    (unwind-protect
        (let ((fn-hd-pos (save-excursion
                           (goto-char (point-min))
                           (re-search-forward "^\\* Footnotes$")
                           (match-beginning 0)))
              (sub-fn-pos (save-excursion
                            (goto-char (point-min))
                            (re-search-forward "^\\*\\* Footnotes$")
                            (match-beginning 0)))
              (flash-pos (save-excursion
                           (goto-char (point-min))
                           (re-search-forward "^\\* TODO \\[#2\\] Flashcards")
                           (match-beginning 0))))
          ;; Enabling fold leaves buffer unmodified and undo list intact.
          (should-not (buffer-modified-p))
          (should (null buffer-undo-list))
          ;; Only real `* Footnotes' is folded; prose `** Footnotes' and Flashcards stay visible.
          (should (= (length org-tufte--fold-overlays) 1))
          (should (invisible-p fn-hd-pos))
          (should-not (invisible-p sub-fn-pos))
          (should-not (invisible-p flash-pos))
          ;; front-advance=t: typing right before `* Footnotes' stays visible outside fold.
          (goto-char (1- fn-hd-pos))
          (org-tufte--post-command)
          (should (invisible-p fn-hd-pos))
          (insert " extra")
          (should-not (invisible-p (1- (point))))
          ;; Symmetric reveal on cursor jump (Evil / or org-footnote-goto-definition).
          (org-footnote-goto-definition "1")
          (org-tufte--post-command)
          (should-not (invisible-p (point)))
          ;; Typing inside `* Footnotes' (dirty cache) does NOT re-fold mid-edit.
          (end-of-line)
          (insert " extended")
          (org-tufte--post-command)
          (should-not (invisible-p (point)))
          ;; Returning to body and refreshing re-folds cleanly while keeping Flashcards visible.
          (goto-char (point-min))
          (org-tufte-refresh)
          (org-tufte--post-command)
          (let ((new-fn-pos (save-excursion
                              (goto-char (point-min))
                              (re-search-forward "^\\* Footnotes$")
                              (match-beginning 0)))
                (new-flash-pos (save-excursion
                                 (goto-char (point-min))
                                 (re-search-forward "^\\* TODO \\[#2\\] Flashcards")
                                 (match-beginning 0))))
            (should (invisible-p new-fn-pos))
            (should-not (invisible-p new-flash-pos)))
          ;; `org-footnote-new' reveals inside `* Footnotes' via rear-advance=t.
          (goto-char (point-min))
          (re-search-forward "Body text\\.")
          (org-footnote-new)
          (org-tufte--post-command)
          (should-not (invisible-p (point)))
          (insert "Second note.")
          ;; `org-footnote-normalize' evaporates old overlay; refresh rebuilds it cleanly.
          (goto-char (point-min))
          (org-footnote-normalize)
          (org-tufte-refresh)
          (should (= (length org-tufte--fold-overlays) 1))
          (let ((norm-fn-pos (save-excursion
                               (goto-char (point-min))
                               (re-search-forward "^\\* Footnotes$")
                               (match-beginning 0)))
                (norm-flash-pos (save-excursion
                                  (goto-char (point-min))
                                  (re-search-forward "^\\* TODO \\[#2\\] Flashcards")
                                  (match-beginning 0))))
            (should (invisible-p norm-fn-pos))
            (should-not (invisible-p norm-flash-pos))))
      (org-tufte-mode -1))
    ;; Zero leaked overlays or invisibility specs after disable.
    (should (null org-tufte--fold-overlays))
    (should-not (memq 'org-tufte-footnotes buffer-invisibility-spec))))

(ert-deftest org-tufte-test-fold-isearch-and-opt-out ()
  "Verify `isearch' fold callbacks and `org-tufte-fold-footnotes' nil opt-out."
  (ert-with-test-buffer (:name "fn-isearch")
    (insert "* Post\nBody.[fn:1]\n\n* Footnotes\n\n[fn:1] UniqueNeedle.\n")
    (org-mode)
    (goto-char (point-min))
    (org-tufte-mode 1)
    (unwind-protect
        (let ((ov (car org-tufte--fold-overlays)))
          (should ov)
          (should (eq (overlay-get ov 'invisible) 'org-tufte-footnotes))
          ;; Temporary reveal and re-hide for isearch.
          (funcall (overlay-get ov 'isearch-open-invisible-temporary) ov nil)
          (should (null (overlay-get ov 'invisible)))
          (funcall (overlay-get ov 'isearch-open-invisible-temporary) ov t)
          (should (eq (overlay-get ov 'invisible) 'org-tufte-footnotes))
          ;; Permanent reveal on isearch exit at match.
          (funcall (overlay-get ov 'isearch-open-invisible) ov)
          (should (null (overlay-get ov 'invisible))))
      (org-tufte-mode -1)))
  ;; Opting out leaves * Footnotes visible.
  (ert-with-test-buffer (:name "fn-opt-out")
    (insert "* Post\nBody.[fn:1]\n\n* Footnotes\n\n[fn:1] Visible.\n")
    (org-mode)
    (let ((org-tufte-fold-footnotes nil))
      (org-tufte-mode 1)
      (unwind-protect
          (progn
            (should (null org-tufte--fold-overlays))
            (goto-char (point-max))
            (should-not (invisible-p (1- (point)))))
        (org-tufte-mode -1)))))

(ert-deftest org-tufte-test-major-mode-change-and-kill-cleanup ()
  "Verify `change-major-mode-hook' and `kill-buffer-hook' decrement refcount."
  (let ((b1 (generate-new-buffer "*tufte-mm*"))
        (b2 (generate-new-buffer "*tufte-kill*")))
    (unwind-protect
        (progn
          (with-current-buffer b1
            (insert "* Post\nHi.[fn:1]\n\n* Footnotes\n\n[fn:1] Note.\n")
            (org-mode)
            (org-tufte-mode 1))
          (with-current-buffer b2
            (insert "* Post\nHi.[fn:1]\n\n* Footnotes\n\n[fn:1] Note.\n")
            (org-mode)
            (org-tufte-mode 1))
          (should (= org-tufte--active-buffer-count 2))
          ;; Major mode switch cleans up b1 without touching b2.
          (with-current-buffer b1
            (fundamental-mode)
            (should-not org-tufte-mode)
            (should-not org-tufte--active)
            (should-not (cl-some (lambda (ov) (overlay-get ov 'org-tufte))
                                 (overlays-in (point-min) (point-max)))))
          (should (= org-tufte--active-buffer-count 1))
          ;; Killing b2 cleans up b2 and unregisters the global hook.
          (kill-buffer b2)
          (should (= org-tufte--active-buffer-count 0))
          (should-not (memq #'org-tufte--on-window-buffer-change
                            window-buffer-change-functions)))
      (when (buffer-live-p b1) (kill-buffer b1))
      (when (buffer-live-p b2) (kill-buffer b2)))))

(ert-deftest org-tufte-test-indirect-buffer-isolation ()
  "Verify `clone-indirect-buffer' strips clone state without hurting base buffer."
  (let ((base (generate-new-buffer "*tufte-base*"))
        clone)
    (unwind-protect
        (progn
          (with-current-buffer base
            (insert "* Post\nHello.[fn:1]\n\n* Footnotes\n\n[fn:1] Note.\n")
            (org-mode)
            (org-tufte-mode 1)
            (should (= org-tufte--active-buffer-count 1))
            (should (= (length org-tufte--fold-overlays) 1))
            (setq clone (clone-indirect-buffer "*tufte-clone*" nil)))
          ;; Clone is clean and did not corrupt base buffer or refcount.
          (with-current-buffer clone
            (should-not org-tufte-mode)
            (should-not org-tufte--active)
            (should-not (memq 'org-tufte-footnotes buffer-invisibility-spec))
            (should-not (cl-some (lambda (ov) (overlay-get ov 'org-tufte))
                                 (overlays-in (point-min) (point-max)))))
          (with-current-buffer base
            (should org-tufte-mode)
            (should (= org-tufte--active-buffer-count 1))
            (should (= (length org-tufte--fold-overlays) 1))))
      (when (buffer-live-p clone) (kill-buffer clone))
      (when (buffer-live-p base) (kill-buffer base)))
    (should (= org-tufte--active-buffer-count 0))))

(ert-deftest org-tufte-test-non-org-guard-idempotency-and-chrome ()
  "Verify non-Org error, double-enable idempotency, state restore, and teardown."
  ;; Non-Org buffer signals user-error and leaves mode nil.
  (ert-with-test-buffer (:name "non-org")
    (fundamental-mode)
    (should-error (org-tufte-mode 1) :type 'user-error)
    (should-not org-tufte-mode)
    (should-not org-tufte--active))
  ;; Double-enable idempotency + buffer-local-restore-state + timer/hook cleanup.
  (let ((buf (generate-new-buffer "*tufte-lifecycle*")))
    (unwind-protect
        (with-current-buffer buf
          (insert "* Post\nProse.[fn:1]\n\n* Footnotes\n\n[fn:1] Def.\n")
          (org-mode)
          (let ((orig-ml-local (local-variable-p 'mode-line-format))
                (orig-ml mode-line-format)
                (orig-vl visual-line-mode))
            (setq-local display-line-numbers t)
            (org-tufte-mode 1)
            ;; Double-enable must not clobber saved state or bump refcount.
            (org-tufte-mode 1)
            (should (= org-tufte--active-buffer-count 1))
            (should (null mode-line-format))
            (should (null display-line-numbers))
            (should (null flymake-autoresize-margins))
            (should visual-line-mode)
            (should (memq #'org-tufte--on-window-buffer-change
                          window-buffer-change-functions))
            ;; Schedule an idle timer and confirm disable cancels it.
            (org-tufte--schedule-refresh)
            (let ((tmr org-tufte--idle-timer))
              (should (timerp tmr))
              (should (memq tmr timer-idle-list))
              (org-tufte-mode -1)
              (should-not (memq tmr timer-idle-list)))
            ;; Exact state restoration.
            (should-not org-tufte-mode)
            (should-not org-tufte--active)
            (should (eq (local-variable-p 'mode-line-format) orig-ml-local))
            (should (equal mode-line-format orig-ml))
            (should (eq display-line-numbers t))
            (should-not (local-variable-p 'flymake-autoresize-margins))
            (should (eq visual-line-mode orig-vl))
            (should (= org-tufte--active-buffer-count 0))
            (should-not (memq #'org-tufte--on-window-buffer-change
                              window-buffer-change-functions))))
      (when (buffer-live-p buf) (kill-buffer buf)))))

(ert-deftest org-tufte-test-writeroom-and-vfc-suspend-order ()
  "Verify `writeroom-mode' suspends before chrome save and restores last."
  (let ((events nil))
    (defvar writeroom-mode)
    (defvar visual-fill-column-mode)
    (cl-letf (((symbol-function 'writeroom-mode)
               (lambda (arg)
                 (let ((on (> arg 0)))
                   (push (list 'writeroom on) events)
                   (setq-local writeroom-mode on)
                   (setq-local visual-fill-column-mode on)
                   (setq-local mode-line-format (unless on "USER-MODELINE")))))
              ((symbol-function 'visual-fill-column-mode)
               (lambda (arg)
                 (let ((on (> arg 0)))
                   (push (list 'vfc on) events)
                   (setq-local visual-fill-column-mode on)))))
      ;; Case 1: writeroom-mode owns visual-fill-column-mode and mode-line-format.
      (ert-with-test-buffer (:name "writeroom-order")
        (insert "* Post\nText.\n")
        (org-mode)
        (setq-local writeroom-mode t)
        (setq-local visual-fill-column-mode t)
        (setq-local mode-line-format nil)
        (org-tufte-mode 1)
        (should (equal org-tufte--suspended-modes '(writeroom-mode)))
        (should (null mode-line-format))
        (org-tufte-mode -1)
        (should (equal (nreverse events) '((writeroom nil) (writeroom t))))
        (should (eq writeroom-mode t)))
      ;; Case 2: standalone visual-fill-column-mode (no writeroom).
      (setq events nil)
      (ert-with-test-buffer (:name "vfc-standalone")
        (insert "* Post\nText.\n")
        (org-mode)
        (setq-local writeroom-mode nil)
        (setq-local visual-fill-column-mode t)
        (org-tufte-mode 1)
        (should (equal org-tufte--suspended-modes '(visual-fill-column-mode)))
        (should-not visual-fill-column-mode)
        (org-tufte-mode -1)
        (should (equal (nreverse events) '((vfc nil) (vfc t))))
        (should (eq visual-fill-column-mode t))))))

(ert-deftest org-tufte-test-window-switch-min-margins-cleanup ()
  "Verify switching a window away restores `min-margins' and reaps overlays."
  (let ((buf (generate-new-buffer "*tufte-win*"))
        (other (generate-new-buffer "*tufte-other*"))
        (win (selected-window)))
    (unwind-protect
        (progn
          (set-window-buffer win buf)
          (set-window-parameter win 'min-margins '(2 . 2))
          (with-current-buffer buf
            (insert "* Post\nNote.[fn:1]\n\n* Footnotes\n\n[fn:1] Body.\n")
            (org-mode)
            (org-tufte-mode 1)
            (should (equal (window-parameter win 'min-margins) '(0 . 0)))
            (should (eq (window-parameter win 'org-tufte-owner) buf))
            ;; Plant a synthetic viewport overlay for `win' to confirm reaping.
            (let ((ov (make-overlay 1 2)))
              (overlay-put ov 'category 'org-tufte--sidenote-category)
              (overlay-put ov 'window win)))
          ;; Switch away and fire the buffer-change handler.
          (set-window-buffer win other)
          (org-tufte--on-window-buffer-change (window-frame win))
          (should (equal (window-parameter win 'min-margins) '(2 . 2)))
          (should (null (window-parameter win 'org-tufte-owner)))
          (with-current-buffer buf
            (should-not (cl-some (lambda (ov)
                                   (eq (overlay-get ov 'org-tufte) 'sidenote))
                                 (overlays-in (point-min) (point-max))))))
      (set-window-parameter win 'min-margins nil)
      (when (buffer-live-p buf) (kill-buffer buf))
      (when (buffer-live-p other) (kill-buffer other)))))

(ert-deftest org-tufte-test-evil-unbridge-policy ()
  "Verify Evil state transition triggers unbridge without Evil state hooks."
  ;; Pure policy check across Evil states and non-Evil mode.
  (let ((evil-local-mode nil) (evil-state nil))
    (should-not (org-tufte--should-unbridge-p 10 69))
    (should (org-tufte--should-unbridge-p 69 69))
    (should (org-tufte--should-unbridge-p 80 69)))
  (let ((evil-local-mode t) (evil-state 'normal))
    (should-not (org-tufte--should-unbridge-p 10 69))
    (should (org-tufte--should-unbridge-p 69 69)))
  (let ((evil-local-mode t) (evil-state 'insert))
    (should (org-tufte--should-unbridge-p 10 69)))
  (let ((evil-local-mode t) (evil-state 'visual))
    (should (org-tufte--should-unbridge-p 10 69)))
  ;; Simulate post-command unbridging on normal -> insert transition.
  (ert-with-test-buffer (:name "evil-unbridge")
    (insert "#+attr_html: :class fullwidth\n|" (make-string 120 ?x) "|\n")
    (org-mode)
    (let ((win (selected-window)))
      (set-window-buffer win (current-buffer))
      (org-tufte-mode 1)
      (unwind-protect
          (progn
            (goto-char (point-min))
            (forward-line 1)
            (let* ((bol (line-beginning-position))
                   (eol (line-end-position))
                   (split (+ bol 69))
                   (ov (make-overlay split eol))
                   (evil-local-mode t)
                   (evil-state 'normal))
              (overlay-put ov 'category 'org-tufte--bridge-category)
              (overlay-put ov 'window win)
              (overlay-put ov 'display '((margin right-margin) "tail"))
              (overlay-put ov 'org-tufte-split-pos split)
              (overlay-put ov 'org-tufte-line-bol bol)
              (set-window-parameter win 'org-tufte-layout
                                    (org-tufte--compute-layout 120 70 30))
              ;; In normal state at bol (< split), bridge stays intact.
              (org-tufte--post-command)
              (should (overlay-buffer ov))
              ;; Switching to insert state unbridges immediately on post-command.
              (setq evil-state 'insert)
              (org-tufte--post-command)
              (should-not (overlay-buffer ov))
              (should (= (window-parameter win 'org-tufte-unbridged-bol) bol))))
        (org-tufte-mode -1)))))

(ert-deftest org-tufte-test-at-visible-eob-p ()
  "Verify `org-tufte--at-visible-eob-p' handles mid-doc, folds, and narrowing."
  ;; Folded * Footnotes at EOF vs mid-document.
  (ert-with-test-buffer (:name "visible-eob-tail")
    (insert "Line one.\nLine two.[fn:1]\n\n* Footnotes\n\n[fn:1] Note.\n")
    (org-mode)
    (goto-char (point-min))
    (org-tufte-mode 1)
    (unwind-protect
        (let ((eol1 (save-excursion (goto-char (point-min)) (line-end-position)))
              (eol2 (save-excursion (goto-char (point-min))
                                    (forward-line 1) (line-end-position))))
          (should-not (org-tufte--at-visible-eob-p eol1))
          (should (org-tufte--at-visible-eob-p eol2))
          (should (org-tufte--at-visible-eob-p (point-max))))
      (org-tufte-mode -1)))
  ;; Folded * Footnotes followed by visible trailing heading is NOT at EOB.
  (ert-with-test-buffer (:name "visible-eob-trailing")
    (insert "* Post\nBody.[fn:1]\n\n* Footnotes\n\n[fn:1] Note.\n\n* Trailing\nText.\n")
    (org-mode)
    (goto-char (point-min))
    (org-tufte-mode 1)
    (unwind-protect
        (let ((body-eol (save-excursion (goto-char (point-min))
                                        (forward-line 1) (line-end-position)))
              (trail-eol (save-excursion (goto-char (point-max))
                                         (forward-line -1) (line-end-position))))
          (should-not (org-tufte--at-visible-eob-p body-eol))
          (should (org-tufte--at-visible-eob-p trail-eol)))
      (org-tufte-mode -1)))
  ;; Narrowed subtree respects narrowed `point-max'.
  (ert-with-test-buffer (:name "visible-eob-narrow")
    (insert "* One\nBody.\n* Two\nMore.\n")
    (org-mode)
    (goto-char (point-min))
    (org-narrow-to-subtree)
    (let ((eol1 (save-excursion (goto-char (point-min)) (line-end-position)))
          (eol2 (save-excursion (goto-char (point-min))
                                (forward-line 1) (line-end-position))))
      (should-not (org-tufte--at-visible-eob-p eol1))
      (should (org-tufte--at-visible-eob-p eol2)))))

(ert-deftest org-tufte-test-sidenote-face-defaults ()
  "Verify sidenote body is unstyled and labels inherit `org-footnote'."
  (should (equal (get 'org-tufte-sidenote 'face-defface-spec) '((t))))
  (should (equal (get 'org-tufte-sidenote-number 'face-defface-spec)
                 '((t :inherit org-footnote))))
  (should (eq (face-attribute 'org-tufte-sidenote :inherit) 'unspecified))
  (should (eq (face-attribute 'org-tufte-sidenote :foreground) 'unspecified))
  (should (eq (face-attribute 'org-tufte-sidenote-number :inherit) 'org-footnote)))

(ert-deftest org-tufte-test-sidenote-preserves-org-faces ()
  "Verify footnotes keep Org faces, strip non-face props, and clean inline notes."
  (ert-with-test-buffer (:name "fn-faces")
    (insert
     (concat
      "* Post\n"
      "Body[fn:1] and [fn:inl:inline *bold* [[https://x.com][two words]]] "
      "and [fn::anon /ital/.].\n\n"
      "* Footnotes\n\n"
      "[fn:1] Plain *bold* /italic/ ~code~ =verb= "
      "[[https://example.com][My Link]] and "
      "[[https://example.com][My *Bold* Link]] \\rightarrow end.\n"))
    (let ((org-pretty-entities t))
      (org-mode)
      (let* ((doc (org-tufte--ensure-doc-cache))
             (refs (org-tufte--doc-refs doc))
             (b0 (org-tufte--ref-body (nth 0 refs)))
             (b1 (org-tufte--ref-body (nth 1 refs)))
             (b2 (org-tufte--ref-body (nth 2 refs))))
        (should (equal b0 "Plain *bold* /italic/ ~code~ =verb= My Link and My *Bold* Link → end."))
        ;; Plain text carries no face; Org emphasis and links keep native faces.
        (should (null (get-text-property 0 'face b0)))
        (should (equal (get-text-property (string-search "*bold*" b0) 'face b0) '(bold)))
        (should (equal (get-text-property (string-search "/italic/" b0) 'face b0) '(italic)))
        (should (equal (get-text-property (string-search "~code~" b0) 'face b0) '(org-code)))
        (should (equal (get-text-property (string-search "=verb=" b0) 'face b0) '(org-verbatim)))
        (let ((ml (string-search "My Link" b0)))
          (should (eq (get-text-property ml 'face b0) 'org-link))
          ;; Space inside a multi-word link keeps org-link for continuous underline.
          (should (eq (get-text-property (+ ml 2) 'face b0) 'org-link))
          (should (eq (get-text-property (+ ml 3) 'face b0) 'org-link))
          ;; Buffer-only link properties are stripped.
          (should-not (get-text-property ml 'keymap b0))
          (should-not (get-text-property ml 'mouse-face b0))
          (should-not (get-text-property ml 'help-echo b0))
          (should-not (get-text-property ml 'invisible b0)))
        (let ((bl (string-search "*Bold*" b0)))
          (should (equal (get-text-property bl 'face b0) '(bold org-link))))
        ;; Inline and anonymous footnotes strip enclosing org-footnote while keeping inner faces.
        (should (equal b1 "inline *bold* two words"))
        (should (null (get-text-property 0 'face b1)))
        (should (eq (get-text-property (string-search "*bold*" b1) 'face b1) 'bold))
        (let ((tw (string-search "two words" b1)))
          (should (eq (get-text-property tw 'face b1) 'org-link))
          (should (eq (get-text-property (+ tw 3) 'face b1) 'org-link)))
        (should (equal b2 "anon /ital/."))
        (should (null (get-text-property 0 'face b2)))
        (should (eq (get-text-property (string-search "/ital/" b2) 'face b2) 'italic)))))
  ;; Hidden emphasis markers are dropped when org-hide-emphasis-markers is non-nil.
  (ert-with-test-buffer (:name "fn-hide-markers")
    (insert "* Post\nBody[fn:1].\n\n* Footnotes\n\n[fn:1] See *bold* and ~code~.\n")
    (let ((org-hide-emphasis-markers t))
      (org-mode)
      (let* ((doc (org-tufte--ensure-doc-cache))
             (body (org-tufte--ref-body (car (org-tufte--doc-refs doc)))))
        (should (equal body "See bold and code."))
        (should (equal (get-text-property (string-search "bold" body) 'face body) '(bold)))
        (should (equal (get-text-property (string-search "code" body) 'face body) '(org-code)))))))

(ert-deftest org-tufte-test-wrap-text-preserves-faces ()
  "Verify wrapping keeps faces across inline spaces and drops them at line breaks."
  (let* ((text (concat "1. See "
                       (propertize "helpful reference" 'face 'org-link)
                       " here."))
         (one-line (org-tufte--wrap-text text 40))
         (wrapped (org-tufte--wrap-text text 16)))
    (should (= (length one-line) 1))
    (let* ((l (car one-line))
           (hb (string-search "helpful" l)))
      (should (null (get-text-property (1- hb) 'face l)))
      (should (eq (get-text-property hb 'face l) 'org-link))
      (should (eq (get-text-property (+ hb 7) 'face l) 'org-link))
      (should (eq (get-text-property (+ hb 8) 'face l) 'org-link)))
    (should (= (length wrapped) 2))
    (should (equal (nth 0 wrapped) "1. See helpful"))
    (should (equal (nth 1 wrapped) "reference here."))
    (should (eq (get-text-property (string-search "helpful" (nth 0 wrapped))
                                   'face (nth 0 wrapped))
                'org-link))
    (should (eq (get-text-property 0 'face (nth 1 wrapped)) 'org-link))
    (should (null (get-text-property (string-search "here." (nth 1 wrapped))
                                     'face (nth 1 wrapped))))))

(provide 'org-tufte-mode-test)
;;; org-tufte-mode-test.el ends here
