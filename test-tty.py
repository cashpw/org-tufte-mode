#!/usr/bin/env python3
"""Layer 3 single-process headless `emacs -nw -Q` PTY visual test suite."""

import fcntl
import os
import pty
import re
import select
import struct
import subprocess
import sys
import tempfile
import termios
import time

ELISP_TESTS = r"""
(require 'cl-lib)
(require 'org)
(require 'org-indent)
(require 'org-tufte-mode)

(defvar tty-test-failures 0)

(defun tty-log (fmt &rest args)
  (princ (apply #'format fmt args) #'external-debugging-output))

(defun tty-assert (name cond &optional detail)
  (if cond
      (tty-log "PASS %s%s\n" name (if detail (format " (%s)" detail) ""))
    (setq tty-test-failures (1+ tty-test-failures))
    (tty-log "FAIL %s%s\n" name (if detail (format " (%s)" detail) ""))))

(defun tty-right-margin-text (win row)
  "Return margin string text at ROW in WIN's right margin, or nil."
  (let* ((edges (window-edges win))
         (margins (window-margins win))
         (rm (or (cdr margins) 0))
         (x-start (- (- (nth 2 edges) (nth 0 edges)) rm))
         (found nil))
    (dotimes (dx rm)
      (unless found
        (let* ((posn (posn-at-x-y (+ x-start dx) row win))
               (pstr (and posn (eq (posn-area posn) 'right-margin)
                          (posn-string posn))))
          (when (and (consp pstr) (stringp (car pstr))
                     (not (string-empty-p (string-trim (car pstr)))))
            (setq found (string-trim (car pstr)))))))
    found))

(defun tty-nl-sidenote-overlays ()
  "Return sidenote overlays whose `after-string' contains a newline."
  (cl-remove-if-not
   (lambda (ov)
     (and (eq (overlay-get ov 'org-tufte) 'sidenote)
          (stringp (overlay-get ov 'after-string))
          (string-search "\n" (overlay-get ov 'after-string))))
   (overlays-in (point-min) (point-max))))

(condition-case err
    (progn
      (setq inhibit-startup-screen t)
      (menu-bar-mode -1)

      ;; 1. 120-col margins + C-x 3 split + switch-away min-margins cleanup.
      (let ((buf (generate-new-buffer "*tty-1*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert "* Post\nHello world.[fn:1]\n\n* Footnotes\n\n[fn:1] Margin note.\n")
        (org-mode)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (tty-assert "1a-120col-margins"
                    (equal (window-margins win) '(4 . 46))
                    (format "margins=%S body=%S"
                            (window-margins win) (window-body-width win)))
        (tty-assert "1b-120col-body-width"
                    (= (window-body-width win) 70)
                    (format "body=%S" (window-body-width win)))
        (let ((w2 (split-window-right)))
          (org-tufte-refresh t)
          (redisplay t)
          (let ((l1 (window-parameter win 'org-tufte-layout))
                (l2 (window-parameter w2 'org-tufte-layout)))
            (tty-assert "1c-split-both-collapsed"
                        (and l1 l2
                             (eq (org-tufte--layout-mode l1) 'collapsed)
                             (eq (org-tufte--layout-mode l2) 'collapsed))
                        (format "m1=%S m2=%S"
                                (and l1 (org-tufte--layout-mode l1))
                                (and l2 (org-tufte--layout-mode l2)))))
          (set-window-buffer w2 "*scratch*")
          (redisplay t)
          (tty-assert "1d-switch-away-clears-min-margins"
                      (and (null (window-parameter w2 'min-margins))
                           (null (window-parameter w2 'org-tufte-owner)))
                      (format "mm=%S owner=%S"
                              (window-parameter w2 'min-margins)
                              (window-parameter w2 'org-tufte-owner)))
          (delete-window w2))
        (org-tufte-mode -1)
        (kill-buffer buf))

      ;; 2. Link and \rightarrow (org-pretty-entities) row anchoring.
      (let ((buf (generate-new-buffer "*tty-2*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          "[[https://example.com][VisibleLink]] rest of row zero.[fn:1]\n"
          "\n"
          "\\rightarrow arrow on row two.[fn:2]\n"
          "\n"
          "Plain text on row four.[fn:3]\n\n"
          "* Footnotes\n\n"
          "[fn:1] LinkAnchor\n\n"
          "[fn:2] ArrowAnchor\n\n"
          "[fn:3] PlainAnchor\n"))
        (let ((org-pretty-entities t))
          (org-mode))
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let ((r0 (tty-right-margin-text win 0))
              (r2 (tty-right-margin-text win 2))
              (r4 (tty-right-margin-text win 4)))
          (tty-assert "2a-link-row-anchor"
                      (and r0 (string-search "LinkAnchor" r0))
                      (format "r0=%S" r0))
          (tty-assert "2b-composition-row-anchor"
                      (and r2 (string-search "ArrowAnchor" r2))
                      (format "r2=%S" r2))
          (tty-assert "2c-plain-row-anchor"
                      (and r4 (string-search "PlainAnchor" r4))
                      (format "r4=%S" r4)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      ;; 3. CJK right-margin containment.
      (let ((buf (generate-new-buffer "*tty-3*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          "Line one with CJK note.[fn:1]\n"
          "Line two of body prose.\n"
          "Line three of body prose.\n\n"
          "* Footnotes\n\n"
          "[fn:1] 中文测试中文测试中文测试中文测试中文测试中文测试。\n"))
        (org-mode)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let* ((layout (window-parameter win 'org-tufte-layout))
               (max-w (+ (org-tufte--layout-gutter layout)
                         (org-tufte--layout-sidenote layout)))
               (sn-ovs (cl-remove-if-not
                        (lambda (ov) (eq (overlay-get ov 'org-tufte) 'sidenote))
                        (overlays-in (point-min) (point-max))))
               (all-fit
                (cl-every
                 (lambda (ov)
                   (let* ((as (overlay-get ov 'after-string))
                          (disp (and as (get-text-property 0 'display as)))
                          (str (and (consp disp) (cadr disp))))
                     (and (stringp str) (<= (string-width str) max-w))))
                 sn-ovs))
               (r0 (tty-right-margin-text win 0))
               (r1 (tty-right-margin-text win 1)))
          (tty-assert "3a-cjk-strict-width-bound"
                      (and (>= (length sn-ovs) 2) all-fit)
                      (format "ovs=%d max-w=%d" (length sn-ovs) max-w))
          (tty-assert "3b-cjk-rendered-in-margin"
                      (and r0 r1
                           (string-search "中文" r0)
                           (string-search "中文" r1))
                      (format "r0=%S r1=%S" r0 r1)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      ;; 4. display-line-numbers-mode offset and toggle updates.
      (let ((buf (generate-new-buffer "*tty-4*"))
            (win (selected-window))
            (org-tufte-hidden-chrome '(mode-line)))
        (switch-to-buffer buf)
        (dotimes (i 120)
          (insert (format "Line number %d text.\n" (1+ i))))
        (org-mode)
        (display-line-numbers-mode 1)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let* ((ln-cols (with-selected-window win
                          (ceiling (line-number-display-width 'columns))))
               (layout (window-parameter win 'org-tufte-layout))
               (m (window-margins win))
               (total (+ (or (car m) 0) (window-body-width win) (or (cdr m) 0))))
          (tty-assert "4a-line-numbers-offset-conserved"
                      (and (> ln-cols 0)
                           (= (org-tufte--layout-avail layout) (- total ln-cols))
                           (= (+ (org-tufte--layout-left layout)
                                 (org-tufte--layout-prose layout)
                                 (org-tufte--layout-right-margin layout)
                                 ln-cols)
                              total))
                      (format "ln=%d avail=%d margins=%S total=%d"
                              ln-cols (org-tufte--layout-avail layout) m total)))
        (display-line-numbers-mode -1)
        (redisplay t)
        (tty-assert "4b-line-numbers-toggle-updates-margins"
                    (equal (window-margins win) '(4 . 46))
                    (format "margins-after=%S" (window-margins win)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      ;; 5. C vertical-motion split-bridge (org-indent-mode, tabs, CJK,
      ;;    unbridge on >= split-pos, re-bridge, and post-table sidenote alignment).
      (let ((buf (generate-new-buffer "*tty-5*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          "* Top\n"
          "** Subheading\n"
          "#+attr_html: :class fullwidth\n"
          "| " (make-string 60 ?A) " | " (make-string 50 ?B) " | TAILASCII |\n"
          "| " (make-string 40 ?C) "\t" (make-string 14 ?日) " | TAILCJK |\n"
          "Paragraph below table with note.[fn:1]\n\n"
          "* Footnotes\n\n"
          "[fn:1] BelowTableNote\n"))
        (org-mode)
        (org-indent-mode 1)
        (org-indent-add-properties (point-min) (point-max))
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let* ((row-a-bol (save-excursion
                            (goto-char (point-min))
                            (re-search-forward "^| AAA")
                            (line-beginning-position)))
               (row-b-bol (save-excursion
                            (goto-char (point-min))
                            (re-search-forward "^| CCC")
                            (line-beginning-position)))
               (para-bol (save-excursion
                           (goto-char (point-min))
                           (re-search-forward "^Paragraph below table")
                           (line-beginning-position)))
               (ra (cdr (posn-col-row (posn-at-point row-a-bol win))))
               (rb (cdr (posn-col-row (posn-at-point row-b-bol win))))
               (rp (cdr (posn-col-row (posn-at-point para-bol win))))
               (tail-a (tty-right-margin-text win ra))
               (tail-b (tty-right-margin-text win rb))
               (note-p (tty-right-margin-text win rp))
               (ov-a (cl-find-if
                      (lambda (ov)
                        (and (eq (overlay-get ov 'org-tufte) 'bridge)
                             (= (overlay-get ov 'org-tufte-line-bol) row-a-bol)))
                      (overlays-in row-a-bol (save-excursion
                                               (goto-char row-a-bol)
                                               (line-end-position)))))
               (split-a (and ov-a (overlay-get ov-a 'org-tufte-split-pos))))
          (tty-assert "5a-single-visual-row-under-org-indent-tabs-cjk"
                      (and (= rb (1+ ra)) (= rp (+ ra 2)))
                      (format "ra=%S rb=%S rp=%S" ra rb rp))
          (let* ((last-posn (and split-a (posn-at-point (1- split-a) win)))
                 (last-cr (and last-posn (posn-col-row last-posn))))
            (tty-assert "5a2-no-wrap-or-truncation-before-split"
                        (and last-cr (= (cdr last-cr) ra) (< (car last-cr) 69))
                        (format "last-cr=%S ra=%S" last-cr ra)))
          (tty-assert "5b-bridge-tails-visible-in-right-margin"
                      (and tail-a (string-search "BBB" tail-a)
                           tail-b (string-search "日" tail-b))
                      (format "tail-a=%S tail-b=%S" tail-a tail-b))
          (tty-assert "5c-post-table-sidenote-aligned"
                      (and note-p (string-search "BelowTableNote" note-p))
                      (format "rp=%S note=%S" rp note-p))
          ;; Active-line unbridge when moving point >= split-pos.
          (tty-assert "5d-split-pos-exists" (integerp split-a)
                      (format "split-a=%S" split-a))
          (when (integerp split-a)
            (goto-char (+ split-a 10))
            (org-tufte--post-command)
            (redisplay t)
            (let* ((rb-unbridged (cdr (posn-col-row (posn-at-point row-b-bol win))))
                   (pt-posn (posn-at-point (point) win)))
              (tty-assert "5e-active-line-unbridges-and-softwraps"
                          (and (not (overlay-buffer ov-a))
                               (> rb-unbridged (1+ ra))
                               pt-posn
                               (> (cdr (posn-col-row pt-posn)) ra))
                          (format "ra=%S rb-unb=%S pt-cr=%S"
                                  ra rb-unbridged
                                  (and pt-posn (posn-col-row pt-posn)))))
            ;; Moving back to < split-pos synchronously re-bridges.
            (goto-char row-a-bol)
            (org-tufte--post-command)
            (redisplay t)
            (let ((rb-rebridged (cdr (posn-col-row (posn-at-point row-b-bol win)))))
              (tty-assert "5f-rebridges-synchronously"
                          (= rb-rebridged (1+ ra))
                          (format "ra=%S rb-reb=%S" ra rb-rebridged)))))
        (org-tufte-mode -1)
        (kill-buffer buf))

      ;; 6. P0-1: word-wrap continuation rows, stacked gap rows, link wraps,
      ;;    and unbreakable words must never duplicate onto the preceding row.
      (let ((buf (generate-new-buffer "*tty-6a*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          "I thought I'd write a little bit about this blog for anyone curious "
          "as well as for my future[fn:1] and present[fn:2] selves.\n\n"
          "The purpose of this blog of me publishing any of these notes, which "
          "would otherwise still be written, is primarily for my benefit.\n\n"
          "* Footnotes\n\n"
          "[fn:1] So I can remember what I've done, and why.\n\n"
          "[fn:2] Write to think\n"))
        (org-mode)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let ((r0 (tty-right-margin-text win 0))
              (r1 (tty-right-margin-text win 1))
              (r2 (tty-right-margin-text win 2))
              (r3 (tty-right-margin-text win 3))
              (r4 (tty-right-margin-text win 4)))
          (tty-assert "6a-wrap-row0-empty-row1-note"
                      (and (null r0)
                           r1 (string-search "1. So I can" r1)
                           r2 (string-search "done, and why." r2))
                      (format "r0=%S r1=%S r2=%S" r0 r1 r2))
          (tty-assert "6b-stacked-wrap-gap-preserved"
                      (and (null r3)
                           r4 (string-search "2. Write to think" r4))
                      (format "r3=%S r4=%S" r3 r4)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      (let ((buf (generate-new-buffer "*tty-6c*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          (make-string 50 ?a) " mid[fn:1] "
          "[[https://example.com/very/long/url/path][VisibleLinkTarget]] tail text.\n\n"
          (make-string 55 ?b) " word "
          "[[https://example.com/very/long/url/path][SecondLinkTarget]] after[fn:2].\n\n"
          "* Footnotes\n\n"
          "[fn:1] BeforeLinkNote\n\n"
          "[fn:2] AfterLinkNote\n"))
        (org-mode)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let ((r0 (tty-right-margin-text win 0))
              (r1 (tty-right-margin-text win 1))
              (r3 (tty-right-margin-text win 3))
              (r4 (tty-right-margin-text win 4)))
          (tty-assert "6c-wrap-before-org-link"
                      (and r0 (string-search "1. BeforeLinkNote" r0)
                           (null r1)
                           (null r3)
                           r4 (string-search "2. AfterLinkNote" r4))
                      (format "r0=%S r1=%S r3=%S r4=%S" r0 r1 r3 r4)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      (let ((buf (generate-new-buffer "*tty-6d*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          (make-string 85 ?X) "[fn:1]\n\n"
          "* Footnotes\n\n"
          "[fn:1] UnbreakNote\n"))
        (org-mode)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let ((r0 (tty-right-margin-text win 0))
              (r1 (tty-right-margin-text win 1)))
          (tty-assert "6d-unbreakable-word-wrap"
                      (and (null r0)
                           r1 (string-search "1. UnbreakNote" r1))
                      (format "r0=%S r1=%S" r0 r1)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      (let ((buf (generate-new-buffer "*tty-6e*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          (make-string 56 ?c) " \\rightarrow "
          "\\rightarrow continuation text on row one.[fn:1]\n\n"
          "* Footnotes\n\n"
          "[fn:1] ArrowWrapNote\n"))
        (let ((org-pretty-entities t))
          (org-mode))
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let ((r0 (tty-right-margin-text win 0))
              (r1 (tty-right-margin-text win 1)))
          (tty-assert "6e-wrap-pretty-entity-arrow"
                      (and (null r0)
                           r1 (string-search "1. ArrowWrapNote" r1))
                      (format "r0=%S r1=%S" r0 r1)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      ;; 7. P1-1: Mid-document viewport spillover must NOT inject \n overlays.
      (let ((buf (generate-new-buffer "*tty-7*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (dotimes (i 36)
          (insert (format "Filler line %d.\n" (1+ i))))
        (insert "Spillover anchor line.[fn:1]\n")
        (dotimes (i 25)
          (insert (format "Below viewport line %d.\n" (1+ i))))
        (insert
         (concat
          "\n* Footnotes\n\n"
          "[fn:1] This is a long multi-line footnote that wraps to five or six "
          "lines so its tail spills past the bottom of the forty row window.\n"))
        (org-mode)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let* ((nl-ovs (tty-nl-sidenote-overlays))
               (anchor-pos (save-excursion
                             (goto-char (point-min))
                             (search-forward "Spillover anchor line.")
                             (match-beginning 0)))
               (anchor-row (cdr (posn-col-row (posn-at-point anchor-pos win))))
               (anchor-margin (tty-right-margin-text win anchor-row)))
          (tty-assert "7a-mid-doc-spillover-zero-nl-overlays"
                      (and (< (window-end win t) (point-max))
                           (zerop (length nl-ovs)))
                      (format "we=%d pmax=%d nl-ovs=%d"
                              (window-end win t) (point-max) (length nl-ovs)))
          (tty-assert "7b-mid-doc-spillover-anchor-visible"
                      (and anchor-margin (string-search "1. This is a long" anchor-margin))
                      (format "row=%d margin=%S" anchor-row anchor-margin)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      ;; 8. P1-2: Multi-line EOF overflow renders visibly when * Footnotes is
      ;;    folded at EOF (with or without blank line), and folded * Footnotes
      ;;    before a visible trailing heading preserves both continuation and heading.
      (let ((buf (generate-new-buffer "*tty-8a*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          "Only line.[fn:1] And.[fn:2]\n\n"
          "* Footnotes\n\n"
          "[fn:1] Long first footnote body that wraps across multiple lines in the right margin.\n\n"
          "[fn:2] Second long footnote body that also wraps cleanly.\n"))
        (org-mode)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let ((r0 (tty-right-margin-text win 0))
              (r1 (tty-right-margin-text win 1))
              (r2 (tty-right-margin-text win 2))
              (r3 (tty-right-margin-text win 3))
              (r4 (tty-right-margin-text win 4))
              (r5 (tty-right-margin-text win 5)))
          (tty-assert "8a-eof-fold-overflow-visible"
                      (and r0 (string-search "1. Long first" r0)
                           r1 (string-search "wraps across" r1)
                           r2 (string-search "margin." r2)
                           (null r3)
                           r4 (string-search "2. Second long" r4)
                           r5 (string-search "cleanly." r5))
                      (format "r0=%S r1=%S r2=%S r3=%S r4=%S r5=%S"
                              r0 r1 r2 r3 r4 r5)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      (let ((buf (generate-new-buffer "*tty-8b*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          "Only line.[fn:1] And.[fn:2]\n"
          "* Footnotes\n"
          "[fn:1] Long first footnote body that wraps across multiple lines in the right margin.\n\n"
          "[fn:2] Second long footnote body that also wraps cleanly.\n"))
        (org-mode)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let ((r0 (tty-right-margin-text win 0))
              (r1 (tty-right-margin-text win 1))
              (r4 (tty-right-margin-text win 4))
              (r5 (tty-right-margin-text win 5)))
          (tty-assert "8b-eof-fold-noblank-overflow-visible"
                      (and r0 (string-search "1. Long first" r0)
                           r1 (string-search "wraps across" r1)
                           r4 (string-search "2. Second long" r4)
                           r5 (string-search "cleanly." r5))
                      (format "r0=%S r1=%S r4=%S r5=%S" r0 r1 r4 r5)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      (let ((buf (generate-new-buffer "*tty-8c*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          "* Post\n"
          "Body.[fn:1]\n\n"
          "* Footnotes\n\n"
          "[fn:1] A two-line footnote body that definitely wraps onto a second row.\n\n"
          "* TODO [#2] Flashcards :noexport:\n"
          "Card text.[fn:2]\n"))
        (org-mode)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let ((fn-pos (save-excursion
                        (goto-char (point-min))
                        (re-search-forward "^\\* Footnotes$")
                        (match-beginning 0)))
              (todo-pos (save-excursion
                          (goto-char (point-min))
                          (re-search-forward "^\\* TODO")
                          (match-beginning 0)))
              (r1 (tty-right-margin-text win 1))
              (r2 (tty-right-margin-text win 2))
              (r4 (tty-right-margin-text win 4))
              (nl-ovs (tty-nl-sidenote-overlays)))
          (tty-assert "8c-fold-before-trailing-heading"
                      (and (invisible-p fn-pos)
                           (not (invisible-p todo-pos))
                           r1 (string-search "1. A two-line" r1)
                           r2 (string-search "definitely wraps" r2)
                           r4 (string-search "2. (undefined)" r4)
                           (zerop (length nl-ovs)))
                      (format "fn-inv=%S todo-inv=%S r1=%S r2=%S r4=%S nl=%d"
                              (invisible-p fn-pos) (invisible-p todo-pos)
                              r1 r2 r4 (length nl-ovs))))
        (org-tufte-mode -1)
        (kill-buffer buf))

      ;; 9. P2-1: Off-screen footnote inside a long wrapped paragraph continuing
      ;;    past window-end must create 0 sidenote overlays on the last visible row.
      (let ((buf (generate-new-buffer "*tty-9*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (dotimes (i 36)
          (insert (format "Short line %d.\n" (1+ i))))
        (dotimes (_ 12)
          (insert "Long wrapped paragraph words continuing far past the bottom of the viewport. "))
        (insert "Tail with off-screen ref.[fn:1]\n\n* Footnotes\n\n[fn:1] OffscreenNote\n")
        (org-mode)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let* ((fn-pos (save-excursion
                         (goto-char (point-min))
                         (search-forward "[fn:1]")
                         (match-beginning 0)))
               (we (window-end win t))
               (sn-ovs (cl-remove-if-not
                        (lambda (ov) (eq (overlay-get ov 'org-tufte) 'sidenote))
                        (overlays-in (point-min) (point-max)))))
          (tty-assert "9a-offscreen-wrapped-fn-zero-overlays"
                      (and (> fn-pos we) (zerop (length sn-ovs)))
                      (format "we=%d fn-pos=%d sn-ovs=%d" we fn-pos (length sn-ovs))))
        (org-tufte-mode -1)
        (kill-buffer buf))

      ;; 10. Link underline isolation on wrapped links & literal footnote labels.
      (let ((buf (generate-new-buffer "*tty-10*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          "Row zero[fn:3] has text before [[https://example.com][a very long link that wraps right onto row one and continues]] here.\n\n"
          "Second para[fn:1] and named[fn:alpha] and anon[fn::InlineAnon].\n"
          "Line five.\nLine six.\nLine seven.\nLine eight.\nLine nine.\n\n"
          "* Footnotes\n\n"
          "[fn:1] FirstSecond\n\n"
          "[fn:3] NO_UL_BLEED_NOTE\n\n"
          "[fn:alpha] NamedNote\n"))
        (org-mode)
        (font-lock-ensure)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let ((r0 (tty-right-margin-text win 0))
              (r3 (tty-right-margin-text win 3))
              (r5 (tty-right-margin-text win 5))
              (r7 (tty-right-margin-text win 7)))
          (tty-assert "10a-wrapped-link-out-of-order-label"
                      (and r0 (string-search "3. NO_UL_BLEED_NOTE" r0))
                      (format "r0=%S" r0))
          (tty-assert "10b-literal-numeric-named-anon-labels"
                      (and r3 (string-search "1. FirstSecond" r3)
                           r5 (string-search "alpha: NamedNote" r5)
                           r7 (string-search "· InlineAnon" r7))
                      (format "r3=%S r5=%S r7=%S" r3 r5 r7)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      ;; 11. Trailing wrap-boundary space inside an underlined Org link must not
      ;;     display a dangling 1-column underline at the end of the wrapped row.
      (let ((buf (generate-new-buffer "*tty-11*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          "I separate my durable writing style from the extra [[https://example.com][WRAP_UL_TOK, model-adapted layers]] here.[fn:1]\n\n"
          "* Footnotes\n\n"
          "[fn:1] WrapSpaceNote\n"))
        (org-mode)
        (font-lock-ensure)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let* ((ws-ovs (cl-remove-if-not
                        (lambda (ov) (eq (overlay-get ov 'org-tufte) 'wrap-space))
                        (overlays-in (point-min) (point-max))))
               (r1 (tty-right-margin-text win 1)))
          (tty-assert "11a-wrap-space-overlay-placed"
                      (and (= (length ws-ovs) 1)
                           (equal (buffer-substring-no-properties
                                   (overlay-start (car ws-ovs))
                                   (overlay-end (car ws-ovs)))
                                  " ")
                           r1 (string-search "1. WrapSpaceNote" r1))
                      (format "ws-ovs=%d r1=%S" (length ws-ovs) r1)))
        (org-tufte-mode -1)
        (let ((left (cl-count-if (lambda (ov) (overlay-get ov 'org-tufte))
                                 (overlays-in (point-min) (point-max)))))
          (tty-assert "11b-wrap-space-overlay-cleaned"
                      (= left 0)
                      (format "left=%d" left)))
        (kill-buffer buf))

      ;; 12. Sidenotes preserve Org faces (links, emphasis) without shadow/bold defaults.
      (let ((buf (generate-new-buffer "*tty-12*"))
            (win (selected-window)))
        (switch-to-buffer buf)
        (insert
         (concat
          "Body with formatted note.[fn:1]\n"
          "Line two.\nLine three.\n"
          "Inline note.[fn:inl:plain *emph* [[https://example.com][INLINE_LINK]]]\n"
          "Line five.\n\n"
          "* Footnotes\n\n"
          "[fn:1] Plain *BOLD_NOTE* and [[https://example.com][HELPFUL_REF link]] end.\n"))
        (org-mode)
        (font-lock-ensure)
        (goto-char (point-min))
        (org-tufte-mode 1)
        (redisplay t)
        (let* ((r0 (tty-right-margin-text win 0))
               (r1 (tty-right-margin-text win 1))
               (r3 (tty-right-margin-text win 3))
               (r01 (concat (or r0 "") " " (or r1 "")))
               (bold-pos (and r0 (string-search "*BOLD_NOTE*" r0)))
               (link-pos (string-search "HELPFUL_REF" r01))
               (inl-emph (and r3 (string-search "*emph*" r3)))
               (inl-link (and r3 (string-search "INLINE_LINK" r3))))
          (tty-assert "12a-sidenote-preserves-bold-and-link-faces"
                      (and r0 bold-pos link-pos
                           (equal (get-text-property 0 'face r0)
                                  '(org-tufte-sidenote-number org-tufte-sidenote default))
                           (equal (get-text-property bold-pos 'face r0)
                                  '(bold org-tufte-sidenote default))
                           (let ((src (if (string-search "HELPFUL_REF" r0) r0 r1)))
                             (equal (get-text-property (string-search "HELPFUL_REF" src)
                                                       'face src)
                                    '(org-link org-tufte-sidenote default))))
                      (format "r0=%S r1=%S" r0 r1))
          (tty-assert "12b-inline-sidenote-strips-org-footnote-keeps-inner"
                      (and r3 inl-emph inl-link
                           (equal (get-text-property (string-search "plain" r3) 'face r3)
                                  '(org-tufte-sidenote default))
                           (equal (get-text-property inl-emph 'face r3)
                                  '(bold org-tufte-sidenote default))
                           (equal (get-text-property inl-link 'face r3)
                                  '(org-link org-tufte-sidenote default)))
                      (format "r3=%S" r3)))
        (org-tufte-mode -1)
        (kill-buffer buf))

      (tty-log "SUMMARY failures=%d\n" tty-test-failures)
      (kill-emacs (if (= tty-test-failures 0) 0 1)))
  (error
   (tty-log "ERROR %S\n" err)
   (kill-emacs 1)))
"""


def main() -> int:
    repo_dir = os.path.dirname(os.path.abspath(__file__))
    org_dir = os.environ.get("ORG_DIR", "").strip()
    master_fd, slave_fd = pty.openpty()
    # 40 rows x 120 columns TTY.
    fcntl.ioctl(slave_fd, termios.TIOCSWINSZ, struct.pack("HHHH", 40, 120, 0, 0))

    with tempfile.NamedTemporaryFile("w", suffix=".el", delete=False) as tf:
        tf.write(ELISP_TESTS)
        script_path = tf.name

    def setup_tty() -> None:
        os.setsid()
        fcntl.ioctl(slave_fd, termios.TIOCSCTTY, 0)
        os.dup2(slave_fd, 0)
        os.dup2(slave_fd, 1)
        if slave_fd > 2:
            os.close(slave_fd)
        os.close(master_fd)

    cmd = ["emacs", "-nw", "-Q"]
    if org_dir:
        cmd += ["-L", org_dir, "--eval", "(progn (require 'org-archive) (require 'org-clock))"]
    cmd += ["-L", repo_dir, "-l", script_path]

    env = os.environ.copy()
    env["TERM"] = "xterm-256color"

    proc = subprocess.Popen(
        cmd,
        stdin=slave_fd,
        stdout=slave_fd,
        stderr=subprocess.PIPE,
        preexec_fn=setup_tty,
        close_fds=False,
        env=env,
    )
    os.close(slave_fd)

    stdout_chunks: list[bytes] = []
    stderr_chunks: list[bytes] = []
    deadline = time.monotonic() + 30.0
    assert proc.stderr is not None
    stderr_fd = proc.stderr.fileno()

    try:
        while True:
            if time.monotonic() > deadline:
                proc.kill()
                print("FAIL timeout waiting for emacs -nw -Q", file=sys.stderr)
                return 1
            rlist, _, _ = select.select([master_fd, stderr_fd], [], [], 0.2)
            if master_fd in rlist:
                try:
                    data = os.read(master_fd, 65536)
                    if data:
                        stdout_chunks.append(data)
                except OSError:
                    pass
            if stderr_fd in rlist:
                chunk = os.read(stderr_fd, 65536)
                if chunk:
                    stderr_chunks.append(chunk)
            if proc.poll() is not None:
                while True:
                    chunk = os.read(stderr_fd, 65536)
                    if not chunk:
                        break
                    stderr_chunks.append(chunk)
                break
    finally:
        os.close(master_fd)
        proc.stderr.close()
        os.unlink(script_path)

    output = b"".join(stderr_chunks).decode("utf-8", errors="replace")
    tty_screen = b"".join(stdout_chunks).decode("utf-8", errors="replace")
    print(output, end="")
    if "AAA$" in tty_screen or "AAA\\" in tty_screen or "日$" in tty_screen or "日\\" in tty_screen:
        print("FAIL 5g-tty-glyph-leak (found $ or \\ truncation/wrap marker on bridged line)")
        return 1
    print("PASS 5g-tty-no-truncation-or-wrap-glyphs")
    ul_idx = tty_screen.find("NO_UL_BLEED_NOTE")
    if ul_idx < 0:
        print("FAIL 10c-tty-no-underline-bleed (NO_UL_BLEED_NOTE missing from PTY stream)")
        return 1
    ul_seg = tty_screen[max(0, ul_idx - 60):ul_idx + len("NO_UL_BLEED_NOTE")]
    # Gutter spaces before `3.' and note body after `3.' must not inherit link underline.
    link_end = ul_seg.find("right ")
    tail_seg = ul_seg[link_end + len("right "):] if link_end >= 0 else ul_seg
    lbl_idx = tail_seg.find("3.")
    gutter_seg = re.sub(r"(?:\x1b\[[0-9;]*m)+$", "", tail_seg[:lbl_idx]) if lbl_idx >= 0 else tail_seg
    body_seg = tail_seg[lbl_idx + len("3."):] if lbl_idx >= 0 else tail_seg
    if "\x1b[4m" in gutter_seg or ";4m" in gutter_seg or "\x1b[4m" in body_seg or ";4m" in body_seg:
        print(f"FAIL 10c-tty-no-underline-bleed (underline SGR bled into margin: {tail_seg!r})")
        return 1
    print("PASS 10c-tty-no-underline-bleed")
    tok_idx = tty_screen.find("WRAP_UL_TOK,")
    if tok_idx < 0:
        print("FAIL 11c-tty-wrap-space-not-underlined (WRAP_UL_TOK, missing from PTY stream)")
        return 1
    after_tok = tty_screen[tok_idx + len("WRAP_UL_TOK,"):tok_idx + len("WRAP_UL_TOK,") + 16]
    # Underline must turn off immediately after the comma (not after a trailing space).
    if after_tok.startswith(" "):
        print(f"FAIL 11c-tty-wrap-space-not-underlined (trailing space still underlined: {after_tok!r})")
        return 1
    print("PASS 11c-tty-wrap-space-not-underlined")
    ref_idx = tty_screen.find("HELPFUL_REF")
    if ref_idx < 0:
        print("FAIL 12c-tty-sidenote-link-underlined (HELPFUL_REF missing from PTY stream)")
        return 1
    ref_pre = tty_screen[max(0, ref_idx - 32):ref_idx]
    if "\x1b[4m" not in ref_pre and ";4m" not in ref_pre:
        print(f"FAIL 12c-tty-sidenote-link-underlined (missing underline SGR before link: {ref_pre!r})")
        return 1
    print("PASS 12c-tty-sidenote-link-underlined")
    if "SUMMARY failures=0" not in output or proc.returncode != 0:
        return 1
    return 0


if __name__ == "__main__":
    sys.exit(main())
