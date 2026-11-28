;;; hintsight.el --- Show completion-preview candidates in a bar next to point -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: November 28, 2026
;; Version: 0.1.0
;; Keywords: abbrev convenience
;; Homepage: https://github.com/agzam/hintsight.el
;; Package-Requires: ((emacs "30.1"))
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; The built-in completion preview shows one candidate at a time.
;; `hintsight-mode' lists a page of them in a bar on the screen row next
;; to point, numbered, the shown one highlighted; M-1 to M-5 insert the
;; candidate with that number.  It works wherever the preview is on.

;;; Code:

(require 'completion-preview)

(defgroup hintsight nil
  "Candidates of the completion preview in a bar next to point."
  :group 'completion-preview
  :prefix "hintsight-")

(defcustom hintsight-page-size 5
  "Maximum number of candidates on one page of the bar."
  :type 'natnum)

(defcustom hintsight-height 0.75
  "Height of the bar relative to the text, numbers included.
Multiplies with `hintsight-number-height'.  A product above 1.0 makes
the row under the bar taller, so the text below it jumps."
  :type 'number)

(defcustom hintsight-number-height 1.2
  "Height of the superscript numbers relative to the candidates."
  :type 'number)

(defface hintsight-bar '((t :inherit tooltip))
  "Face for the candidate bar.")

(defface hintsight-current '((t :inverse-video t))
  "Face for the current candidate in the bar.")

(defface hintsight-number '((t :foreground "orange"))
  "Face for the number before each candidate in the bar.")

(defvar-keymap hintsight-map
  :doc "Keymap active while `hintsight-mode' is on and a preview shows."
  "M-1" #'hintsight-insert
  "M-2" #'hintsight-insert
  "M-3" #'hintsight-insert
  "M-4" #'hintsight-insert
  "M-5" #'hintsight-insert)

(defconst hintsight--superscripts ["⁰" "¹" "²" "³" "⁴" "⁵" "⁶" "⁷" "⁸" "⁹"]
  "Superscript glyphs for the digits 0-9.")

(defvar hintsight--overlay nil
  "Overlay that shows the bar, moved to wherever a preview shows.")

(defvar hintsight--anchor nil
  "Cached (KEY X ROWS); see the function `hintsight--anchor'.")

(defvar hintsight--timer nil
  "Idle timer that draws the bar, or nil when none is pending.")

(defvar hintsight--keys nil
  "The alist that `hintsight-mode' adds to `emulation-mode-map-alists'.")

(defun hintsight--superscript (n)
  "Return the natural number N written in superscript digits."
  (mapconcat (lambda (c) (aref hintsight--superscripts (- c ?0)))
             (number-to-string n) ""))

(defun hintsight--preview ()
  "Return (BEG INDEX COMMON SUFFIXES) of the preview in this buffer, or nil.
The candidate shown is COMMON and the INDEXth of SUFFIXES; it completes
the text that starts at BEG."
  ;; The only reader of the private state of completion-preview.
  (when-let* ((ov (and completion-preview-active-mode completion-preview--overlay)))
    (list (overlay-get ov 'completion-preview-beg)
          (overlay-get ov 'completion-preview-index)
          (overlay-get ov 'completion-preview-common)
          (overlay-get ov 'completion-preview-suffixes))))

(defun hintsight--string (index common suffixes)
  "Return the bar for the page of SUFFIXES that holds the INDEXth one.
Each candidate is COMMON and a suffix, after its 1-based number on the
page; the candidate at INDEX is highlighted."
  (let* ((start (* (/ index hintsight-page-size) hintsight-page-size))
         (end (min (length suffixes) (+ start hintsight-page-size)))
         (cands (seq-map-indexed
                 (lambda (suffix i)
                   (let ((cand (substring-no-properties (concat common suffix))))
                     (concat (propertize (hintsight--superscript (1+ i))
                                         'face `((:height ,hintsight-number-height)
                                                 hintsight-number))
                             (if (= index (+ start i))
                                 (propertize cand 'face 'hintsight-current)
                               cand))))
                 (seq-subseq suffixes start end)))
         (str (concat (and (< 0 start) "← ")
                      (mapconcat #'identity cands "  ")
                      (and (< end (length suffixes)) " →"))))
    (add-face-text-property 0 (length str) `(:height ,hintsight-height) nil str)
    ;; `default' last: an overlay string takes the face of the text under it.
    (add-face-text-property 0 (length str) 'hintsight-bar t str)
    (add-face-text-property 0 (length str) 'default t str)
    str))

(defun hintsight--anchor (beg)
  "Return (X ROWS) for a bar next to BEG, or nil when BEG is off-window.
X is the pixel x of BEG past the line numbers.  ROWS is 1 for the screen
row below BEG, or -1 for the row above when no full row fits below."
  ;; Cached: `pos-visible-in-window-p' formats the mode line on every call.
  (let ((key (list (selected-window) (current-buffer) beg
                   (window-start) (window-hscroll)
                   (save-excursion (goto-char beg) (vertical-motion 0) (point)))))
    (unless (equal key (car hintsight--anchor))
      (setq hintsight--anchor
            (cons key
                  (pcase (pos-visible-in-window-p beg nil t)
                    (`(,x ,y . ,_)
                     (list (- x (line-number-display-width t))
                           (if (< (+ (window-header-line-height)
                                     (window-tab-line-height)
                                     (window-body-height nil t))
                                  (+ y (* 2 (default-line-height))))
                               -1
                             1)))))))
    (cdr hintsight--anchor)))

(defun hintsight--width (str)
  "Return the pixel width of STR as the faces of this buffer draw it."
  ;; `string-pixel-width' of Emacs 30 ignores this buffer's face remappings.
  (let ((remap face-remapping-alist))
    (with-temp-buffer
      (setq-local face-remapping-alist remap)
      (insert str)
      (car (buffer-text-pixel-size nil nil t)))))

(defun hintsight--fit (str max)
  "Return (STR . PIXELS), with STR cut at its end to fit MAX pixels."
  (let ((width (hintsight--width str)))
    (if (<= width max)
        (cons str width)
      (let ((cut (truncate-string-to-width
                  str (max 0 (floor (* (string-width str) max) width)))))
        (cons cut (hintsight--width cut))))))

(defun hintsight--gap (spec &optional face)
  "Return a space in FACE that displays as the stretch SPEC."
  (propertize " " 'display (cons 'space spec) 'face face))

(defun hintsight--indent (x &optional fresh)
  "Return the space that moves a bar after the end of this row to pixel X.
FRESH non-nil means the bar starts a row of its own."
  (let ((row (save-excursion (vertical-motion 0) (point))))
    (hintsight--gap
     ;; `:align-to' counts from the start of the line, not of a wrapped row.
     (if (or fresh (= row (pos-bol)))
         `(:align-to (,(+ x (* (frame-char-width) (window-hscroll)))))
       `(:width (,(max 0 (- x (car (window-text-pixel-size nil row (point)))))))))))

(defun hintsight--span (x width rows)
  "Return (START END PIXELS) for the text WIDTH pixels on from pixel X.
The text is on the screen row ROWS rows from point; nil without such a
row.  PIXELS is the width of that text.  Leaves point at END."
  (let ((cw (frame-char-width)))
    (when (= rows (vertical-motion (cons (/ (float x) cw) rows)))
      (let ((start (point))
            ;; Rounded up to the next column, so END is never short of WIDTH.
            (end (progn (vertical-motion (cons (/ (float (+ x width cw -1)) cw) 0))
                        (point))))
        (list start end (if (< start end)
                            (car (window-text-pixel-size nil start end t))
                          0))))))

(defun hintsight--spot (beg str)
  "Return (START END STRING) that shows STR on the row next to BEG, or nil.
STRING replaces the text from START to END and is as wide as that text,
so the rest of the row stays put.  When START equals END, STRING goes
before START."
  (pcase-let* ((`(,at ,rows) (hintsight--anchor beg))
               (room (- (window-body-width nil t) (line-number-display-width t)
                        (frame-char-width)))
               (`(,str . ,width) (hintsight--fit str room))
               (pad (lambda (pixels)
                      (if (< 0 pixels)
                          (hintsight--gap `(:width (,pixels)) 'hintsight-bar)
                        ""))))
    (when at
      (save-excursion
        (goto-char beg)
        (pcase-let* ((x (max 0 (min at (- room width))))
                     (`(,start ,end ,over) (hintsight--span x width rows)))
          (cond
           ;; No row below BEG: open one after the end of the buffer.
           ((null start)
            (when (= rows 1)
              (list (point-max) (point-max)
                    (concat "\n" (hintsight--indent x t) str))))
           ((and (eolp) (= start end))
            (list end end (concat (hintsight--indent x) str)))
           ((or (eolp) (<= width over))
            (list start end (concat str (funcall pad (- over width)))))
           ;; The row wraps before the bar ends: a wider STRING would
           ;; rewrap the paragraph, so move the bar left and cut what is over.
           (t
            (pcase-let* ((`(,start ,end ,over)
                          (hintsight--span (max 0 (- x (- width over))) width 0))
                         (`(,str . ,width) (hintsight--fit str over)))
              (when (< start end)
                (list start end (concat str (funcall pad (- over width)))))))))))))

(defun hintsight--draw ()
  "Draw the bar for the selected window, or remove it.
Gives up when input arrives and leaves the bar as it was."
  (setq hintsight--timer nil)
  (with-current-buffer (window-buffer)
    (let* ((bar (or hintsight--overlay
                    (setq hintsight--overlay (make-overlay 1 1 nil t t))))
           (old (and (overlay-buffer bar)
                     (list (overlay-start bar) (overlay-end bar) (overlay-buffer bar)))))
      ;; Detached first: a bar left in place skews the rows measured below.
      (delete-overlay bar)
      (pcase (while-no-input
               (when-let* ((preview (hintsight--preview)))
                 (hintsight--spot (car preview)
                                  (apply #'hintsight--string (cdr preview)))))
        ('t
         (when old (apply #'move-overlay bar old))
         (hintsight--refresh))
        (`(,start ,end ,string)
         (move-overlay bar start end (current-buffer))
         (overlay-put bar 'window (selected-window))
         ;; STRING is not the `display' value: stretches inside one do not render.
         (overlay-put bar 'display (and (< start end) ""))
         (overlay-put bar 'before-string string))
        (_ (setq hintsight--anchor nil))))))

(defun hintsight--refresh ()
  "Draw the bar anew, or remove it, once Emacs is idle.
Without a preview to show or a bar to remove, do nothing.  Idle, because
finding the bar's row walks the whole line, slow in a long wrapped one."
  (when (and (not hintsight--timer)
             (or completion-preview-active-mode
                 (and hintsight--overlay (overlay-buffer hintsight--overlay))))
    (setq hintsight--timer (run-with-idle-timer 0 nil #'hintsight--draw))))

(defun hintsight-insert (n)
  "Insert the Nth candidate of the page the bar shows.
Interactively, N is the digit of the key that runs this command, or else
the prefix argument."
  (interactive
   (list (let ((key (event-basic-type last-command-event)))
           (if (and (characterp key) (<= ?1 key ?9))
               (- key ?0)
             (prefix-numeric-value current-prefix-arg))))
   completion-preview-active-mode)
  (when-let* ((preview (hintsight--preview)))
    (pcase-let* ((`(,_ ,index ,_ ,suffixes) preview)
                 (target (+ (* (/ index hintsight-page-size) hintsight-page-size)
                            n -1)))
      (when (and (<= 1 n hintsight-page-size) (< target (length suffixes)))
        ;; Cycling skips candidates the typed text no longer matches, so
        ;; it can land on another one than TARGET.
        (let ((completion-preview-message-format nil))
          (unless (= index target)
            (completion-preview-next-candidate (- target index))))
        (when (eql target (nth 1 (hintsight--preview)))
          (completion-preview-insert))))))

;;;###autoload
(define-minor-mode hintsight-mode
  "Show the candidates of the completion preview in a bar next to point.
While a preview shows, the keys of `hintsight-map' are active:

\\{hintsight-map}"
  :global t
  (if hintsight-mode
      (progn
        ;; The mode hook misses cycling and a preview updated in place;
        ;; `post-command-hook' misses an update run by an idle timer.
        (add-hook 'completion-preview-active-mode-hook #'hintsight--refresh)
        (add-hook 'post-command-hook #'hintsight--refresh)
        ;; Ahead of every minor mode map, the preview's own included.
        (setq hintsight--keys `((completion-preview-active-mode . ,hintsight-map)))
        (add-to-list 'emulation-mode-map-alists 'hintsight--keys))
    (remove-hook 'completion-preview-active-mode-hook #'hintsight--refresh)
    (remove-hook 'post-command-hook #'hintsight--refresh)
    (setq emulation-mode-map-alists (remq 'hintsight--keys emulation-mode-map-alists))
    (when hintsight--timer (cancel-timer hintsight--timer))
    (when hintsight--overlay (delete-overlay hintsight--overlay))
    (setq hintsight--timer nil
          hintsight--anchor nil)))

(provide 'hintsight)
;;; hintsight.el ends here
