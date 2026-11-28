;;; hintsight-gui-check.el --- Pixel geometry of the bar in a GUI frame -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;; A terminal draws every glyph in one cell, so face heights and variable
;; pitch need a GUI frame.  Load this file there and call
;; `hintsight-gui-check': it draws no frame and returns a table of seven cases.
;;
;;; Code:

(require 'hintsight)

(defconst hintsight-gui-check--suffixes
  '("rel" "oque" "nacle" "ometer" "racuda" "ricade" "tender")
  "What follows \"bar\" in each candidate of the check.")

(defconst hintsight-gui-check--filler
  (concat "one two three four five six seven eight nine ten eleven twelve "
          "thirteen fourteen fifteen sixteen seventeen eighteen nineteen "
          "twenty thirty forty fifty sixty seventy eighty ninety hundred")
  "A paragraph that wraps in any frame narrower than a few hundred columns.")

(defconst hintsight-gui-check--cases
  `(("long row" ,(concat "word bar\n" (substring hintsight-gui-check--filler 0 70) "\nlast\n")
     "word " nil)
    ("short row" ,(concat (make-string 20 ?x) " bar\nshort\nlast\n") "x " nil)
    ("end of buffer" "tail word bar" "word " nil)
    ("wrapped" ,(concat (string-replace "four five" "four bar five"
                                        (concat hintsight-gui-check--filler " "
                                                hintsight-gui-check--filler))
                        "\n\nlast\n")
     "three four " ((truncate-lines nil) (word-wrap t)))
    ("wrapped, equal line and wrap prefixes"
     ,(concat (string-replace "four five" "four bar five"
                              (concat hintsight-gui-check--filler " "
                                      hintsight-gui-check--filler))
              "\n\nlast\n")
     "three four " ((truncate-lines nil) (word-wrap t) (line-prefix "  ") (wrap-prefix "  ")))
    ("default at 1.4 height" ,(concat "word bar\n" (substring hintsight-gui-check--filler 0 70)
                                      "\nlast\n")
     "word " nil (:height 1.4))
    ("default in variable pitch" ,(concat "word bar\n" (substring hintsight-gui-check--filler 0 70)
                                          "\nlast\n")
     "word " nil variable-pitch))
  "Each case as (LABEL TEXT AFTER SETTINGS REMAP).
The word bar starts right after AFTER.  SETTINGS are (VARIABLE VALUE)
lists; REMAP, when non-nil, is a face spec `default' is remapped to.")

(defun hintsight-gui-check--measure (end)
  "Return (X HEIGHT ROWS) of the shown buffer, X the pixel x of END or nil."
  (list (and (< end (point-max))
             (not (eq (char-after end) ?\n))
             (car (pos-visible-in-window-p end nil t)))
        (cdr (window-text-pixel-size nil (point-min) (point-max)))
        (count-screen-lines (point-min) (point-max))))

(defun hintsight-gui-check--case (label text after settings &optional remap)
  "Return the table row of the case LABEL; see `hintsight-gui-check--cases'.
TEXT, AFTER, SETTINGS and REMAP are the fields of the case."
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (insert text)
    (pcase-dolist (`(,variable ,value) settings)
      (set (make-local-variable variable) value))
    (when remap
      (face-remap-add-relative 'default remap))
    (set-window-start (selected-window) (point-min))
    (goto-char (point-min))
    (search-forward after)
    (let* ((beg (point))
           (spot (hintsight--spot beg (hintsight--string 0 "bar" hintsight-gui-check--suffixes))))
      (if (not spot)
          (list label "no spot" nil nil nil)
        (pcase-let* ((`(,start ,end ,string) spot)
                     (without (hintsight-gui-check--measure end))
                     (bar (make-overlay start end nil t t)))
          (overlay-put bar 'window (selected-window))
          (overlay-put bar 'display (and (< start end) ""))
          (overlay-put bar 'before-string string)
          (let* ((with (hintsight-gui-check--measure end))
                 (extra-row (= start end (point-max))))
            (delete-overlay bar)
            (list label
                  (if (if extra-row
                          (and (equal (car with) (car without))
                               (= (nth 2 with) (1+ (nth 2 without)))
                               (= (nth 1 with) (+ (nth 1 without) (default-line-height))))
                        (equal with without))
                      "equal"
                    "DIFFERENT")
                  (list (car without) (car with))
                  (list (nth 1 without) (nth 1 with))
                  (list (nth 2 without) (nth 2 with)))))))))

(defun hintsight-gui-check ()
  "Return a table of the bar's geometry in seven cases of the selected window.
Each row says whether the text after the bar, the buffer's pixel height
and its screen rows stay as they are without the bar."
  (unless (display-graphic-p)
    (user-error "The check needs a GUI frame"))
  (let ((hintsight--anchor nil))
    (save-window-excursion
      (cons '("case" "verdict" "x after (without with)" "height" "rows")
            (mapcar (lambda (case) (apply #'hintsight-gui-check--case case))
                    hintsight-gui-check--cases)))))

;;; hintsight-gui-check.el ends here
