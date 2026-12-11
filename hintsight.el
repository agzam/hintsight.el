;;; hintsight.el --- Better completion-preview candidates, shown in a bar -*- lexical-binding: t; -*-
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
;; Package-Requires: ((emacs "31.1") (cape "2.10"))
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; `hintsight-mode' lists a page of completion-preview's candidates in a
;; bar next to point; M-1 to M-5 insert them.  For better candidates,
;; `hintsight-completion-at-point' offers buffer words, the nearest first,
;; then frequent words, and `hintsight-sort' puts words near point first.

;;; Code:

(require 'cape)
(require 'color)
(require 'completion-preview)
(require 'subr-x)

(defgroup hintsight nil
  "Better candidates for the completion preview, and a bar that lists them."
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

(defface hintsight-bar '((t))
  "Face for the candidate bar.
Colors it leaves unset come from the default face: the background tinted
toward the text, and the text a shade stronger than the buffer's.")

(defface hintsight-current '((t :weight bold))
  "Face for the current candidate in the bar.
A background it leaves unset is the default one tinted toward the color
of `completions-common-part'.")

(defface hintsight-number '((t))
  "Face for the number before each candidate in the bar.
A foreground it leaves unset is the color of `completions-common-part',
shaded until it reads well on the bar.")

(defvar-keymap hintsight-map
  :doc "Keymap active while `hintsight-mode' is on and a preview shows."
  "M-1" #'hintsight-insert
  "M-2" #'hintsight-insert
  "M-3" #'hintsight-insert
  "M-4" #'hintsight-insert
  "M-5" #'hintsight-insert
  "M-o" #'hintsight-echo-area-mode)

(defvar-keymap hintsight-undo-map
  :doc "Keymap active for one key after the preview inserts a candidate."
  "DEL" #'hintsight-undo-insert
  "<backspace>" #'hintsight-undo-insert)

(defconst hintsight--superscripts ["⁰" "¹" "²" "³" "⁴" "⁵" "⁶" "⁷" "⁸" "⁹"]
  "Superscript glyphs for the digits 0-9.")

(defvar hintsight--overlay nil
  "Overlay that shows the bar, moved to wherever a preview shows.")

(defvar hintsight--anchor nil
  "Cached (KEY X ROWS); see the function `hintsight--anchor'.")

(defvar hintsight--colors nil
  "Cached (KEY BAR CURRENT NUMBER); see the function `hintsight--colors'.")

(defvar hintsight--timer nil
  "Idle timer that draws the bar, or nil when none is pending.")

(defvar hintsight--echoed nil
  "The bar last shown in the echo area, or nil.")

(defvar hintsight-echo-area-mode)

(defvar hintsight--keys nil
  "The alist that `hintsight-mode' adds to `emulation-mode-map-alists'.")

(defvar hintsight--inserted nil
  "(BUFFER POINT TICK OVERLAY GROUP SUGGESTION) of the last insertion.
See `hintsight--insert-a'.")

(defun hintsight--superscript (n)
  "Return the natural number N written in superscript digits."
  (mapconcat (lambda (c) (aref hintsight--superscripts (- c ?0)))
             (number-to-string n) ""))

(defun hintsight--preview ()
  "Return (BEG INDEX COMMON SUFFIXES PROPS) of the preview here, or nil.
The candidate shown is COMMON and the INDEXth of SUFFIXES; it completes
the text that starts at BEG.  PROPS is the plist of its capf."
  ;; Reads private state of completion-preview; `hintsight-undo-insert' writes it.
  (when-let* ((ov (and completion-preview-active-mode completion-preview--overlay)))
    (list (overlay-get ov 'completion-preview-beg)
          (overlay-get ov 'completion-preview-index)
          (overlay-get ov 'completion-preview-common)
          (overlay-get ov 'completion-preview-suffixes)
          (overlay-get ov 'completion-preview-props))))

(defun hintsight--mix (from to amount)
  "Return the RGB color FROM with AMOUNT, 0.0 to 1.0, of the RGB color TO."
  (seq-mapn (lambda (a b) (+ a (* amount (- b a)))) from to))

(defun hintsight--luminance (rgb)
  "Return the relative luminance of the RGB color, as WCAG 2 defines it."
  (seq-reduce #'+ (seq-mapn (lambda (c weight)
                              (* weight (if (<= c 0.04045)
                                            (/ c 12.92)
                                          (expt (/ (+ c 0.055) 1.055) 2.4))))
                            rgb '(0.2126 0.7152 0.0722))
              0))

(defun hintsight--contrast (a b)
  "Return the contrast ratio of the RGB colors A and B, as WCAG 2 defines it."
  (let ((la (hintsight--luminance a))
        (lb (hintsight--luminance b)))
    (/ (+ (max la lb) 0.05) (+ (min la lb) 0.05))))

(defun hintsight--palette (fg bg accent)
  "Return (BAR CURRENT NUMBER), face plists made of the RGB colors of a theme.
FG and BG are the colors of the default face, ACCENT the foreground of
`completions-common-part'."
  (let* ((bar (hintsight--mix bg fg 0.1))
         ;; A shade past the buffer's text, which is larger than the bar's.
         (ink (hintsight--mix fg (if (color-dark-p bg) '(1.0 1.0 1.0) '(0.0 0.0 0.0)) 0.4))
         ;; 4.5 is the contrast that WCAG asks of body text.
         (number (seq-find (lambda (rgb) (<= 4.5 (hintsight--contrast rgb bar)))
                           (mapcar (lambda (step) (hintsight--mix accent ink (/ step 10.0)))
                                   (number-sequence 0 10))
                           ink))
         (hex (lambda (rgb) (apply #'color-rgb-to-hex (append rgb '(2))))))
    (list (list :background (funcall hex bar) :foreground (funcall hex ink))
          (list :background (funcall hex (hintsight--mix bg accent 0.3)))
          (list :foreground (funcall hex number)))))

(defun hintsight--colors ()
  "Return (BAR CURRENT NUMBER), face plists of the colors the faces leave unset.
They follow the default face and `completions-common-part'.  Where the
default colors are unknown, as on some terminals, they borrow `tooltip'."
  (let ((names (list (face-foreground 'default nil t)
                     (face-background 'default nil t)
                     (face-foreground 'completions-common-part nil 'default))))
    (unless (equal names (car hintsight--colors))
      (setq hintsight--colors
            (cons names
                  (if-let* ((rgbs (mapcar #'color-name-to-rgb names))
                            ((not (memq nil rgbs))))
                      (apply #'hintsight--palette rgbs)
                    '((:inherit tooltip) (:inverse-video t) (:inherit shadow))))))
    (cdr hintsight--colors)))

(defun hintsight--string (index common suffixes)
  "Return the bar for the INDEXth of SUFFIXES and the rest of its page.
Each candidate is COMMON and a suffix, after its 1-based number on the
page; the candidate at INDEX is highlighted."
  (pcase-let* ((`(,bar ,current ,number) (hintsight--colors))
               (start (* (/ index hintsight-page-size) hintsight-page-size))
               (end (min (length suffixes) (+ start hintsight-page-size)))
               (cands (seq-map-indexed
                       (lambda (suffix i)
                         (let ((cand (substring-no-properties (concat common suffix))))
                           (concat (propertize (hintsight--superscript (1+ i))
                                               'face `((:height ,hintsight-number-height)
                                                       hintsight-number ,number))
                                   (if (= index (+ start i))
                                       (propertize cand 'face `(hintsight-current ,current))
                                     cand))))
                       (seq-subseq suffixes start end)))
               (str (concat (and (< 0 start) "← ")
                            (mapconcat #'identity cands "  ")
                            (and (< end (length suffixes)) " →"))))
    (add-face-text-property 0 (length str) `(:height ,hintsight-height) nil str)
    ;; Each face goes before the colors that fill what it leaves unset, and
    ;; `default' goes last: an overlay string takes the face of the text under it.
    (add-face-text-property 0 (length str) 'hintsight-bar t str)
    (add-face-text-property 0 (length str) bar t str)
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
  "Return the space between the end of this row and a bar at pixel X.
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
  "Return (START END STRING) for STR on the row next to BEG, or nil.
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
                                  (apply #'hintsight--string (take 3 (cdr preview))))))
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

(defun hintsight--hide ()
  "Take the bar off the screen and cancel a pending draw.
A message that replaced the bar in the echo area stays."
  (when hintsight--timer
    (cancel-timer hintsight--timer))
  (when hintsight--overlay
    (delete-overlay hintsight--overlay))
  (when (and hintsight--echoed (equal (current-message) hintsight--echoed))
    (message nil))
  (setq hintsight--timer nil
        hintsight--anchor nil
        hintsight--echoed nil))

(defun hintsight--echo ()
  "Show the bar in the echo area, or take it off when no preview shows.
The bar is that of the preview in the selected window."
  (if-let* ((preview (with-current-buffer (window-buffer) (hintsight--preview))))
      (let ((bar (apply #'hintsight--string (take 3 (cdr preview))))
            (message-log-max nil)
            (message-truncate-lines t))
        (setq hintsight--echoed bar)
        ;; The preview's mode hook and `post-command-hook' ask in one command.
        (unless (equal-including-properties bar (current-message))
          (message "%s" bar)))
    (when hintsight--echoed
      (hintsight--hide))))

(defun hintsight--refresh ()
  "Draw the bar anew or remove it: in the echo area at once, else once idle.
At once, since each key clears the echo area; idle, since finding the row
next to point walks the whole line, slow in a long wrapped one.  Without a
preview to show or a bar to remove, do nothing."
  (if hintsight-echo-area-mode
      (hintsight--echo)
    (when (and (not hintsight--timer)
               (or completion-preview-active-mode
                   (and hintsight--overlay (overlay-buffer hintsight--overlay))))
      (setq hintsight--timer (run-with-idle-timer 0 nil #'hintsight--draw)))))

(defun hintsight-insert (n)
  "Insert the Nth candidate of the page on the bar.
Interactively, N is the digit of the key that runs this command, or else
the prefix argument."
  (interactive
   (list (let ((key (event-basic-type last-command-event)))
           (if (and (characterp key) (<= ?1 key ?9))
               (- key ?0)
             (prefix-numeric-value current-prefix-arg))))
   completion-preview-active-mode)
  (when-let* ((preview (hintsight--preview)))
    (pcase-let* ((`(,_ ,index ,_ ,suffixes . ,_) preview)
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
While a preview shows, keys of `hintsight-map' insert from the bar or move it.
For one key after the preview inserts a candidate, the keys of
`hintsight-undo-map' take it back."
  :global t
  (if hintsight-mode
      (progn
        ;; The mode hook misses cycling and a preview updated in place;
        ;; `post-command-hook' misses an update run by an idle timer.
        (add-hook 'completion-preview-active-mode-hook #'hintsight--refresh)
        (add-hook 'post-command-hook #'hintsight--refresh)
        ;; Ahead of every minor mode map, the preview's own included.
        (setq hintsight--keys `((completion-preview-active-mode . ,hintsight-map)))
        (add-to-list 'emulation-mode-map-alists 'hintsight--keys)
        (advice-add 'completion-preview-insert :around #'hintsight--insert-a))
    (remove-hook 'completion-preview-active-mode-hook #'hintsight--refresh)
    (remove-hook 'post-command-hook #'hintsight--refresh)
    (setq emulation-mode-map-alists (remq 'hintsight--keys emulation-mode-map-alists))
    (advice-remove 'completion-preview-insert #'hintsight--insert-a)
    (hintsight--hide)
    (setq hintsight--inserted nil)))

;;;###autoload
(define-minor-mode hintsight-echo-area-mode
  "Show the bar of `hintsight-mode' in the echo area, not next to point.
\\<hintsight-map>\\[hintsight-echo-area-mode] toggles it while a preview shows.
Other messages, eldoc's among them, replace the bar until the next key."
  :global t
  ;; The preview's post-command function would hide it after this command.
  (when completion-preview-active-mode
    (completion-preview--inhibit-update))
  (hintsight--hide)
  (when hintsight-mode
    (hintsight--refresh)))

;;; Candidates: words near point, then frequent words

(defcustom hintsight-word-file (locate-user-emacs-file "hintsight-words.txt")
  "File of words, one per line, the most frequent first.
`hintsight-fetch-words' writes it, and `hintsight-completion-at-point'
offers its words after the words of the buffers.  The lists of the
languages of `hintsight-input-method-languages' sit next to it."
  :type 'file)

(defcustom hintsight-word-fallback "/usr/share/dict/words"
  "Word list to read while `hintsight-word-file' does not exist."
  :type 'file)

(defcustom hintsight-word-source "https://norvig.com/ngrams/count_1w.txt"
  "URL of the word counts that `hintsight-fetch-words' reads.
Each line holds a word, a tab and its count, the most frequent first."
  :type 'string)

(defcustom hintsight-input-method-languages nil
  "Alist from an input method to the code of the language it types.
While such a method is on, `hintsight-completion-at-point' offers the
words of the list of its language first.  Write that list with
\\[universal-argument] \\[hintsight-fetch-words]."
  :type '(alist :key-type (string :tag "Input method")
                :value-type (string :tag "Language code")))

(defcustom hintsight-language-word-source
  "https://raw.githubusercontent.com/hermitdave/FrequencyWords/master/content/2018/%s/%s_50k.txt"
  "URL of the word counts of a language, each %s standing for its code.
Each line holds a word, a space and its count, the most frequent first."
  :type 'string)

(defcustom hintsight-near-point-chars 4000
  "How far `hintsight-sort' looks each way from point, about a screenful."
  :type 'natnum)

(defconst hintsight--blocklist
  (rx bos (or "porn" "fuck" "shit" "cunt" "nigg" "whore" "slut" "bitch"
              "pussy" "asshole"
              "puta" "puto" "mierd" "coño" "cabron" "cabrón" "pendej" "joder"
              "jodid" "maric" "chinga" "verga" "culo"
              "бля" "хуй" "хуе" "хуё" "хуя" "оху" "пизд" "ебат" "ебан" "ебал"
              "ёб" "заеб" "уеб" "выеб" "мудак" "мудил" "пидор" "пидар" "сука"
              "сучк" "шлюх" "гандон"))
  "What `hintsight-fetch-words' drops, so the preview never offers a slur.")

(defvar hintsight--word-cache nil
  "Alist from each word list read to its index.")

(defvar hintsight--word-timer nil
  "Idle timer that reads the next word list, or nil when none is pending.")

(defun hintsight--word-list ()
  "Return the word list to read: `hintsight-word-file', else the fallback."
  (seq-find #'file-readable-p (list hintsight-word-file hintsight-word-fallback)))

(defun hintsight--language-file (language)
  "Return the word list of LANGUAGE, next to `hintsight-word-file'."
  (concat (file-name-sans-extension hintsight-word-file) "-" language
          (file-name-extension hintsight-word-file t)))

(defun hintsight--word-lists ()
  "Return the readable word lists, that of the input method's language first.
The default list follows, then those of the other languages."
  (let ((current (cdr (assoc current-input-method hintsight-input-method-languages))))
    (thread-last (seq-uniq (mapcar #'cdr hintsight-input-method-languages))
                 (seq-remove (lambda (language) (equal language current)))
                 (mapcar #'hintsight--language-file)
                 (cons (hintsight--word-list))
                 (append (and current (list (hintsight--language-file current))))
                 (seq-filter (lambda (file) (and file (file-readable-p file))))
                 (seq-uniq))))

(defun hintsight--word-index (file)
  "Return a hash from lowercase 3-letter prefix to the words of FILE.
The words keep the order of the file.  Read FILE unless read before."
  (or (cdr (assoc file hintsight--word-cache))
      (let ((index (make-hash-table :test #'equal)))
        (with-temp-buffer
          (insert-file-contents file)
          (dolist (word (nreverse (split-string (buffer-string) "\n" t)))
            (when (<= 3 (length word))
              (push word (gethash (downcase (substring word 0 3)) index)))))
        (push (cons file index) hintsight--word-cache)
        index)))

(defun hintsight--read-words-when-idle ()
  "Read the next word list not read yet once Emacs is idle, unless pending."
  (unless (or hintsight--word-timer
              (seq-every-p (lambda (file) (assoc file hintsight--word-cache))
                           (hintsight--word-lists)))
    ;; Past the idle time so far, so a list read already idle has a successor.
    (setq hintsight--word-timer
          (run-with-idle-timer (time-add (or (current-idle-time) 0) 0.5) nil
                               #'hintsight--read-words))))

(defun hintsight--read-words ()
  "Read the next word list not read yet, then wait for the next idle."
  (setq hintsight--word-timer nil)
  (when-let* ((file (seq-find (lambda (file) (not (assoc file hintsight--word-cache)))
                              (hintsight--word-lists))))
    (hintsight--word-index file)
    (hintsight--read-words-when-idle)))

(defun hintsight--words (prefix)
  "Return the words of the lists that start with PREFIX, most frequent first.
Lists come in the order of `hintsight--word-lists'; one not read yet
offers nothing, and gets read once Emacs is idle.  Each word keeps PREFIX
as typed; after an all-caps PREFIX the rest is upcased."
  (when (<= 3 (length prefix))
    ;; Reading takes a tenth of a second or more, too long inside a key.
    (hintsight--read-words-when-idle)
    (let ((len (length prefix))
          (key (downcase (substring prefix 0 3)))
          (tail-case (if (and (string= prefix (upcase prefix))
                              (not (string= prefix (downcase prefix))))
                         #'upcase
                       #'identity)))
      (thread-last (hintsight--word-lists)
                   (seq-keep (lambda (file) (cdr (assoc file hintsight--word-cache))))
                   (seq-mapcat (lambda (index) (gethash key index)))
                   (seq-filter (lambda (word)
                                 (and (< len (length word))
                                      (string-prefix-p prefix word t))))
                   (mapcar (lambda (word)
                             (concat prefix (funcall tail-case (substring word len)))))
                   (seq-uniq)))))

(defun hintsight--misspelled (words language)
  "Return a hash set of the WORDS that the aspell dictionary LANGUAGE rejects.
Nil when aspell fails, as without that dictionary."
  (with-temp-buffer
    (insert (string-join words "\n"))
    (let ((coding-system-for-read 'utf-8)
          (coding-system-for-write 'utf-8))
      (when (eql 0 (call-process-region (point-min) (point-max) "aspell" t t nil
                                        (concat "--lang=" language) "--encoding=utf-8"
                                        "list"))
        (let ((set (make-hash-table :test #'equal)))
          (dolist (word (split-string (buffer-string) "\n" t) set)
            (puthash word t set)))))))

;;;###autoload
(defun hintsight-fetch-words (&optional language)
  "Write the word list of LANGUAGE, a code like \"ru\", or the default list.
The words come from `hintsight-language-word-source', or for the default
list `hintsight-word-source'; aspell's dictionary, if any, checks them.
Interactively, a prefix argument reads LANGUAGE."
  (interactive
   (list (and current-prefix-arg
              (completing-read "Language: "
                               (seq-uniq (mapcar #'cdr hintsight-input-method-languages))))))
  (let* ((file (if language (hintsight--language-file language) hintsight-word-file))
         (dictionary (or language "en"))
         (words (with-temp-buffer
                  (url-insert-file-contents
                   (if language
                       (format hintsight-language-word-source language language)
                     hintsight-word-source))
                  (thread-last (split-string (buffer-string) "\n" t)
                               (take 100000)
                               (mapcar (lambda (line) (car (split-string line "[ \t]"))))
                               (seq-remove (lambda (word)
                                             (or (< (length word) 3)
                                                 (string-match-p hintsight--blocklist
                                                                 word)))))))
         (kept (if-let* (((executable-find "aspell"))
                         (bad (hintsight--misspelled words dictionary))
                         (bad-capitalized (hintsight--misspelled
                                           (mapcar #'capitalize (hash-table-keys bad))
                                           dictionary)))
                   (seq-keep (lambda (word)
                               (cond ((not (gethash word bad)) word)
                                     ((not (gethash (capitalize word) bad-capitalized))
                                      (capitalize word))))
                             words)
                 words)))
    (make-directory (file-name-directory file) t)
    (let ((coding-system-for-write 'utf-8))
      (with-temp-file file
        (insert (string-join kept "\n") "\n")))
    (setq hintsight--word-cache nil)
    (message "Wrote %d words to %s" (length kept) file)))

(defun hintsight--near-point-words (prefix)
  "Return the symbols near point that start with PREFIX, the nearest first.
Symbols above point come before those below, as `dabbrev-expand' finds them."
  (let* ((pos (point))
         (from (max (point-min) (- pos hintsight-near-point-chars)))
         (to (min (point-max) (+ pos hintsight-near-point-chars)))
         (regexp (concat "\\_<" (regexp-quote prefix) "\\(?:\\sw\\|\\s_\\)*"))
         (case-fold-search nil)
         (hits (save-excursion
                 (goto-char from)
                 (let (found)
                   ;; A buffer search yields no sequence to map over.
                   (while (re-search-forward regexp to t)
                     (unless (<= (match-beginning 0) pos (match-end 0))
                       ;; A hit below point weighs more than any hit above it.
                       (push (cons (match-string-no-properties 0)
                                   (if (< (match-end 0) pos)
                                       (- pos (match-end 0))
                                     (- (match-beginning 0) from)))
                             found)))
                   found))))
    (thread-last (sort hits :key #'cdr)
                 (mapcar #'car)
                 (seq-uniq))))

(defun hintsight--sort-by-proximity (cands)
  "Put the CANDS that occur near point first, the nearest first."
  (if-let* (((cdr cands))
            (prefix (try-completion "" cands))
            ((stringp prefix))
            ((< 0 (length prefix)))
            (near (hintsight--near-point-words prefix)))
      (let ((ranks (make-hash-table :test #'equal)))
        (seq-do-indexed (lambda (word i) (puthash word i ranks)) near)
        (sort cands :key (lambda (cand) (gethash cand ranks most-positive-fixnum))))
    cands))

;;;###autoload
(defun hintsight-sort (cands)
  "Sort CANDS for the preview: words near point first, then the shortest.
Fit for `completion-preview-sort-function'."
  (hintsight--sort-by-proximity
   (sort cands :key (lambda (cand) (cons (length cand) cand)))))

;;;###autoload
(defun hintsight-completion-at-point ()
  "Complete the word at point from the words of the buffers, then of the list.
Buffer words come nearest first.  Words of `hintsight-word-file' follow,
the most frequent first, and only after a plain word."
  (pcase (cape-dabbrev)
    (`(,beg ,end ,table . ,_)
     (let* ((prefix (buffer-substring-no-properties beg end))
            (buffer-words (hintsight-sort (all-completions prefix table)))
            (in-buffer (let ((set (make-hash-table :test #'equal)))
                         (dolist (word buffer-words set) (puthash word t set))))
            (list-words (and (string-match-p "\\`[[:alpha:]]+\\'" prefix)
                             (seq-remove (lambda (word) (gethash word in-buffer))
                                         (hintsight--words prefix))))
            (cands (append buffer-words list-words)))
       `(,beg ,end
         ,(lambda (string pred action)
            (if (eq action 'metadata)
                ;; In order already; with no sort of its own the preview sorts again.
                '(metadata (category . hintsight-words)
                           (cycle-sort-function . identity))
              (complete-with-action action cands string pred)))
         :exclusive no
         :category hintsight-words
         :annotation-function
         ,(lambda (cand) (if (gethash cand in-buffer) " Dabbrev" " Dict")))))))

;;; Suggestions from a language model

(defcustom hintsight-llm-backend #'hintsight-llm-ollama
  "Function that asks a language model how the text at point goes on.
It takes the text before point, the text after point or nil, and a
callback to call once with the answer or nil; the preview shows the
answer's first word.  It returns a function that cancels the request."
  :type 'function)

(defcustom hintsight-llm-ollama-url "http://localhost:11434"
  "Base URL of the ollama server that `hintsight-llm-ollama' asks."
  :type 'string)

(defcustom hintsight-llm-ollama-model "qwen2.5-coder:1.5b-base"
  "Ollama model that `hintsight-llm-ollama' asks.
A base model continues the text instead of answering it, and one trained
for fill-in-the-middle also reads the text after point."
  :type 'string)

(defcustom hintsight-llm-prefix-size 2000
  "Most characters of the text before point that go to the model.
The text starts at the same place while it can, so that the model's
cache serves the start it shares with the request before."
  :type 'natnum)

(defcustom hintsight-llm-log-file nil
  "File that gets a line for each suggestion the preview stops showing.
The line holds its source, its text, the text that commands took from it
and those commands; `hintsight-undo-insert' adds one with :undone t for
a take it takes back.  Nil keeps no log."
  :type '(choice (const :tag "No log" nil) file))

(defconst hintsight-llm--suffix-size 400
  "Most characters of the text after point that go to the model.")

(defvar hintsight-llm--error nil
  "The error `hintsight-llm--report' showed last, until a request succeeds.")

(defvar-local hintsight-llm--minimum nil
  "(LOCAL . VALUE) of `completion-preview-minimum-symbol-length' before the mode.")

(defvar-local hintsight-llm--anchor nil
  "Marker where the text that goes to the model starts.")

(defvar-local hintsight-llm--request nil
  "(TOKEN POS CANCEL) of the request in flight, or nil.")

(defvar-local hintsight-llm--suggestion nil
  "(POS WORD MS): the model's WORD for what follows POS, after MS milliseconds.")

(defvar-local hintsight-llm--shown nil
  "Plist of the suggestion on screen after the last command, for the log.")

(defun hintsight-llm--report (error)
  "Show ERROR of a request, unless it is the one shown last."
  (unless (equal error hintsight-llm--error)
    (setq hintsight-llm--error error)
    (message "hintsight-llm: %s" error)))

(defun hintsight-llm--ollama-request (prefix suffix)
  "Return the body of an ollama request for the text between PREFIX and SUFFIX."
  (json-serialize
   `(:model ,hintsight-llm-ollama-model
     :prompt ,prefix
     ,@(and suffix `(:suffix ,suffix))
     :stream :false
     :keep_alive "30m"
     ;; Enough for a word and the token after it, which shows the word ended.
     :options (:num_predict 6 :temperature 0 :stop ["\n"]))))

(defun hintsight-llm--ollama-text (process output)
  "Return the answer in OUTPUT of the finished PROCESS, or nil if it failed.
An answer cut at its length limit loses the letters and digits at its
end, likely a word cut short."
  (let* ((reply (and (zerop (process-exit-status process))
                     (condition-case nil
                         (json-parse-string output :object-type 'plist
                                            :null-object nil :false-object nil)
                       (json-error nil))))
         (text (plist-get reply :response)))
    (if (and (stringp text) (not (plist-get reply :error)))
        (progn
          (setq hintsight-llm--error nil)
          (if (equal (plist-get reply :done_reason) "length")
              (string-trim-right text "[[:alnum:]]+")
            text))
      (hintsight-llm--report (or (plist-get reply :error) (string-trim output)))
      nil)))

(defun hintsight-llm-ollama (prefix suffix callback)
  "Ask ollama what goes between PREFIX and SUFFIX, and call CALLBACK with it.
SUFFIX nil means nothing follows, and CALLBACK gets nil when the request
fails.  Return a function that cancels the request."
  (let* ((chunks nil)
         (process
          (make-process
           :name "hintsight-llm"
           :command (list "curl" "--silent" "--show-error" "--data-binary" "@-"
                          "--header" "Content-Type: application/json"
                          (concat (string-trim-right hintsight-llm-ollama-url "/+")
                                  "/api/generate"))
           :connection-type 'pipe
           :coding 'utf-8-unix
           :noquery t
           ;; A process hands its output over in pieces, no sequence to map.
           :filter (lambda (_ output) (push output chunks))
           :sentinel (lambda (proc _)
                       (unless (process-live-p proc)
                         (funcall callback
                                  (hintsight-llm--ollama-text
                                   proc (apply #'concat (reverse chunks)))))))))
    (process-send-string process (hintsight-llm--ollama-request prefix suffix))
    (process-send-eof process)
    (lambda ()
      (set-process-sentinel process #'ignore)
      (delete-process process))))

(defun hintsight-llm--long-enough-p ()
  "Non-nil where the preview would consult the capfs without the mode."
  (let ((completion-preview-minimum-symbol-length (cdr hintsight-llm--minimum)))
    (completion-preview-require-minimum-symbol-length)))

(defun hintsight-llm--fits-p ()
  "Non-nil while the text typed from the suggestion's start begins it."
  (pcase hintsight-llm--suggestion
    (`(,pos ,text . ,_)
     (and (<= (point-min) pos (point))
          (< (- (point) pos) (length text))
          (string-prefix-p (buffer-substring-no-properties pos (point)) text)))))

(defun hintsight-llm--applies-p ()
  "Non-nil where the preview shows the model's suggestion."
  (and (hintsight-llm--fits-p) (not (hintsight-llm--long-enough-p))))

(defun hintsight-llm--inhibit-p ()
  "Non-nil where neither the suggestion nor the capfs give the preview."
  (not (or (hintsight-llm--long-enough-p) (hintsight-llm--fits-p))))

(defun hintsight-llm--capf ()
  "Complete the text typed since the model's suggestion started to all of it."
  (when (hintsight-llm--applies-p)
    (pcase-let ((`(,pos ,text . ,_) hintsight-llm--suggestion))
      (list pos (point) (list text) :exclusive 'no :category 'hintsight-llm))))

(defun hintsight-llm--word-start-p ()
  "Non-nil when point follows whitespace that follows some text."
  (and (memq (char-before) '(?\s ?\t ?\n))
       (save-excursion
         (skip-chars-backward " \t\n")
         (< (point-min) (point)))))

(defun hintsight-llm--wanted-p (pos)
  "Non-nil while point is at POS or after text typed from it with no space."
  (let ((here (point)))
    (and (<= (point-min) pos here)
         (save-excursion
           (goto-char pos)
           (skip-chars-forward "^ \t\n" here)
           (= (point) here)))))

(defun hintsight-llm--prefix-start ()
  "Return where the text for the model starts, the same place while it can.
It moves once point is `hintsight-llm-prefix-size' past it, to the first
line start of the half of that span before point."
  (let ((marker (or hintsight-llm--anchor
                    (setq hintsight-llm--anchor (make-marker))))
        (here (point)))
    (unless (and (marker-position marker)
                 (<= (max (point-min) (- here hintsight-llm-prefix-size)) marker here))
      (let* ((half (max (point-min) (- here (/ hintsight-llm-prefix-size 2))))
             (line (save-excursion
                     (goto-char half)
                     (if (bolp) (point) (pos-bol 2)))))
        (set-marker marker (if (< line here) line half))))
    (marker-position marker)))

(defun hintsight-llm--suffix ()
  "Return the text after point up to the end of the next line, or nil if blank."
  (let ((text (buffer-substring-no-properties
               (point) (min (pos-eol 2) (+ (point) hintsight-llm--suffix-size)))))
    (and (string-match-p "[^[:space:]]" text) text)))

(defun hintsight-llm--show ()
  "Show the model's suggestion if it applies at point of the selected window.
Functions on `completion-preview-inhibit-functions' veto it, as they veto
the preview after a command."
  (when (and completion-preview-mode
             (eq (current-buffer) (window-buffer))
             (hintsight-llm--applies-p)
             (not (run-hook-with-args-until-success
                   'completion-preview-inhibit-functions)))
    (completion-preview--show)))

(defun hintsight-llm--receive (buffer token pos spaces asked text)
  "Keep the first word of TEXT as the suggestion for POS in BUFFER.
TEXT counts only when TOKEN is the request awaited and TEXT starts with
SPACES spaces and then a word.  ASKED is the time of the request."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq token (car hintsight-llm--request))
        (setq hintsight-llm--request nil)
        (when-let* (((stringp text))
                    ((string-prefix-p (make-string spaces ?\s) text))
                    (rest (substring text spaces))
                    ;; The word that `forward-word' would take in this buffer.
                    (word (and (string-match-p "\\`[^[:space:]]" rest)
                               (string-match "\\`\\W*\\w+" rest)
                               (match-string 0 rest))))
          (setq hintsight-llm--suggestion
                (list pos word (round (* 1000 (- (float-time) asked)))))
          (hintsight-llm--show))))))

(defun hintsight-llm--cancel ()
  "Cancel the request in flight, if any."
  (when-let* ((cancel (nth 2 hintsight-llm--request)))
    (funcall cancel))
  (setq hintsight-llm--request nil))

(defun hintsight-llm--ask ()
  "Ask the model how the text goes on from point, cancelling the request in flight."
  (hintsight-llm--cancel)
  (let* ((pos (point))
         (before (buffer-substring-no-properties (hintsight-llm--prefix-start) pos))
         ;; The model starts its answer with the spaces, as a token of its own.
         (prompt (string-trim-right before " +"))
         (spaces (- (length before) (length prompt)))
         (buffer (current-buffer))
         (token (make-symbol "request"))
         (asked (float-time)))
    (setq hintsight-llm--request (list token pos nil))
    (let ((cancel (condition-case err
                      (funcall hintsight-llm-backend prompt (hintsight-llm--suffix)
                               (lambda (text)
                                 (hintsight-llm--receive buffer token pos spaces asked text)))
                    (error (hintsight-llm--report (error-message-string err))
                           (setq hintsight-llm--request nil)))))
      ;; A backend that answers at once has cleared the request already.
      (when (eq token (car hintsight-llm--request))
        (setq hintsight-llm--request (list token pos cancel))))))

(defun hintsight-llm--on-screen ()
  "Return a plist of the suggestion that the preview shows, or nil."
  (pcase (hintsight--preview)
    (`(,beg ,index ,common ,suffixes ,props)
     (let ((source (plist-get props :category)))
       (list :source source :beg beg :common common :suffixes suffixes
             :text (substring-no-properties (concat common (nth index suffixes)))
             :ms (and (eq source 'hintsight-llm) (nth 2 hintsight-llm--suggestion)))))))

(defun hintsight-llm--took (shown)
  "Return the text that the last command took from SHOWN, a suggestion.
Nil when it took nothing, or typed the character of its key."
  (let ((from (plist-get shown :point))
        (beg (plist-get shown :beg)))
    (and (< from (point))
         (<= (point-min) beg from)
         (not (and (characterp last-command-event)
                   (= (point) (1+ from))
                   (eq (char-before) last-command-event)))
         (let ((typed (buffer-substring-no-properties beg (point)))
               (common (plist-get shown :common)))
           (seq-some (lambda (suffix) (string-prefix-p typed (concat common suffix)))
                     (plist-get shown :suffixes)))
         (buffer-substring-no-properties from (point)))))

(defun hintsight-llm--log (shown)
  "Append a line about SHOWN, a suggestion gone from the screen, to the log."
  (with-demoted-errors "hintsight-llm: %S"
    (write-region (concat (prin1-to-string
                           (append (list :time (format-time-string "%FT%T%z")
                                         :source (plist-get shown :source)
                                         :text (plist-get shown :text)
                                         :taken (plist-get shown :taken)
                                         :commands (plist-get shown :commands)
                                         :ms (plist-get shown :ms))
                                   (and (plist-get shown :undone) '(:undone t))))
                          "\n")
                  nil hintsight-llm-log-file 'append 'silent)))

(defun hintsight-llm--track ()
  "Note what the last command took from the suggestion shown; log one gone."
  (let* ((old hintsight-llm--shown)
         (took (and old (hintsight-llm--took old)))
         ;; The command, not its keys: evil's repeat recording clears those first.
         (old (if took
                  (thread-first (copy-sequence old)
                                (plist-put :taken (concat (plist-get old :taken) took))
                                (plist-put :commands (append (plist-get old :commands)
                                                             (list this-command))))
                old))
         (new (hintsight-llm--on-screen)))
    (if (and old new
             (equal (plist-get old :beg) (plist-get new :beg))
             (equal (plist-get old :text) (plist-get new :text))
             (eq (plist-get old :source) (plist-get new :source)))
        (setq hintsight-llm--shown (plist-put (copy-sequence old) :point (point)))
      (when old (hintsight-llm--log old))
      (setq hintsight-llm--shown (and new (plist-put new :point (point)))))))

(defun hintsight-llm--post-command ()
  "Drop what no longer fits, ask at a word start, and track what shows."
  (unless (hintsight-llm--fits-p)
    (setq hintsight-llm--suggestion nil))
  (when-let* ((pos (nth 1 hintsight-llm--request))
              ((not (hintsight-llm--wanted-p pos))))
    (hintsight-llm--cancel))
  (when (and completion-preview-mode
             (not buffer-read-only)
             (completion-preview-require-certain-commands)
             (hintsight-llm--word-start-p)
             (not hintsight-llm--suggestion)
             (not (eql (point) (nth 1 hintsight-llm--request)))
             (not (hintsight-llm--long-enough-p)))
    (hintsight-llm--ask))
  (when hintsight-llm-log-file
    (hintsight-llm--track)))

;;;###autoload
(define-minor-mode hintsight-llm-mode
  "Show a language model's guess of the next word at word starts.
Experimental."
  :lighter nil
  (if hintsight-llm-mode
      (progn
        (unless hintsight-llm--minimum
          (setq hintsight-llm--minimum
                (cons (local-variable-p 'completion-preview-minimum-symbol-length)
                      completion-preview-minimum-symbol-length)))
        ;; The preview asks no capf at a word start unless this is nil.
        (setq-local completion-preview-minimum-symbol-length nil)
        (add-hook 'completion-at-point-functions #'hintsight-llm--capf -90 t)
        (add-hook 'completion-preview-inhibit-functions #'hintsight-llm--inhibit-p nil t)
        (add-hook 'post-command-hook #'hintsight-llm--post-command 90 t))
    (hintsight-llm--cancel)
    (pcase hintsight-llm--minimum
      (`(t . ,value) (setq-local completion-preview-minimum-symbol-length value))
      (`(nil . ,_) (kill-local-variable 'completion-preview-minimum-symbol-length)))
    (remove-hook 'completion-at-point-functions #'hintsight-llm--capf t)
    (remove-hook 'completion-preview-inhibit-functions #'hintsight-llm--inhibit-p t)
    (remove-hook 'post-command-hook #'hintsight-llm--post-command t)
    (when hintsight-llm--anchor
      (set-marker hintsight-llm--anchor nil))
    (mapc #'kill-local-variable '(hintsight-llm--minimum hintsight-llm--anchor
                                  hintsight-llm--suggestion hintsight-llm--shown))))

;;; Taking an insertion back

(defun hintsight--insert-a (insert)
  "Call INSERT, `completion-preview-insert', so the next key can take it back.
A change group covers what the insertion and the capf's exit function
change, and the preview's overlay is kept, so both can come back."
  (let ((overlay completion-preview--overlay)
        (suggestion hintsight-llm--suggestion)
        (group (and (listp buffer-undo-list) (prepare-change-group))))
    (when group
      (activate-change-group group))
    (funcall insert)
    (when (and group overlay (not completion-preview-active-mode))
      (setq hintsight--inserted (list (current-buffer) (point) (buffer-chars-modified-tick)
                                      overlay group suggestion))
      (set-transient-map hintsight-undo-map))))

(defun hintsight--key-command ()
  "Return what the keys of this command run without `hintsight-undo-map', or nil."
  (let ((keys (this-command-keys-vector)))
    (when (eq (lookup-key hintsight-undo-map keys) #'hintsight-undo-insert)
      ;; <backspace> has no binding of its own: it reaches DEL by translation.
      (seq-find (lambda (command) (and command (not (eq command #'hintsight-undo-insert))))
                (list (key-binding keys t) (key-binding (kbd "DEL") t))))))

(defun hintsight-undo-insert ()
  "Take back the preview's last insertion and show the preview again.
Once point moved or the buffer changed, run what the key runs without
`hintsight-undo-map'."
  (interactive)
  (pcase hintsight--inserted
    ((and `(,buffer ,pos ,tick ,overlay ,group ,suggestion)
          (guard (and (eq buffer (current-buffer))
                      (eql pos (point))
                      (eql tick (buffer-chars-modified-tick)))))
     (let ((end (overlay-get overlay 'completion-preview-end))
           (taken (substring-no-properties (overlay-get overlay 'after-string))))
       (setq hintsight--inserted nil)
       (cancel-change-group group)
       (move-overlay overlay end end)
       (setq completion-preview--overlay overlay
             hintsight-llm--suggestion suggestion)
       (completion-preview-active-mode)
       ;; The preview's post-command function would hide it after this command.
       (completion-preview--inhibit-update)
       (when (and hintsight-llm-log-file hintsight-llm-mode)
         (hintsight-llm--log (append (list :taken taken :commands (list this-command) :undone t)
                                     (hintsight-llm--on-screen))))))
    (_
     (if-let* ((command (hintsight--key-command)))
         (progn
           (setq this-command command)
           (call-interactively command))
       (user-error "No insertion to take back")))))

(provide 'hintsight)
;;; hintsight.el ends here
