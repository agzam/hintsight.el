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
;; Package-Requires: ((emacs "31.1"))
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

(require 'color)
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
  "M-5" #'hintsight-insert)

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

(defvar hintsight--keys nil
  "The alist that `hintsight-mode' adds to `emulation-mode-map-alists'.")

(defun hintsight--superscript (n)
  "Return the natural number N written in superscript digits."
  (mapconcat (lambda (c) (aref hintsight--superscripts (- c ?0)))
             (number-to-string n) ""))

(defun hintsight--preview ()
  "Return (BEG INDEX COMMON SUFFIXES PROPS) of the preview here, or nil.
The candidate shown is COMMON and the INDEXth of SUFFIXES; it completes
the text that starts at BEG.  PROPS is the plist of its capf."
  ;; The only reader of the private state of completion-preview.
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

(defun hintsight--refresh ()
  "Draw the bar anew, or remove it, once Emacs is idle.
Without a preview to show or a bar to remove, do nothing.  Idle, because
finding the bar's row walks the whole line, slow in a long wrapped one."
  (when (and (not hintsight--timer)
             (or completion-preview-active-mode
                 (and hintsight--overlay (overlay-buffer hintsight--overlay))))
    (setq hintsight--timer (run-with-idle-timer 0 nil #'hintsight--draw))))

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

;;; Suggestions from a language model

(defcustom hintsight-llm-backend #'hintsight-llm-ollama
  "Function that asks a language model how the text at point goes on.
It takes the text before point, the text after point or nil, and a
callback to call once with the suggestion or nil.  It returns a function
that cancels the request."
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
and those commands.  Nil keeps no log."
  :type '(choice (const :tag "No log" nil) file))

(defvar-keymap hintsight-llm-map
  :doc "Keymap active while `hintsight-llm-mode' is on and a preview shows."
  "M-f" #'completion-preview-insert-word)

(defconst hintsight-llm--suffix-size 400
  "Most characters of the text after point that go to the model.")

(defvar hintsight-llm--error nil
  "The error `hintsight-llm--report' showed last, until a request succeeds.")

(defvar-local hintsight-llm--keys nil
  "The alist that `hintsight-llm-mode' adds to `emulation-mode-map-alists'.")

(defvar-local hintsight-llm--minimum nil
  "(LOCAL . VALUE) of `completion-preview-minimum-symbol-length' before the mode.")

(defvar-local hintsight-llm--anchor nil
  "Marker where the text that goes to the model starts.")

(defvar-local hintsight-llm--request nil
  "(TOKEN POS CANCEL) of the request in flight, or nil.")

(defvar-local hintsight-llm--suggestion nil
  "(POS TEXT MS): the model's TEXT for what follows POS, after MS milliseconds.")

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
     :options (:num_predict 16 :temperature 0 :stop ["\n"]))))

(defun hintsight-llm--ollama-text (process output)
  "Return the answer in OUTPUT of the finished PROCESS, or nil if it failed.
An answer cut at its length limit loses its last word, likely cut too."
  (let* ((reply (and (zerop (process-exit-status process))
                     (condition-case nil
                         (json-parse-string output :object-type 'plist
                                            :null-object nil :false-object nil)
                       (json-error nil))))
         (text (plist-get reply :response)))
    (if (and (stringp text) (not (plist-get reply :error)))
        (progn
          (setq hintsight-llm--error nil)
          (if (and (equal (plist-get reply :done_reason) "length")
                   (string-match "\\`\\(.*[^[:space:]]\\)[[:space:]]+[^[:space:]]+\\'"
                                 text))
              (match-string 1 text)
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
  "Show the model's suggestion if it applies at point of the selected window."
  (when (and completion-preview-mode
             (eq (current-buffer) (window-buffer))
             (hintsight-llm--applies-p))
    (completion-preview--show)))

(defun hintsight-llm--receive (buffer token pos spaces asked text)
  "Keep TEXT, the answer for POS in BUFFER, if TOKEN is the request awaited.
TEXT counts only when SPACES spaces and then a word start it.  ASKED is
the time of the request."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (eq token (car hintsight-llm--request))
        (setq hintsight-llm--request nil)
        (when-let* (((stringp text))
                    ((string-prefix-p (make-string spaces ?\s) text))
                    (rest (string-trim-right (substring text spaces)))
                    ((string-match-p "\\`[^[:space:]]" rest)))
          (setq hintsight-llm--suggestion
                (list pos rest (round (* 1000 (- (float-time) asked)))))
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
                           (list :time (format-time-string "%FT%T%z")
                                 :source (plist-get shown :source)
                                 :text (plist-get shown :text)
                                 :taken (plist-get shown :taken)
                                 :commands (plist-get shown :commands)
                                 :ms (plist-get shown :ms)))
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
  "Show a language model's guess of the next words at word starts.
Experimental.  While a preview shows, `hintsight-llm-map' is active:

\\{hintsight-llm-map}"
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
        (add-hook 'post-command-hook #'hintsight-llm--post-command 90 t)
        (setq hintsight-llm--keys `((completion-preview-active-mode . ,hintsight-llm-map)))
        (add-to-list 'emulation-mode-map-alists 'hintsight-llm--keys))
    (hintsight-llm--cancel)
    (pcase hintsight-llm--minimum
      (`(t . ,value) (setq-local completion-preview-minimum-symbol-length value))
      (`(nil . ,_) (kill-local-variable 'completion-preview-minimum-symbol-length)))
    (remove-hook 'completion-at-point-functions #'hintsight-llm--capf t)
    (remove-hook 'completion-preview-inhibit-functions #'hintsight-llm--inhibit-p t)
    (remove-hook 'post-command-hook #'hintsight-llm--post-command t)
    (when hintsight-llm--anchor
      (set-marker hintsight-llm--anchor nil))
    (mapc #'kill-local-variable '(hintsight-llm--minimum hintsight-llm--keys
                                  hintsight-llm--anchor hintsight-llm--suggestion
                                  hintsight-llm--shown))
    (unless (seq-some (lambda (buffer) (buffer-local-value 'hintsight-llm-mode buffer))
                      (buffer-list))
      (setq emulation-mode-map-alists (remq 'hintsight-llm--keys emulation-mode-map-alists)))))

(provide 'hintsight)
;;; hintsight.el ends here
