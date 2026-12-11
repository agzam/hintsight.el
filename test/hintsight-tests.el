;;; hintsight-tests.el --- Tests for hintsight.el -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;; The bar, the modes and their keys, against the real completion-preview;
;; a stub model and a fake curl stand in for ollama.  A batch frame answers
;; nil to `pos-visible-in-window-p', so where the bar lands on screen is
;; left to the display tests.
;;
;;; Code:

(require 'buttercup)
(require 'cl-lib)
(require 'completion-preview)
;; Loading the source loads cape and the libraries of its macros; load
;; them first, so the snapshot below holds only what hintsight adds.
(require 'cape)
(require 'easy-mmode)
(require 'map)
(require 'pcase)

(defun hintsight-tests--advice (symbol)
  "Return the advice on SYMBOL, outermost first."
  ;; `advice-mapc' walks advice that no sequence holds
  (let (advice)
    (advice-mapc (lambda (f _) (push f advice)) symbol)
    (nreverse advice)))

(defun hintsight-tests--state ()
  "Return the hooks, advice and keymap lists that a package could change."
  (let (symbols)
    ;; an obarray is no sequence: `mapatoms' is the only way through it
    (mapatoms (lambda (s) (push s symbols)))
    (append
     (seq-keep (lambda (s)
                 (and (default-boundp s)
                      (not (keywordp s))
                      (string-match-p "-\\(hooks?\\|functions\\)\\'" (symbol-name s))
                      (default-value s)
                      (list 'hook s (copy-sequence (ensure-list (default-value s))))))
               symbols)
     (seq-keep (lambda (s)
                 (when-let* (((fboundp s))
                             (advice (hintsight-tests--advice s)))
                   (list 'advice s advice)))
               symbols)
     (list (list 'emulation (copy-sequence emulation-mode-map-alists))
           (list 'minor-modes (mapcar #'car minor-mode-map-alist))
           (list 'overriding (copy-sequence
                              (default-value 'minor-mode-overriding-map-alist)))))))

(defvar hintsight-tests--before-load (hintsight-tests--state)
  "What `hintsight-tests--state' returned before hintsight.el loaded.")

(require 'hintsight)

(defvar hintsight-tests--after-load (hintsight-tests--state)
  "What `hintsight-tests--state' returned once hintsight.el loaded.")

(defvar hintsight-tests--words
  '("prep" "press" "prefix" "presume" "preamble" "precision" "prevention")
  "Candidates of the fixture completion, each longer than the one before.")

(defvar hintsight-tests--exits nil
  "Arguments of every call to the fixture's exit function, newest first.")

(defun hintsight-tests--capf ()
  "Complete the symbol before point from `hintsight-tests--words'."
  (when-let* ((bounds (bounds-of-thing-at-point 'symbol)))
    (list (car bounds) (cdr bounds) hintsight-tests--words
          :exit-function (lambda (&rest args) (push args hintsight-tests--exits)))))

(defmacro hintsight-tests--with-shown-buffer (&rest body)
  "Run BODY in a temp buffer that the selected window displays."
  (declare (indent 0))
  `(save-window-excursion
     (with-temp-buffer
       (set-window-buffer (selected-window) (current-buffer))
       ,@body)))

(defmacro hintsight-tests--with-completion (&rest body)
  "Run BODY at the start of a shown buffer with the fixture completion.
The buffer holds a newline and \"next row\"."
  (declare (indent 0))
  `(hintsight-tests--with-shown-buffer
     (insert "\nnext row")
     (goto-char (point-min))
     (setq-local completion-at-point-functions (list #'hintsight-tests--capf))
     (completion-preview-mode)
     ,@body))

(defmacro hintsight-tests--with-preview (keys &rest body)
  "Run BODY in a shown buffer where typing KEYS brought up a preview.
The buffer holds the typed text, then a newline and \"next row\"."
  (declare (indent 1))
  `(hintsight-tests--with-completion
     (execute-kbd-macro ,keys)
     ,@body))

(defun hintsight-tests--type (text)
  "Insert TEXT and finish the command the way `self-insert-command' does.
A second `execute-kbd-macro' would not do: its command loop first runs
`post-command-hook' with no command, and that hides the preview."
  (insert text)
  (let ((this-command 'self-insert-command))
    (run-hooks 'post-command-hook)))

(defun hintsight-tests--heights (face)
  "Return the :height values in FACE, a face spec.
FACE is an attribute plist, a face symbol or a list of either."
  (let ((faces (if (keywordp (car-safe face)) (list face) (ensure-list face))))
    (seq-keep (lambda (f) (and (consp f) (plist-get f :height))) faces)))

(defun hintsight-tests--reset ()
  "Turn the modes off, forget the bar and the exits of the fixture."
  (hintsight-mode -1)
  (hintsight-echo-area-mode -1)
  (setq hintsight--overlay nil
        hintsight--echoed nil
        hintsight-tests--exits nil))

(defconst hintsight-tests--light '("#655370" "#fbf8ef" "#3a81c3")
  "Default foreground, background and accent of spacemacs-light.
Its accent reads at 3.9 against its background, short of 4.5.")

(defconst hintsight-tests--dark '("#d7d5d1" "#222222" "#add8e6")
  "Default foreground, background and accent of a dark theme.")

(defun hintsight-tests--rgb (color)
  "Return the RGB of the hex COLOR; a batch frame maps every color to a few."
  (mapcar (lambda (c) (/ c 65535.0)) (color-values-from-color-spec color)))

(defun hintsight-tests--contrast (a b)
  "Return the contrast ratio of the hex colors A and B."
  (hintsight--contrast (hintsight-tests--rgb a) (hintsight-tests--rgb b)))

(defun hintsight-tests--palette (theme)
  "Return `hintsight--palette' of THEME, hex colors as in `hintsight-tests--light'."
  (apply #'hintsight--palette (mapcar #'hintsight-tests--rgb theme)))

(describe "loading hintsight.el"
  (it "adds no hook, advice or keymap"
    (expect (seq-difference hintsight-tests--after-load hintsight-tests--before-load)
            :to-equal nil)
    (expect (seq-difference hintsight-tests--before-load hintsight-tests--after-load)
            :to-equal nil))
  (it "binds no key, not even while a preview shows"
    (hintsight-tests--with-preview "pre"
      (expect completion-preview-active-mode :to-be t)
      (expect (where-is-internal #'hintsight-insert) :to-equal nil)
      (expect (where-is-internal #'hintsight-echo-area-mode) :to-equal nil)
      (expect (where-is-internal #'hintsight-mode) :to-equal nil))))

(describe "hintsight--superscript"
  (it "writes multi-digit numbers in superscript glyphs"
    (expect (hintsight--superscript 42) :to-equal "⁴²")
    (expect (hintsight--superscript 105) :to-equal "¹⁰⁵")))

(describe "hintsight--preview"
  (after-each (hintsight-tests--reset))

  (it "is nil without a preview"
    (with-temp-buffer
      (expect (hintsight--preview) :to-be nil)))
  (it "returns the start, index, common part, suffixes and capf plist of a preview"
    (hintsight-tests--with-preview "pre"
      (expect (take 4 (hintsight--preview))
              :to-equal '(1 0 "pre" ("p" "ss" "fix" "sume" "amble" "cision" "vention")))
      (expect (functionp (plist-get (nth 4 (hintsight--preview)) :exit-function))
              :to-be t)))
  (it "follows the preview as it cycles"
    (hintsight-tests--with-preview "pre"
      (completion-preview-next-candidate 2)
      (expect (nth 1 (hintsight--preview)) :to-equal 2)))
  (it "is nil once the preview hides"
    (hintsight-tests--with-preview "pre"
      (completion-preview-active-mode -1)
      (expect (hintsight--preview) :to-be nil))))

(describe "hintsight--string"
  (it "shows the page that holds the current candidate, highlighting it"
    (let* ((str (hintsight--string 1 "pre" '("fix" "amble" "sume" "tend"
                                            "cision" "view" "fer")))
           (current (string-match "preamble" str)))
      (expect str :to-match "prefix")
      (expect str :to-match "presume")
      (expect (memq 'hintsight-current
                    (ensure-list (get-text-property current 'face str)))
              :to-be-truthy)
      (expect (memq 'hintsight-current
                    (ensure-list (get-text-property (string-match "prefix" str)
                                                    'face str)))
              :to-be nil)
      ;; 7 candidates, page size 5, on page 1: only a right arrow.
      (expect str :to-match " →")
      (expect (string-match-p "← " str) :to-be nil)))
  (it "wraps the whole bar, numbers included, in the bar height"
    ;; Both are float heights on a number, so shrinking the bar shrinks
    ;; the numbers with it.
    (let* ((hintsight-height 0.5)
           (hintsight-number-height 2.0)
           (str (hintsight--string 0 "pre" '("fix" "sume")))
           (number (hintsight-tests--heights (get-text-property 0 'face str)))
           (body (hintsight-tests--heights
                  (get-text-property (string-match "prefix" str) 'face str))))
      (expect (member 0.5 number) :to-be-truthy)
      (expect (member 2.0 number) :to-be-truthy)
      (expect body :to-equal '(0.5))))
  (it "ends every face list with its own face and colors over default"
    ;; An overlay string takes the face of the buffer text under it; with
    ;; `default' last the bar looks the same over a comment or a heading.
    (let ((str (hintsight--string 1 "pre" '("fix" "amble" "sume" "tend"
                                           "cision" "view")))
          (bar (car (hintsight--colors))))
      (expect (seq-every-p
               (lambda (i)
                 (equal (last (get-text-property i 'face str) 3)
                        (list 'hintsight-bar bar 'default)))
               (number-sequence 0 (1- (length str))))
              :to-be t)))
  (it "puts the colors of the current candidate and the numbers after their faces"
    ;; a face that sets a color wins over the color worked out for it
    (pcase-let* ((`(,_ ,current ,number) (hintsight--colors))
                 (str (hintsight--string 1 "pre" '("fix" "amble"))))
      (expect (cadr (memq 'hintsight-number (get-text-property 0 'face str)))
              :to-equal number)
      (expect (cadr (memq 'hintsight-current
                          (get-text-property (string-match "preamble" str) 'face str)))
              :to-equal current)))
  (it "drops the faces the preview put on the candidates"
    (let ((str (hintsight--string
                0 (propertize "pre" 'face 'completion-preview-common)
                (list (propertize "fix" 'face 'completion-preview) "sume"))))
      (expect (seq-some
               (lambda (i)
                 (seq-intersection '(completion-preview completion-preview-common)
                                   (ensure-list (get-text-property i 'face str))))
               (number-sequence 0 (1- (length str))))
              :to-be nil)))
  (it "pages past the fold with a left arrow"
    (let ((str (hintsight--string 5 "pre" '("fix" "amble" "sume" "tend"
                                           "cision" "view" "fer"))))
      (expect str :to-match "preview")
      (expect str :to-match "prefer")
      (expect str :to-match "← ")
      (expect (string-match-p " →" str) :to-be nil))))

(describe "hintsight--contrast"
  (it "rates black on white 21 and a color on itself 1"
    (expect (hintsight-tests--contrast "#000000" "#ffffff") :to-be-close-to 21 2)
    (expect (hintsight-tests--contrast "#655370" "#655370") :to-be-close-to 1 2)))

(describe "hintsight--palette"
  (it "tints the default background a little toward the text"
    (pcase-let* ((`(,fg ,bg ,_) hintsight-tests--light)
                 (bar (plist-get (car (hintsight-tests--palette hintsight-tests--light))
                                 :background)))
      (expect (< 1.05 (hintsight-tests--contrast bar bg) 1.3) :to-be t)
      (expect (< (hintsight-tests--contrast bar fg) (hintsight-tests--contrast bg fg))
              :to-be t)))
  (it "writes the words in a shade that reads better on the bar than the text's"
    (dolist (theme (list hintsight-tests--light hintsight-tests--dark))
      (pcase-let* ((`(,fg . ,_) theme)
                   ((map :foreground :background)
                    (car (hintsight-tests--palette theme))))
        (expect (< (hintsight-tests--contrast fg background)
                   (hintsight-tests--contrast foreground background))
                :to-be t)))
    (pcase-let (((map :foreground :background)
                 (car (hintsight-tests--palette hintsight-tests--light))))
      (expect (< 7 (hintsight-tests--contrast foreground background)) :to-be t)))
  (it "shades a pale accent until the numbers read well on the bar"
    (pcase-let ((`(,bar ,_ ,number) (hintsight-tests--palette hintsight-tests--light)))
      (expect (plist-get number :foreground) :not :to-equal (nth 2 hintsight-tests--light))
      (expect (<= 4.5 (hintsight-tests--contrast (plist-get number :foreground)
                                                 (plist-get bar :background)))
              :to-be t)))
  (it "keeps an accent that reads well on the bar as it is"
    (pcase-let ((`(,_ ,_ ,number) (hintsight-tests--palette hintsight-tests--dark)))
      (expect (plist-get number :foreground) :to-equal (nth 2 hintsight-tests--dark))))
  (it "tints the current candidate toward the accent, its words still readable"
    (dolist (theme (list hintsight-tests--light hintsight-tests--dark))
      (pcase-let* ((`(,bar ,current ,_) (hintsight-tests--palette theme)))
        (expect (< 1.1 (hintsight-tests--contrast (plist-get current :background)
                                                  (plist-get bar :background)))
                :to-be t)
        (expect (<= 4.5 (hintsight-tests--contrast (plist-get bar :foreground)
                                                   (plist-get current :background)))
                :to-be t)))))

(describe "hintsight--colors"
  (before-each (setq hintsight--colors nil))
  (after-each (setq hintsight--colors nil))

  (it "borrows tooltip where the default colors are unknown"
    ;; a batch frame names them unspecified-fg and unspecified-bg, as some
    ;; terminals do
    (expect (hintsight--colors)
            :to-equal '((:inherit tooltip) (:inverse-video t) (:inherit shadow))))
  (it "works the colors out of the default face and completions-common-part"
    (pcase-let ((`(,fg ,bg ,accent) hintsight-tests--light))
      (spy-on 'face-foreground
              :and-call-fake (lambda (face &rest _) (if (eq face 'default) fg accent)))
      (spy-on 'face-background :and-return-value bg)
      (spy-on 'color-name-to-rgb :and-call-fake #'hintsight-tests--rgb)
      (expect (hintsight--colors)
              :to-equal (hintsight-tests--palette hintsight-tests--light))))
  (it "works them out again only when those colors change"
    (let ((bg "#fbf8ef"))
      (spy-on 'face-foreground :and-return-value "#655370")
      (spy-on 'face-background :and-call-fake (lambda (&rest _) bg))
      (spy-on 'color-name-to-rgb :and-call-fake #'hintsight-tests--rgb)
      (spy-on 'hintsight--palette :and-call-through)
      (hintsight--colors)
      (hintsight--colors)
      (expect 'hintsight--palette :to-have-been-called-times 1)
      (setq bg "#222222")
      (hintsight--colors)
      (expect 'hintsight--palette :to-have-been-called-times 2))))

(describe "hintsight--width"
  (it "measures with the face remappings of the buffer the bar shows in"
    ;; text-scale and variable-pitch remap `default', which the bar ends on
    (let (seen)
      (spy-on 'buffer-text-pixel-size
              :and-call-fake (lambda (&rest _)
                               (setq seen face-remapping-alist)
                               '(7 . 1)))
      (with-temp-buffer
        (setq-local face-remapping-alist '((default (:height 1.5) default)))
        (expect (hintsight--width "¹prefix") :to-equal 7)
        (expect seen :to-equal '((default (:height 1.5) default)))))))

(describe "hintsight--fit"
  ;; batch has no fonts: a pixel is a column
  (it "keeps a string that fits, with its width"
    (with-temp-buffer
      (expect (hintsight--fit "¹prefix" 7) :to-equal '("¹prefix" . 7))))
  (it "cuts a string that is wider than the room, keeping its faces"
    (with-temp-buffer
      (pcase-let ((`(,str . ,width)
                   (hintsight--fit
                    (propertize "¹prefix  ²presume" 'face 'hintsight-bar) 9)))
        (expect (substring-no-properties str) :to-equal "¹prefix  ")
        (expect width :to-equal 9)
        (expect (get-text-property 8 'face str) :to-be 'hintsight-bar))))
  (it "cuts to nothing when there is no room"
    (with-temp-buffer
      (expect (hintsight--fit "¹prefix" 0) :to-equal '("" . 0)))))

(describe "hintsight--anchor"
  ;; `pos-visible-in-window-p' answers nil on a batch frame, so its answer
  ;; is stubbed; the bar's real geometry is for the display tests.
  (before-each (hintsight-tests--reset))
  (after-each (hintsight-tests--reset))

  (it "puts the bar below while a full row fits under the completion start"
    (spy-on 'pos-visible-in-window-p :and-return-value '(4 0))
    (with-temp-buffer
      (insert "one\ntwo")
      (expect (hintsight--anchor 5) :to-equal '(4 1))))
  (it "puts the bar above on the last row of the window"
    (spy-on 'pos-visible-in-window-p
            :and-return-value (list 4 (1- (window-body-height nil t))))
    (with-temp-buffer
      (insert "one\ntwo")
      (expect (hintsight--anchor 5) :to-equal '(4 -1))))
  (it "is nil for a completion start the window does not show"
    (spy-on 'pos-visible-in-window-p :and-return-value nil)
    (with-temp-buffer
      (insert "one\ntwo")
      (expect (hintsight--anchor 5) :to-be nil)))
  (it "asks the display engine once per completion start"
    ;; it formats the mode line on every call
    (spy-on 'pos-visible-in-window-p :and-return-value '(4 0))
    (with-temp-buffer
      (insert "one\ntwo three")
      (hintsight--anchor 5)
      (hintsight--anchor 5)
      (expect 'pos-visible-in-window-p :to-have-been-called-times 1)
      (hintsight--anchor 9)
      (expect 'pos-visible-in-window-p :to-have-been-called-times 2)))
  (it "asks again for the same position of another buffer"
    (spy-on 'pos-visible-in-window-p :and-return-value '(4 0))
    (with-temp-buffer
      (insert "one\ntwo")
      (hintsight--anchor 5))
    (with-temp-buffer
      (insert "one\ntwo")
      (hintsight--anchor 5))
    (expect 'pos-visible-in-window-p :to-have-been-called-times 2)))

(describe "hintsight--indent"
  (it "aligns from the line start on a row that starts a line"
    (hintsight-tests--with-shown-buffer
      (insert "one\ntwo")
      (expect (get-text-property 0 'display (hintsight--indent 12))
              :to-equal '(space :align-to (12)))))
  (it "aligns from the line start on a row of its own"
    (hintsight-tests--with-shown-buffer
      (insert "one\ntwo")
      (expect (get-text-property 0 'display (hintsight--indent 5 t))
              :to-equal '(space :align-to (5))))))

(describe "hintsight--draw"
  :var (spot)
  (before-each
    (hintsight-tests--reset)
    (spy-on 'hintsight--preview :and-return-value '(1 0 "pre" ("fix")))
    (spy-on 'hintsight--string :and-return-value "BAR")
    (spy-on 'hintsight--spot :and-call-fake (lambda (&rest _) spot)))
  (after-each (hintsight-tests--reset))

  (it "hides the text its spot covers and shows the bar before it"
    (hintsight-tests--with-shown-buffer
      (insert "pre\nnext row")
      (setq spot '(5 9 "BAR"))
      (hintsight--draw)
      (let ((bar hintsight--overlay))
        (expect 'hintsight--string :to-have-been-called-with 0 "pre" '("fix"))
        (expect 'hintsight--spot :to-have-been-called-with 1 "BAR")
        (expect (overlay-buffer bar) :to-be (current-buffer))
        (expect (list (overlay-start bar) (overlay-end bar)) :to-equal '(5 9))
        (expect (overlay-get bar 'display) :to-equal "")
        (expect (overlay-get bar 'before-string) :to-equal "BAR")
        (expect (overlay-get bar 'window) :to-be (selected-window)))))
  (it "shows the bar before an empty spot and hides nothing"
    (hintsight-tests--with-shown-buffer
      (insert "pre\n")
      (setq spot '(5 5 " BAR"))
      (hintsight--draw)
      (let ((bar hintsight--overlay))
        (expect (list (overlay-start bar) (overlay-end bar)) :to-equal '(5 5))
        (expect (overlay-get bar 'display) :to-be nil)
        (expect (overlay-get bar 'before-string) :to-equal " BAR"))))
  (it "moves its one overlay instead of leaving old bars behind"
    (hintsight-tests--with-shown-buffer
      (insert "pre\nnext row")
      (setq spot '(5 9 "BAR"))
      (hintsight--draw)
      (setq spot '(6 8 "BAR"))
      (hintsight--draw)
      (expect (seq-filter (lambda (ov) (overlay-get ov 'before-string))
                          (overlays-in (point-min) (point-max)))
              :to-equal (list hintsight--overlay))
      (expect (overlay-start hintsight--overlay) :to-equal 6)))
  (it "takes the bar out of the buffer that showed it before"
    (hintsight-tests--with-shown-buffer
      (insert "pre\nnext row")
      (setq spot '(5 9 "BAR"))
      (hintsight--draw)
      (let ((first (current-buffer)))
        (hintsight-tests--with-shown-buffer
          (insert "pre\nnext row")
          (hintsight--draw)
          (expect (overlay-buffer hintsight--overlay) :to-be (current-buffer))
          (expect (with-current-buffer first
                    (overlays-in (point-min) (point-max)))
                  :not :to-contain hintsight--overlay)))))
  (it "stays at the end of the buffer when text is typed there"
    ;; the bar after the last line must not end up before the next character
    (hintsight-tests--with-shown-buffer
      (insert "pre")
      (setq spot '(4 4 "\nBAR"))
      (hintsight--draw)
      (goto-char (point-max))
      (insert "f")
      (expect (overlay-start hintsight--overlay) :to-equal (point-max))))
  (it "removes the bar when no spot is found, and forgets the anchor"
    (hintsight-tests--with-shown-buffer
      (insert "pre\nnext row")
      (setq spot '(5 9 "BAR"))
      (hintsight--draw)
      (setq spot nil
            hintsight--anchor '(key 4 1))
      (hintsight--draw)
      (expect (overlay-buffer hintsight--overlay) :to-be nil)
      (expect hintsight--anchor :to-be nil)))
  (it "leaves the old bar alone when input arrives, and asks for another draw"
    (hintsight-tests--with-shown-buffer
      (insert "pre\nnext row")
      (setq spot '(5 9 "BAR"))
      (hintsight--draw)
      (setq spot '(6 8 "NEW"))
      (spy-on 'input-pending-p :and-return-value t)
      (hintsight--draw)
      (let ((bar hintsight--overlay))
        (expect (list (overlay-start bar) (overlay-end bar)) :to-equal '(5 9))
        (expect (overlay-get bar 'before-string) :to-equal "BAR")
        (expect (timerp hintsight--timer) :to-be t)))))

(describe "hintsight--draw with a real preview"
  (before-each
    (hintsight-tests--reset)
    (spy-on 'hintsight--spot :and-return-value '(5 9 "BAR")))
  (after-each (hintsight-tests--reset))

  (it "removes the bar once the preview hides"
    (hintsight-tests--with-preview "pre"
      (hintsight--draw)
      (expect (overlay-buffer hintsight--overlay) :to-be (current-buffer))
      (completion-preview-active-mode -1)
      (hintsight--draw)
      (expect (overlay-buffer hintsight--overlay) :to-be nil)))
  (it "draws for the buffer of the selected window only"
    ;; a preview in a buffer nobody looks at gets no bar
    (hintsight-tests--with-preview "pre"
      (let ((typed-in (current-buffer)))
        (with-temp-buffer
          (set-window-buffer (selected-window) (current-buffer))
          (with-current-buffer typed-in
            (hintsight--draw))
          (expect 'hintsight--spot :not :to-have-been-called)
          (expect (overlay-buffer hintsight--overlay) :to-be nil))))))

(describe "hintsight--refresh"
  (before-each (hintsight-tests--reset))
  (after-each (hintsight-tests--reset))

  (it "leaves the drawing to one idle timer, however often it is asked"
    ;; a key must show on screen before its bar is worked out
    (spy-on 'hintsight--draw)
    (with-temp-buffer
      (setq-local completion-preview-active-mode t)
      (hintsight--refresh)
      (hintsight--refresh))
    (expect 'hintsight--draw :not :to-have-been-called)
    (expect (seq-filter (lambda (timer)
                          (eq (timer--function timer) 'hintsight--draw))
                        timer-idle-list)
            :to-equal (list hintsight--timer)))
  (it "asks for a new draw once the pending one ran"
    (hintsight-tests--with-shown-buffer
      (setq-local completion-preview-active-mode t)
      (hintsight--refresh)
      (let ((first hintsight--timer))
        (timer-event-handler first)
        (expect hintsight--timer :to-be nil)
        (hintsight--refresh)
        (expect (timerp hintsight--timer) :to-be t)
        (expect hintsight--timer :not :to-be first))))
  (it "asks for nothing without a preview to show or a bar to remove"
    (with-temp-buffer
      (hintsight--refresh)
      (expect hintsight--timer :to-be nil)))
  (it "asks for a draw that removes a bar left without a preview"
    (with-temp-buffer
      (insert "pre\nnext row")
      (setq hintsight--overlay (make-overlay 5 9))
      (hintsight--refresh)
      (expect (timerp hintsight--timer) :to-be t))))

(describe "hintsight-insert"
  (before-each (hintsight-tests--reset))
  (after-each (hintsight-tests--reset))

  (it "inserts the Nth candidate of the page and finishes it"
    (hintsight-tests--with-preview "pre"
      (hintsight-insert 2)
      (expect (buffer-string) :to-equal "press\nnext row")
      (expect hintsight-tests--exits :to-equal '(("press" finished)))
      (expect completion-preview-active-mode :to-be nil)))
  (it "inserts the shown candidate without cycling"
    (spy-on 'completion-preview-next-candidate :and-call-through)
    (hintsight-tests--with-preview "pre"
      (hintsight-insert 1)
      (expect (buffer-string) :to-equal "prep\nnext row")
      (expect 'completion-preview-next-candidate :not :to-have-been-called)))
  (it "counts from the page the bar shows"
    (hintsight-tests--with-preview "pre"
      (completion-preview-next-candidate 5)
      (hintsight-insert 2)
      (expect (buffer-string) :to-equal "prevention\nnext row")))
  (it "does nothing for a number off the page"
    (hintsight-tests--with-preview "pre"
      (completion-preview-next-candidate 5)
      (hintsight-insert 3)
      (hintsight-insert 6)
      (expect (buffer-string) :to-equal "pre\nnext row")
      (expect hintsight-tests--exits :to-be nil)
      (expect (nth 1 (hintsight--preview)) :to-equal 5)))
  (it "inserts nothing when cycling lands on another candidate"
    ;; f finds no candidates, so the preview keeps the old ones, and prep
    ;; no longer matches what is typed: cycling skips it
    (hintsight-tests--with-preview "pre"
      (completion-preview-next-candidate 2)
      (let ((hintsight-tests--words nil))
        (hintsight-tests--type "f"))
      (expect (seq-take (hintsight--preview) 2) :to-equal '(1 2))
      (hintsight-insert 1)
      (expect (buffer-string) :to-equal "pref\nnext row")
      (expect hintsight-tests--exits :to-be nil)
      (expect (nth 1 (hintsight--preview)) :to-equal 2)))
  (it "says nothing while it cycles"
    ;; read in *Messages*: a spy on `message' misses native-compiled callers
    (hintsight-tests--with-preview "pre"
      (let ((completion-preview-message-format "hintsight-tests: %i of %n")
            (start (with-current-buffer (messages-buffer) (point-max))))
        (hintsight-insert 3)
        (expect (with-current-buffer (messages-buffer)
                  (buffer-substring-no-properties start (point-max)))
                :not :to-match "hintsight-tests: "))
      (expect (buffer-string) :to-equal "prefix\nnext row")))
  (it "takes N from the digit of its key, or else from the prefix argument"
    (hintsight-tests--with-preview "pre"
      (let ((last-command-event ?\M-3))
        (call-interactively #'hintsight-insert))
      (expect (buffer-string) :to-equal "prefix\nnext row"))
    (hintsight-tests--with-preview "pre"
      (let ((last-command-event 'return)
            (current-prefix-arg 2))
        (call-interactively #'hintsight-insert))
      (expect (buffer-string) :to-equal "press\nnext row"))))

(describe "hintsight-mode"
  (before-each (hintsight-tests--reset))
  (after-each (hintsight-tests--reset))

  (it "adds its two hooks, its keys and its advice, and takes all of them back"
    (let ((before (hintsight-tests--state)))
      (hintsight-mode)
      (expect (memq #'hintsight--refresh (default-value 'completion-preview-active-mode-hook))
              :to-be-truthy)
      (expect (memq #'hintsight--refresh (default-value 'post-command-hook))
              :to-be-truthy)
      (expect (memq 'hintsight--keys emulation-mode-map-alists) :to-be-truthy)
      (expect (advice-member-p #'hintsight--insert-a 'completion-preview-insert)
              :to-be-truthy)
      (hintsight-mode -1)
      (let ((after (hintsight-tests--state)))
        (expect (seq-difference after before) :to-equal nil)
        (expect (seq-difference before after) :to-equal nil))))
  (it "binds M-1 to M-5 and M-o while a preview shows, and no key without one"
    (hintsight-mode)
    (with-temp-buffer
      (expect (key-binding (kbd "M-2")) :not :to-be #'hintsight-insert)
      (expect (key-binding (kbd "M-o")) :not :to-be #'hintsight-echo-area-mode))
    (hintsight-tests--with-preview "pre"
      (expect (mapcar (lambda (n) (key-binding (kbd (format "M-%d" n))))
                      '(1 2 3 4 5))
              :to-equal (make-list 5 #'hintsight-insert))
      (expect (key-binding (kbd "M-o")) :to-be #'hintsight-echo-area-mode)
      (hintsight-mode -1)
      (expect (key-binding (kbd "M-2")) :not :to-be #'hintsight-insert)
      (expect (key-binding (kbd "M-o")) :not :to-be #'hintsight-echo-area-mode)))
  (it "takes its keys ahead of the maps of minor modes"
    (hintsight-mode)
    (hintsight-tests--with-preview "pre"
      (let ((other (define-keymap "M-2" #'ignore)))
        (setq-local minor-mode-overriding-map-alist
                    (cons (cons 'completion-preview-active-mode other)
                          minor-mode-overriding-map-alist))
        (expect (key-binding (kbd "M-2")) :to-be #'hintsight-insert)
        (let ((minor-mode-map-alist (cons (cons 'completion-preview-active-mode other)
                                          minor-mode-map-alist)))
          (expect (key-binding (kbd "M-2")) :to-be #'hintsight-insert)))))
  (it "inserts the candidate whose key is typed"
    (hintsight-mode)
    (hintsight-tests--with-completion
      (execute-kbd-macro (kbd "p r e M-2"))
      (expect (buffer-string) :to-equal "press\nnext row")
      (expect hintsight-tests--exits :to-equal '(("press" finished)))))
  (it "leaves M-2 to the global map while no preview shows"
    (hintsight-mode)
    (hintsight-tests--with-completion
      (execute-kbd-macro (kbd "M-2 p r"))
      (expect (buffer-string) :to-equal "ppr\nnext row")))
  (it "draws the bar for a preview that shows up, and removes it once it hides"
    (spy-on 'hintsight--spot :and-return-value '(5 9 "BAR"))
    (hintsight-mode)
    (hintsight-tests--with-preview "pre"
      (expect (timerp hintsight--timer) :to-be t)
      (timer-event-handler hintsight--timer)
      (expect (overlay-buffer hintsight--overlay) :to-be (current-buffer))
      (completion-preview-active-mode -1)
      (expect (timerp hintsight--timer) :to-be t)
      (timer-event-handler hintsight--timer)
      (expect (overlay-buffer hintsight--overlay) :to-be nil)))
  (it "draws the bar anew after cycling, which runs no mode hook"
    (spy-on 'hintsight--spot :and-return-value '(5 9 "BAR"))
    (spy-on 'hintsight--string :and-call-through)
    (hintsight-mode)
    (hintsight-tests--with-preview "pre"
      (timer-event-handler hintsight--timer)
      (let ((this-command 'completion-preview-next-candidate))
        (completion-preview-next-candidate 1)
        (run-hooks 'post-command-hook))
      (expect (timerp hintsight--timer) :to-be t)
      (timer-event-handler hintsight--timer)
      (expect (car (spy-calls-args-for 'hintsight--string 1)) :to-equal 1)))
  (it "removes a shown bar and a pending draw when turned off"
    (spy-on 'hintsight--spot :and-return-value '(5 9 "BAR"))
    (hintsight-mode)
    (hintsight-tests--with-preview "pre"
      (timer-event-handler hintsight--timer)
      (hintsight--refresh)
      (let ((pending hintsight--timer))
        (hintsight-mode -1)
        (expect (overlay-buffer hintsight--overlay) :to-be nil)
        (expect hintsight--timer :to-be nil)
        (expect (memq pending timer-idle-list) :to-be nil)))))

(defvar hintsight-tests--echo nil
  "What the fake echo area shows; see `hintsight-tests--fake-echo-area'.")

(defvar hintsight-tests--echo-bindings nil
  "`message-log-max' and `message-truncate-lines' at the last message.")

(defconst hintsight-tests--page "¹prep  ²press  ³prefix  ⁴presume  ⁵preamble →"
  "The first page of the bar for the fixture's words.")

(defun hintsight-tests--fake-echo-area ()
  "Make `message' and `current-message' use `hintsight-tests--echo'.
A batch Emacs has no echo area: it prints messages to stderr."
  (setq hintsight-tests--echo nil
        hintsight-tests--echo-bindings nil)
  (spy-on 'message :and-call-fake
          (lambda (string &rest args)
            (setq hintsight-tests--echo (and string (apply #'format string args))
                  hintsight-tests--echo-bindings (list message-log-max
                                                       message-truncate-lines))))
  (spy-on 'current-message :and-call-fake (lambda () hintsight-tests--echo)))

(defun hintsight-tests--toggle ()
  "Run `hintsight-echo-area-mode' as its key does, `post-command-hook' included."
  (let ((this-command 'hintsight-echo-area-mode))
    (call-interactively #'hintsight-echo-area-mode)
    (run-hooks 'post-command-hook)))

(describe "hintsight-echo-area-mode"
  (before-each
    (hintsight-tests--reset)
    (hintsight-tests--fake-echo-area))
  (after-each (hintsight-tests--reset))

  (it "shows the bar in the echo area at once, and none next to point"
    (hintsight-mode)
    (hintsight-echo-area-mode)
    (hintsight-tests--with-preview "pre"
      (expect hintsight-tests--echo :to-equal hintsight-tests--page)
      (expect hintsight--timer :to-be nil)
      (expect hintsight--overlay :to-be nil)))
  (it "keeps the bar out of *Messages*, and on one line"
    (hintsight-mode)
    (hintsight-echo-area-mode)
    (hintsight-tests--with-preview "pre"
      (expect hintsight-tests--echo-bindings :to-equal '(nil t))))
  (it "shows the bar once per command, though two hooks ask for it"
    ;; each `message' redraws the echo area at once, about half a millisecond
    (hintsight-mode)
    (hintsight-echo-area-mode)
    (hintsight-tests--with-preview "pre"
      (expect 'message :to-have-been-called-times 1)))
  (it "moves the highlight as the preview cycles"
    (hintsight-mode)
    (hintsight-echo-area-mode)
    (hintsight-tests--with-preview "pre"
      (hintsight-tests--command #'completion-preview-next-candidate 1)
      (expect (memq 'hintsight-current
                    (ensure-list (get-text-property (string-match "press" hintsight-tests--echo)
                                                    'face hintsight-tests--echo)))
              :to-be-truthy)))
  (it "takes the bar off the echo area once the preview hides"
    (hintsight-mode)
    (hintsight-echo-area-mode)
    (hintsight-tests--with-preview "pre"
      (completion-preview-active-mode -1)
      (expect hintsight-tests--echo :to-be nil)
      (expect hintsight--echoed :to-be nil)))
  (it "leaves alone a message that replaced the bar"
    (hintsight-mode)
    (hintsight-echo-area-mode)
    (hintsight-tests--with-preview "pre"
      (message "other")
      (completion-preview-active-mode -1)
      (expect hintsight-tests--echo :to-equal "other")))
  (it "shows the bar of the selected window's buffer only"
    (hintsight-mode)
    (hintsight-echo-area-mode)
    (hintsight-tests--with-preview "pre"
      (let ((typed-in (current-buffer)))
        (setq hintsight-tests--echo nil
              hintsight--echoed nil)
        (with-temp-buffer
          (set-window-buffer (selected-window) (current-buffer))
          (with-current-buffer typed-in
            (hintsight--refresh))
          (expect hintsight-tests--echo :to-be nil)))))
  (it "takes the bar off the echo area when hintsight-mode turns off"
    (hintsight-mode)
    (hintsight-echo-area-mode)
    (hintsight-tests--with-preview "pre"
      (hintsight-mode -1)
      (expect hintsight-tests--echo :to-be nil)))
  (it "moves the bar to the echo area on M-o, and the preview stays"
    (hintsight-mode)
    (hintsight-tests--with-completion
      (execute-kbd-macro (kbd "p r e M-o"))
      (expect hintsight-echo-area-mode :to-be t)
      (expect completion-preview-active-mode :to-be t)
      (expect hintsight-tests--echo :to-equal hintsight-tests--page)
      (expect hintsight--timer :to-be nil)))
  (it "takes the bar off the row next to point when it moves to the echo area"
    (spy-on 'hintsight--spot :and-return-value '(5 9 "BAR"))
    (hintsight-mode)
    (hintsight-tests--with-preview "pre"
      (timer-event-handler hintsight--timer)
      (expect (overlay-buffer hintsight--overlay) :to-be (current-buffer))
      (hintsight-tests--toggle)
      (expect (overlay-buffer hintsight--overlay) :to-be nil)
      (expect hintsight-tests--echo :to-equal hintsight-tests--page)))
  (it "brings the bar back next to point on a second M-o"
    (spy-on 'hintsight--spot :and-return-value '(5 9 "BAR"))
    (hintsight-mode)
    (hintsight-tests--with-completion
      (execute-kbd-macro (kbd "p r e M-o M-o"))
      (expect hintsight-echo-area-mode :to-be nil)
      (expect completion-preview-active-mode :to-be t)
      (expect hintsight-tests--echo :not :to-equal hintsight-tests--page)
      (expect hintsight--echoed :to-be nil)
      (timer-event-handler hintsight--timer)
      (expect (overlay-buffer hintsight--overlay) :to-be (current-buffer))
      (expect (overlay-get hintsight--overlay 'before-string) :to-equal "BAR")))
  (it "keeps the bar in the echo area for later previews"
    (hintsight-mode)
    (hintsight-tests--with-completion
      (execute-kbd-macro (kbd "p r e M-o SPC p r e"))
      (expect (buffer-substring (point-min) (point)) :to-equal "pre pre")
      (expect hintsight-echo-area-mode :to-be t)
      (expect hintsight-tests--echo :to-equal hintsight-tests--page)
      (expect hintsight--timer :to-be nil)))
  (it "draws no bar when toggled while hintsight-mode is off"
    (hintsight-tests--with-preview "pre"
      (hintsight-tests--toggle)
      (expect hintsight--echoed :to-be nil)
      (hintsight-tests--toggle)
      (expect hintsight--timer :to-be nil))))

(defmacro hintsight-tests--with-undo (&rest body)
  "Run BODY with `hintsight-mode' on, in a shown buffer that keeps undo.
The fixture completion completes there; see `hintsight-tests--with-completion'."
  (declare (indent 0))
  `(hintsight-tests--with-completion
     (buffer-enable-undo)
     (hintsight-mode)
     ,@body))

(defun hintsight-tests--exit-insert-capf ()
  "Complete like `hintsight-tests--capf', with an exit function that adds ()."
  (when-let* ((bounds (bounds-of-thing-at-point 'symbol)))
    (list (car bounds) (cdr bounds) hintsight-tests--words
          :exit-function (lambda (&rest _) (insert "()")))))

(describe "hintsight-undo-insert"
  (before-each (hintsight-tests--reset))
  (after-each (hintsight-tests--reset))

  (it "takes back the candidate TAB inserted on the next DEL, and shows its preview again"
    ;; the same overlay, not a preview worked out anew for the shorter text
    (hintsight-tests--with-undo
      (let* ((shown nil)
             (note (lambda ()
                     (when (eq this-command 'self-insert-command)
                       (setq shown completion-preview--overlay)))))
        ;; after the preview's own post-command function, which makes the overlay
        (add-hook 'post-command-hook note 90 t)
        (execute-kbd-macro (kbd "p r e TAB DEL"))
        (expect (buffer-string) :to-equal "pre\nnext row")
        (expect (point) :to-equal 4)
        (expect completion-preview--overlay :to-be shown)
        (expect (take 4 (hintsight--preview))
                :to-equal '(1 0 "pre" ("p" "ss" "fix" "sume" "amble" "cision" "vention")))
        (expect (hintsight-tests--after-string) :to-equal "p"))))
  (it "brings the preview back with the candidate M-3 inserted current"
    (hintsight-tests--with-undo
      (execute-kbd-macro (kbd "p r e M-3 DEL"))
      (expect (buffer-string) :to-equal "pre\nnext row")
      (expect (nth 1 (hintsight--preview)) :to-equal 2)
      (expect (hintsight-tests--after-string) :to-equal "fix")))
  (it "inserts the same candidate again on TAB, and takes it back again on DEL"
    (hintsight-tests--with-undo
      (execute-kbd-macro (kbd "p r e M-2 DEL TAB"))
      (expect (buffer-string) :to-equal "press\nnext row"))
    (hintsight-tests--with-undo
      (execute-kbd-macro (kbd "p r e M-2 DEL TAB DEL"))
      (expect (buffer-string) :to-equal "pre\nnext row")
      (expect (hintsight-tests--after-string) :to-equal "ss")))
  (it "deletes one character as usual after any other key"
    (hintsight-tests--with-undo
      (execute-kbd-macro (kbd "p r e TAB SPC DEL"))
      (expect (buffer-string) :to-equal "prep\nnext row")
      (expect (hintsight--preview) :to-be nil)))
  (it "takes back what the capf's exit function changed too"
    (hintsight-tests--with-undo
      (setq-local completion-at-point-functions (list #'hintsight-tests--exit-insert-capf))
      (execute-kbd-macro (kbd "p r e TAB"))
      (expect (buffer-string) :to-equal "prep()\nnext row"))
    (hintsight-tests--with-undo
      (setq-local completion-at-point-functions (list #'hintsight-tests--exit-insert-capf))
      (execute-kbd-macro (kbd "p r e TAB DEL"))
      (expect (buffer-string) :to-equal "pre\nnext row")
      (expect (hintsight-tests--after-string) :to-equal "p")))
  (it "leaves nothing of the insertion in the undo list"
    (hintsight-tests--with-undo
      (let* ((typed nil)
             (note (lambda ()
                     (when (eq this-command 'self-insert-command)
                       (setq typed (copy-tree buffer-undo-list))))))
        (add-hook 'post-command-hook note nil t)
        (execute-kbd-macro (kbd "p r e TAB DEL"))
        (expect (remq nil buffer-undo-list) :to-equal (remq nil typed)))))
  (it "deletes as DEL does once the buffer changed after the insertion"
    (hintsight-tests--with-undo
      (add-hook 'post-command-hook
                (lambda ()
                  (when (eq this-command 'hintsight-insert)
                    (save-excursion (goto-char (point-max)) (insert "!"))))
                nil t)
      (execute-kbd-macro (kbd "p r e M-3 DEL"))
      (expect (buffer-string) :to-equal "prefi\nnext row!")))
  (it "takes nothing back once the mode is off"
    (hintsight-tests--with-undo
      (hintsight-mode -1)
      (setq-local completion-at-point-functions (list #'hintsight-tests--exit-insert-capf))
      (execute-kbd-macro (kbd "p r e TAB DEL"))
      (expect (buffer-string) :to-equal "prep(\nnext row")))
  (it "says so when there is nothing to take back"
    (hintsight-tests--with-undo
      (expect (call-interactively #'hintsight-undo-insert) :to-throw 'user-error))))

;;; Candidates: words near point, then frequent words

(defmacro hintsight-tests--with-words (words &rest body)
  "Run BODY with WORDS, one per line, as the word list, read already."
  (declare (indent 1))
  `(let* ((file (make-temp-file "hintsight-words" nil ".txt"
                                (concat (string-join ,words "\n") "\n")))
          (hintsight-word-file file)
          (hintsight-input-method-languages nil)
          (hintsight--word-cache nil))
     (unwind-protect
         (progn (hintsight--word-index file) ,@body)
       (delete-file file))))

(defmacro hintsight-tests--with-languages (lists &rest body)
  "Run BODY with LISTS, an alist from a language to its words, as word lists.
The language nil is the default list; none of them is read yet."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "hintsight-words" t))
          (hintsight-word-file (expand-file-name "words.txt" dir))
          (hintsight-input-method-languages '(("russian-computer" . "ru")
                                              ("spanish-postfix" . "es")))
          (hintsight--word-cache nil)
          (hintsight--word-timer nil))
     (unwind-protect
         (progn
           (dolist (list ,lists)
             (with-temp-file (if (car list)
                                 (hintsight--language-file (car list))
                               hintsight-word-file)
               (insert (string-join (cdr list) "\n") "\n")))
           ,@body)
       (when hintsight--word-timer
         (cancel-timer hintsight--word-timer))
       (delete-directory dir t))))

(defun hintsight-tests--around-point (above below)
  "Fill the current buffer with ABOVE, then BELOW, and leave point between."
  (insert above)
  (save-excursion (insert below)))

(describe "hintsight--word-index"
  (it "files the words of three letters or more under their lowercase start"
    (hintsight-tests--with-words '("Alpha" "al" "alpine")
      (expect (gethash "alp" (hintsight--word-index hintsight-word-file))
              :to-equal '("Alpha" "alpine"))
      (expect (gethash "al" (hintsight--word-index hintsight-word-file)) :to-be nil)))

  (it "reads each file once, and another file anew"
    (hintsight-tests--with-words '("alpine")
      (let ((other (make-temp-file "hintsight-words" nil ".txt" "alphabet\n")))
        (unwind-protect
            (progn
              (expect (gethash "alp" (hintsight--word-index other)) :to-equal '("alphabet"))
              (with-temp-file hintsight-word-file (insert "alpaca\n"))
              (expect (gethash "alp" (hintsight--word-index hintsight-word-file))
                      :to-equal '("alpine")))
          (delete-file other))))))

(describe "hintsight--word-lists"
  (it "reads the fallback list while the default list is missing"
    (hintsight-tests--with-words '("fallback")
      (let ((hintsight-word-fallback hintsight-word-file)
            (hintsight-word-file (expand-file-name (make-temp-name "hintsight-missing")
                                                   temporary-file-directory)))
        (expect (hintsight--word-lists) :to-equal (list hintsight-word-fallback)))))

  (it "puts the list of the input method's language first, then the default"
    (hintsight-tests--with-languages '((nil "word") ("ru" "слово") ("es" "palabra"))
      (with-temp-buffer
        (expect (mapcar #'file-name-nondirectory (hintsight--word-lists))
                :to-equal '("words.txt" "words-ru.txt" "words-es.txt"))
        (activate-input-method "spanish-postfix")
        (expect (mapcar #'file-name-nondirectory (hintsight--word-lists))
                :to-equal '("words-es.txt" "words.txt" "words-ru.txt")))))

  (it "leaves out the list of a language not fetched"
    (hintsight-tests--with-languages '((nil "word") ("es" "palabra"))
      (with-temp-buffer
        (activate-input-method "russian-computer")
        (expect (mapcar #'file-name-nondirectory (hintsight--word-lists))
                :to-equal '("words.txt" "words-es.txt"))))))

(describe "hintsight--words"
  (it "lists the words that start with the prefix, in file order"
    ;; "other" holds the prefix past its start; "the" is the prefix itself
    (hintsight-tests--with-words '("the" "there" "other" "them" "theory")
      (expect (hintsight--words "the") :to-equal '("there" "them" "theory"))))

  (it "keeps the prefix as typed"
    (hintsight-tests--with-words '("president" "January")
      (expect (hintsight--words "Pre") :to-equal '("President"))
      (expect (hintsight--words "jan") :to-equal '("january"))))

  (it "upcases the rest after an all-caps prefix"
    (hintsight-tests--with-words '("president")
      (expect (hintsight--words "PRE") :to-equal '("PRESIDENT"))))

  (it "offers one word for two that differ only in case"
    (hintsight-tests--with-words '("Press" "press")
      (expect (hintsight--words "pre") :to-equal '("press"))))

  (it "offers nothing under three characters"
    (hintsight-tests--with-words '("president")
      (expect (hintsight--words "pr") :to-be nil)))

  (it "offers nothing until the list is read, and reads it once Emacs is idle"
    (hintsight-tests--with-words '("alpine")
      (let ((hintsight--word-cache nil)
            (hintsight--word-timer nil))
        (unwind-protect
            (let ((first (hintsight--words "alp"))
                  (timer hintsight--word-timer))
              (expect first :to-be nil)
              (expect (memq timer timer-idle-list) :to-be-truthy)
              (expect (hintsight--words "alp") :to-be nil)
              (expect hintsight--word-timer :to-be timer)
              (timer-event-handler timer)
              (expect hintsight--word-timer :to-be nil)
              (expect (hintsight--words "alp") :to-equal '("alpine")))
          (when hintsight--word-timer
            (cancel-timer hintsight--word-timer))))))

  (it "offers the words of the input method's language first"
    (hintsight-tests--with-languages '((nil "president" "press") ("es" "precio" "presidente")
                                       ("ru" "привет"))
      (mapc #'hintsight--word-index (hintsight--word-lists))
      (with-temp-buffer
        (expect (hintsight--words "pre")
                :to-equal '("president" "press" "precio" "presidente"))
        (activate-input-method "spanish-postfix")
        (expect (hintsight--words "pre")
                :to-equal '("precio" "presidente" "president" "press"))
        (expect (hintsight--words "при") :to-equal '("привет")))))

  (it "reads the lists one at a time, each once Emacs is idle"
    (hintsight-tests--with-languages '((nil "alpine") ("es" "alpaca"))
      (expect (hintsight--words "alp") :to-be nil)
      (timer-event-handler hintsight--word-timer)
      (expect (hintsight--words "alp") :to-equal '("alpine"))
      (expect (memq hintsight--word-timer timer-idle-list) :to-be-truthy)
      (timer-event-handler hintsight--word-timer)
      (expect hintsight--word-timer :to-be nil)
      (expect (hintsight--words "alp") :to-equal '("alpine" "alpaca")))))

(describe "hintsight-fetch-words"
  :var (file)
  (before-each
    (setq file (make-temp-file "hintsight-words" nil ".txt"))
    (spy-on 'url-insert-file-contents :and-call-fake
            (lambda (&rest _)
              (insert "the\t9\nporn\t8\nzzqx\t7\njanuary\t6\nai\t5\nprogram\t4\n"))))
  (after-each (delete-file file))

  (it "keeps what aspell accepts, capitalized when only that form passes"
    (spy-on 'executable-find :and-return-value "/bin/aspell")
    (spy-on 'hintsight--misspelled :and-call-fake
            (lambda (words _language)
              (let ((set (make-hash-table :test #'equal)))
                (dolist (word (seq-intersection words '("zzqx" "january" "Zzqx")) set)
                  (puthash word t set)))))
    (let ((hintsight-word-file file)
          (hintsight--word-cache 'stale))
      (hintsight-fetch-words)
      (expect hintsight--word-cache :to-be nil))
    (expect (with-temp-buffer (insert-file-contents file) (buffer-string))
            :to-equal "the\nJanuary\nprogram\n")
    (expect (spy-calls-args-for 'hintsight--misspelled 0)
            :to-equal '(("the" "zzqx" "january" "program") "en")))

  (it "keeps every listed word without aspell, minus slurs and short words"
    (spy-on 'executable-find :and-return-value nil)
    (let ((hintsight-word-file file))
      (hintsight-fetch-words))
    (expect (with-temp-buffer (insert-file-contents file) (buffer-string))
            :to-equal "the\nzzqx\njanuary\nprogram\n"))

  (it "writes a language's list next to the default one, checked by its dictionary"
    (spy-on 'url-insert-file-contents :and-call-fake
            (lambda (url) (insert (if (string-search "/ru/ru_" url)
                                      "привет 9\nя 8\nсука 7\nпревет 6\n"
                                    "wrong 1\n"))))
    (spy-on 'executable-find :and-return-value "/bin/aspell")
    (spy-on 'hintsight--misspelled :and-call-fake
            (lambda (words _language)
              (let ((set (make-hash-table :test #'equal)))
                (dolist (word (seq-intersection words '("превет" "Превет")) set)
                  (puthash word t set)))))
    (let ((hintsight-word-file file))
      (hintsight-fetch-words "ru")
      (expect (with-temp-buffer (insert-file-contents (hintsight--language-file "ru"))
                                (buffer-string))
              :to-equal "привет\n")
      (delete-file (hintsight--language-file "ru")))
    (expect (spy-calls-args-for 'hintsight--misspelled 0) :to-equal '(("привет" "превет") "ru")))

  (it "reads the language of a list under a prefix argument"
    (spy-on 'hintsight-fetch-words)
    (spy-on 'completing-read :and-return-value "es")
    (let ((current-prefix-arg '(4)))
      (call-interactively #'hintsight-fetch-words))
    (expect 'hintsight-fetch-words :to-have-been-called-with "es")))

(describe "hintsight--misspelled"
  (it "is nil when aspell fails, as for a language without a dictionary"
    (spy-on 'call-process-region :and-return-value 1)
    (expect (hintsight--misspelled '("hola") "xx") :to-be nil)))

(describe "hintsight--sort-by-proximity"
  (it "puts words above point first, nearest first, then words below"
    (with-temp-buffer
      (text-mode)
      (hintsight-tests--around-point "alpha1 alpha22 alpha333\nalp" "\nalpha4444 alpha55555\n")
      (expect (hintsight--sort-by-proximity
               '("alpha55555" "alpha1" "alphazzz" "alpha4444" "alpha22" "alpha333"))
              :to-equal
              '("alpha333" "alpha22" "alpha1" "alpha4444" "alpha55555" "alphazzz"))))

  (it "keeps the order of words that do not occur near point"
    (with-temp-buffer
      (text-mode)
      (hintsight-tests--around-point "alpha1\nalp" "")
      (expect (hintsight--sort-by-proximity '("alphaz" "alphay" "alpha1"))
              :to-equal '("alpha1" "alphaz" "alphay"))))

  (it "does not count the symbol point is in"
    (with-temp-buffer
      (text-mode)
      (hintsight-tests--around-point "alpha" "bet\nalphanumeric\n")
      (expect (hintsight--sort-by-proximity '("alphabet" "alphanumeric"))
              :to-equal '("alphanumeric" "alphabet"))))

  (it "reads whole symbols of the mode"
    (with-temp-buffer
      (emacs-lisp-mode)
      (hintsight-tests--around-point "(with-current-buffer-window)\n(with-cur" "")
      (expect (hintsight--sort-by-proximity '("with-current-buffer" "with-current-buffer-window"))
              :to-equal '("with-current-buffer-window" "with-current-buffer"))))

  (it "ignores words farther than `hintsight-near-point-chars'"
    (with-temp-buffer
      (text-mode)
      (hintsight-tests--around-point (concat "alpha1" (make-string 50 ?\s) "alp") "")
      (let ((hintsight-near-point-chars 20))
        (expect (hintsight--sort-by-proximity '("alphaz" "alpha1"))
                :to-equal '("alphaz" "alpha1")))))

  (it "leaves a single candidate alone"
    (with-temp-buffer
      (hintsight-tests--around-point "alpha1\nalp" "")
      (expect (hintsight--sort-by-proximity '("alphaz")) :to-equal '("alphaz")))))

(describe "hintsight-sort"
  (it "ranks words near point first, then the shortest"
    (with-temp-buffer
      (text-mode)
      (hintsight-tests--around-point "alphabet soup\nalp" "")
      (expect (hintsight-sort (list "alphas" "alphanumeric" "alphabet" "alpha"))
              :to-equal '("alphabet" "alpha" "alphas" "alphanumeric"))))

  (it "sorts words of one length alphabetically"
    (with-temp-buffer
      (expect (hintsight-sort (list "bb" "ab" "a")) :to-equal '("a" "ab" "bb")))))

(defun hintsight-tests--complete (text words &optional then)
  "Call `hintsight-completion-at-point' at the end of TEXT, dabbrev finding WORDS.
Return its result, or what THEN returns when called with it in the buffer."
  (with-temp-buffer
    (text-mode)
    (hintsight-tests--around-point text "")
    (cl-letf (((symbol-function 'cape-dabbrev)
               (lambda ()
                 (list (save-excursion (skip-syntax-backward "w_") (point))
                       (point) words :exclusive 'no))))
      (funcall (or then #'identity) (hintsight-completion-at-point)))))

(defun hintsight-tests--candidates (result)
  "Return the candidates of capf RESULT, in its table's order."
  (all-completions "" (nth 2 result)))

(describe "hintsight-completion-at-point"
  (it "offers buffer words nearest first, then words of the list not among them"
    (hintsight-tests--with-words '("alpine" "alpha1" "alpaca")
      (expect (hintsight-tests--candidates
               (hintsight-tests--complete "alpha22 alpha1\nalp" '("alpha22" "alpha1")))
              :to-equal '("alpha1" "alpha22" "alpine" "alpaca"))))

  (it "names the source of each candidate for a picker"
    (hintsight-tests--with-words '("alpine")
      (let* ((props (nthcdr 3 (hintsight-tests--complete "alpha1\nalp" '("alpha1"))))
             (label (plist-get props :annotation-function)))
        (expect (mapcar label '("alpha1" "alpine")) :to-equal '(" Dabbrev" " Dict"))
        (expect (plist-get props :category) :to-be 'hintsight-words))))

  (it "adds no word of the list to a symbol that is not a plain word"
    (hintsight-tests--with-words '("foo-bar-baz")
      (expect (hintsight-tests--candidates
               (hintsight-tests--complete "foo-bar\nfoo-ba" '("foo-bar")))
              :to-equal '("foo-bar"))))

  (it "keeps its own order through its table's metadata"
    (hintsight-tests--with-words '("alpine")
      (let ((metadata (cdr (completion-metadata
                            "" (nth 2 (hintsight-tests--complete "alp" nil)) nil))))
        (expect (alist-get 'cycle-sort-function metadata) :to-be 'identity)
        (expect (alist-get 'category metadata) :to-be 'hintsight-words))))

  (it "keeps that order in the preview, whatever its sort function"
    (hintsight-tests--with-words '("alpine" "alphabet" "alpaca")
      (let ((completion-preview-sort-function #'reverse))
        (expect (hintsight-tests--complete
                 "alp" nil
                 (lambda (result)
                   (pcase-let* ((`(,beg ,end ,table . ,props) result)
                                (`(,_ ,common ,suffixes)
                                 (completion-preview--try-table table beg end props)))
                     (mapcar (lambda (suffix) (concat common suffix)) suffixes))))
                :to-equal '("alpine" "alphabet" "alpaca")))))

  (it "completes from the words that cape-dabbrev finds in the buffer"
    (hintsight-tests--with-words '("alpine")
      (with-temp-buffer
        (text-mode)
        (hintsight-tests--around-point "alphabet soup alpaca\nalp" "")
        (let ((cape-dabbrev-buffer-function (lambda () (list (current-buffer)))))
          (expect (hintsight-tests--candidates (hintsight-completion-at-point))
                  :to-equal '("alpaca" "alphabet" "alpine")))))))

;;; Suggestions from a language model

(defvar hintsight-tests--asked nil
  "Prefix and suffix of every request to the stub backend, newest first.")

(defvar hintsight-tests--answer nil
  "What the stub backend answers at once, or `later' to hold the callback.
A list answers its elements one request after another.")

(defvar hintsight-tests--held nil
  "Callbacks that the stub backend holds, newest first.")

(defvar hintsight-tests--cancelled 0
  "How many requests to the stub backend were cancelled.")

(defun hintsight-tests--backend (prefix suffix callback)
  "Note PREFIX and SUFFIX, then answer CALLBACK as `hintsight-tests--answer' says."
  (push (list prefix suffix) hintsight-tests--asked)
  (pcase hintsight-tests--answer
    ('later (push callback hintsight-tests--held))
    (`(,first . ,rest)
     (setq hintsight-tests--answer rest)
     (funcall callback first))
    (answer (funcall callback answer)))
  (lambda () (setq hintsight-tests--cancelled (1+ hintsight-tests--cancelled))))

(defun hintsight-tests--anywhere-capf ()
  "Complete the empty text at point to a word, wherever point is."
  (list (point) (point) '("zebra")))

(defmacro hintsight-tests--with-llm (text &rest body)
  "Run BODY after TEXT in a shown buffer with `hintsight-llm-mode' on.
The fixture capf completes there, and the stub backend answers."
  (declare (indent 1))
  `(hintsight-tests--with-shown-buffer
     (let ((hintsight-llm-backend #'hintsight-tests--backend)
           (hintsight-llm-log-file nil))
       (insert ,text)
       (setq-local completion-at-point-functions (list #'hintsight-tests--capf))
       (completion-preview-mode)
       (hintsight-llm-mode)
       (unwind-protect (progn ,@body)
         (hintsight-llm-mode -1)))))

(defun hintsight-tests--press (keys)
  "Type each character of KEYS as a command of its own, as self-insert does."
  (mapc (lambda (char)
          (insert char)
          (let ((this-command 'self-insert-command)
                (last-command-event char))
            (run-hooks 'post-command-hook)))
        keys))

(defun hintsight-tests--command (command &rest args)
  "Run COMMAND with ARGS, then `post-command-hook', as the command loop does."
  (let ((this-command command))
    (apply command args)
    (run-hooks 'post-command-hook)))

(defun hintsight-tests--after-string ()
  "Return the text that the preview shows after point, or nil."
  (and completion-preview-active-mode
       (substring-no-properties
        (overlay-get completion-preview--overlay 'after-string))))

(defun hintsight-tests--messages-since (start)
  "Return the text of *Messages* from START on."
  (with-current-buffer (messages-buffer)
    (buffer-substring-no-properties start (point-max))))

(describe "hintsight-llm-mode"
  (before-each
    (setq hintsight-tests--asked nil
          hintsight-tests--answer nil
          hintsight-tests--held nil
          hintsight-tests--cancelled 0
          hintsight-llm--error nil))

  (it "asks at a word start with the text before point, its trailing spaces cut"
    (hintsight-tests--with-llm "The quick fox"
      (hintsight-tests--press " ")
      (expect hintsight-tests--asked :to-equal '(("The quick fox" nil)))))
  (it "shows an answer that starts with the cut spaces, without them"
    (hintsight-tests--with-llm "The quick fox"
      (setq hintsight-tests--answer " jumps")
      (hintsight-tests--press " ")
      (expect (take 4 (hintsight--preview)) :to-equal '(15 0 "jumps" ("")))
      (expect (plist-get (nth 4 (hintsight--preview)) :category) :to-be 'hintsight-llm)))
  (it "shows the first word of an answer and nothing after it"
    (hintsight-tests--with-llm "The quick fox"
      (setq hintsight-tests--answer " jumps over the dog")
      (hintsight-tests--press " ")
      (expect (hintsight-tests--after-string) :to-equal "jumps")
      (expect (nth 1 hintsight-llm--suggestion) :to-equal "jumps")))
  (it "takes the word as forward-word would in the buffer"
    ;; punctuation before the word stays, punctuation after it goes
    (pcase-dolist (`(,answer ,word) '((" (see the docs" "(see")
                                      (" fox, and" "fox")
                                      (" don't stop" "don")))
      (hintsight-tests--with-llm "The quick fox"
        (setq hintsight-tests--answer answer)
        (hintsight-tests--press " ")
        (expect (hintsight-tests--after-string) :to-equal word)))
    (hintsight-tests--with-llm "The quick fox"
      (set-syntax-table text-mode-syntax-table)
      (setq hintsight-tests--answer " don't stop")
      (hintsight-tests--press " ")
      (expect (hintsight-tests--after-string) :to-equal "don't")))
  (it "drops an answer that goes on with the word before the spaces"
    (hintsight-tests--with-llm "The quick fox"
      (setq hintsight-tests--answer "es jump")
      (hintsight-tests--press " ")
      (expect hintsight-llm--suggestion :to-be nil)
      (expect (hintsight--preview) :to-be nil)))
  (it "drops an answer with more spaces than were cut, or no word after them"
    (dolist (answer '("  jumps" " " "" " ..."))
      (hintsight-tests--with-llm "The quick fox"
        (setq hintsight-tests--answer answer)
        (hintsight-tests--press " ")
        (expect hintsight-llm--suggestion :to-be nil))))
  (it "sends the text after point up to the end of the next line"
    (hintsight-tests--with-llm "One\ntwo three\nfour"
      (goto-char 4)
      (hintsight-tests--press " ")
      (expect hintsight-tests--asked :to-equal '(("One" "\ntwo three")))))
  (it "sends no text after point when only space follows"
    (hintsight-tests--with-llm "One\n  \n"
      (goto-char 4)
      (hintsight-tests--press " ")
      (expect hintsight-tests--asked :to-equal '(("One" nil)))))
  (it "starts the text it sends at the same place while it can, then at a later line"
    (hintsight-tests--with-llm "aaaa\nbbbb"
      (let ((hintsight-llm-prefix-size 12))
        (hintsight-tests--press " x\nyy zz ")
        (expect (reverse (mapcar #'car hintsight-tests--asked))
                :to-equal '("bbbb" "bbbb x\n" "bbbb x\nyy" "yy zz")))))
  (it "starts the text it sends mid-line when no line starts close enough"
    (hintsight-tests--with-llm "aaaa"
      (let ((hintsight-llm-prefix-size 12))
        (hintsight-tests--press " b c d e f")
        (expect (reverse (mapcar #'car hintsight-tests--asked))
                :to-equal '("aaaa" "aaaa b" "aaaa b c" "aaaa b c d" "c d e")))))
  (it "offers the suggestion while the typed text begins it, to short words only"
    (hintsight-tests--with-llm "The quick fox"
      (setq hintsight-tests--answer " jumps over")
      (hintsight-tests--press " j")
      (expect (hintsight-tests--after-string) :to-equal "umps")
      (expect (nth 2 (hintsight-llm--capf)) :to-equal '("jumps"))
      (hintsight-tests--press "um")
      (expect (hintsight-llm--capf) :to-be nil)
      (expect hintsight-llm--suggestion :not :to-be nil)))
  (it "asks no more at a word start that the suggestion goes on past"
    (hintsight-tests--with-llm "The quick fox"
      (setq hintsight-tests--answer " - item")
      (hintsight-tests--press " - ")
      (expect (length hintsight-tests--asked) :to-equal 1)
      (expect (hintsight-tests--after-string) :to-equal "item")))
  (it "drops the suggestion once the typed text leaves it"
    (hintsight-tests--with-llm "The quick fox"
      (setq hintsight-tests--answer " jumps over")
      (hintsight-tests--press " jx")
      (expect hintsight-llm--suggestion :to-be nil)
      (expect (hintsight--preview) :to-be nil)))
  (it "drops the suggestion once its word is typed, and asks again after it"
    (hintsight-tests--with-llm "The quick fox"
      (setq hintsight-tests--answer " jumps over")
      (hintsight-tests--press " jumps")
      (expect hintsight-llm--suggestion :to-be nil)
      (hintsight-tests--press " ")
      (expect (length hintsight-tests--asked) :to-equal 2)))
  (it "keeps the other capfs to symbols of three characters"
    ;; the mode sets the minimum to nil, and this capf answers anywhere
    (hintsight-tests--with-llm "word"
      (add-hook 'completion-at-point-functions #'hintsight-tests--anywhere-capf 90 t)
      (hintsight-tests--press " ")
      (expect (hintsight--preview) :to-be nil)
      (hintsight-tests--press "pr")
      (expect (hintsight--preview) :to-be nil)
      (hintsight-tests--press "e")
      (expect (nth 2 (hintsight--preview)) :to-equal "pre")))
  (it "keeps the request while the first word of its answer is typed"
    (hintsight-tests--with-llm "The quick fox"
      (setq hintsight-tests--answer 'later)
      (hintsight-tests--press " ju")
      (expect hintsight-tests--cancelled :to-equal 0)
      (funcall (car hintsight-tests--held) " jumps over")
      (expect (hintsight-tests--after-string) :to-equal "mps")))
  (it "shows no answer that an inhibit function vetoes, and keeps it for later"
    (hintsight-tests--with-llm "The quick fox"
      (let ((veto t))
        (add-hook 'completion-preview-inhibit-functions (lambda () veto) nil t)
        (setq hintsight-tests--answer 'later)
        (hintsight-tests--press " ")
        (funcall (car hintsight-tests--held) " jumps over")
        (expect (hintsight--preview) :to-be nil)
        (expect (nth 1 hintsight-llm--suggestion) :to-equal "jumps")
        (setq veto nil)
        (hintsight-tests--press "j")
        (expect (hintsight-tests--after-string) :to-equal "umps"))))
  (it "cancels the request when a command takes point off its word"
    (hintsight-tests--with-llm "The quick fox"
      (setq hintsight-tests--answer 'later)
      (hintsight-tests--press " j")
      (hintsight-tests--command #'backward-char 3)
      (expect hintsight-tests--cancelled :to-equal 1)
      (expect hintsight-llm--request :to-be nil)
      (funcall (car hintsight-tests--held) " jumps over")
      (expect hintsight-llm--suggestion :to-be nil)))
  (it "asks anew at the next word start, cancelling the request before"
    (hintsight-tests--with-llm "The quick fox"
      (setq hintsight-tests--answer 'later)
      (hintsight-tests--press " jumps ")
      (expect (length hintsight-tests--asked) :to-equal 2)
      (expect hintsight-tests--cancelled :to-equal 1)))
  (it "asks only after the commands that update the preview"
    (hintsight-tests--with-llm "The quick fox jumps"
      (hintsight-tests--command #'backward-word 1)
      (expect hintsight-tests--asked :to-be nil)))
  (it "shows the error of a backend once, and asks again at the next word start"
    (hintsight-tests--with-llm "The quick fox"
      (let ((hintsight-llm-backend (lambda (&rest _) (error "No model here")))
            (start (with-current-buffer (messages-buffer) (point-max))))
        (hintsight-tests--press " jumps ")
        (expect hintsight-llm--request :to-be nil)
        (expect (with-temp-buffer
                  (insert (hintsight-tests--messages-since start))
                  (count-matches "hintsight-llm: No model here" (point-min) (point-max)))
                :to-equal 1))))
  (it "inserts the word on TAB, and nothing after it"
    (hintsight-tests--with-llm "The quick fox"
      (setq hintsight-tests--answer " jumps over the dog")
      (execute-kbd-macro (kbd "SPC TAB"))
      (expect (buffer-string) :to-equal "The quick fox jumps")
      (expect (hintsight--preview) :to-be nil)))
  (it "logs each suggestion the preview stops showing, with what keys took"
    (let ((log (make-temp-file "hintsight-log")))
      (unwind-protect
          (progn
            (hintsight-tests--with-llm "The quick fox"
              (setq hintsight-llm-log-file log
                    hintsight-tests--answer '(" jumps over"))
              (execute-kbd-macro (kbd "SPC TAB SPC p r e p SPC")))
            (let ((lines (with-temp-buffer
                           (insert-file-contents log)
                           (mapcar #'read (split-string (buffer-string) "\n" t)))))
              (expect (mapcar (lambda (line) (seq-take (cddr line) 8)) lines)
                      :to-equal '((:source hintsight-llm :text "jumps" :taken "jumps"
                                           :commands (completion-preview-insert))
                                  (:source nil :text "prep" :taken nil :commands nil)))
              (expect (natnump (plist-get (car lines) :ms)) :to-be t)))
        (delete-file log))))
  (it "brings back the model's word on DEL after TAB, and typing on keeps it"
    (hintsight-tests--with-llm "The quick fox"
      (buffer-enable-undo)
      (hintsight-mode)
      (unwind-protect
          (progn
            (setq hintsight-tests--answer '(" jumps over"))
            (execute-kbd-macro (kbd "SPC TAB DEL j"))
            (expect (buffer-string) :to-equal "The quick fox j")
            (expect (hintsight-tests--after-string) :to-equal "umps")
            (expect (length hintsight-tests--asked) :to-equal 1))
        (hintsight-mode -1))))
  (it "logs a take that DEL takes back once more, marked :undone"
    (let ((log (make-temp-file "hintsight-log")))
      (unwind-protect
          (progn
            (hintsight-tests--with-llm "The quick fox"
              (buffer-enable-undo)
              (hintsight-mode)
              (unwind-protect
                  (progn
                    (setq hintsight-llm-log-file log
                          hintsight-tests--answer '(" jumps over"))
                    (execute-kbd-macro (kbd "SPC TAB DEL")))
                (hintsight-mode -1)))
            (let ((lines (with-temp-buffer
                           (insert-file-contents log)
                           (mapcar #'read (split-string (buffer-string) "\n" t)))))
              (expect (mapcar (lambda (line) (seq-take (cddr line) 8)) lines)
                      :to-equal '((:source hintsight-llm :text "jumps" :taken "jumps"
                                           :commands (completion-preview-insert))
                                  (:source hintsight-llm :text "jumps" :taken "jumps"
                                           :commands (hintsight-undo-insert))))
              (expect (mapcar (lambda (line) (plist-get line :undone)) lines)
                      :to-equal '(nil t))))
        (delete-file log))))
  (it "takes back its minimum and hooks when turned off"
    (hintsight-tests--with-shown-buffer
      (setq-local completion-at-point-functions (list #'hintsight-tests--capf))
      (let ((state (hintsight-tests--state))
            (capfs completion-at-point-functions))
        (hintsight-llm-mode)
        (expect completion-preview-minimum-symbol-length :to-be nil)
        (expect (car completion-at-point-functions) :to-be #'hintsight-llm--capf)
        (hintsight-llm-mode -1)
        (expect (local-variable-p 'completion-preview-minimum-symbol-length) :to-be nil)
        (expect completion-at-point-functions :to-equal capfs)
        (expect (local-variable-p 'post-command-hook) :to-be nil)
        (expect (local-variable-p 'completion-preview-inhibit-functions) :to-be nil)
        (let ((after (hintsight-tests--state)))
          (expect (seq-difference after state) :to-equal nil)
          (expect (seq-difference state after) :to-equal nil)))))
  (it "keeps the minimum that the buffer had, when turned on twice"
    (hintsight-tests--with-shown-buffer
      (setq-local completion-preview-minimum-symbol-length 2)
      (hintsight-llm-mode)
      (hintsight-llm-mode)
      (hintsight-llm-mode -1)
      (expect (local-variable-p 'completion-preview-minimum-symbol-length) :to-be t)
      (expect completion-preview-minimum-symbol-length :to-equal 2))))

(defun hintsight-tests--fake-curl (dir)
  "Put a curl into DIR that keeps its arguments and input and prints a reply."
  (let ((curl (expand-file-name "curl" dir)))
    (with-temp-file curl
      (insert "#!/bin/sh\n"
              "printf '%s\\n' \"$@\" > \"$HINTSIGHT_TESTS_DIR/args\"\n"
              "cat > \"$HINTSIGHT_TESTS_DIR/body\"\n"
              "sleep \"${HINTSIGHT_TESTS_SLEEP:-0}\"\n"
              "cat \"$HINTSIGHT_TESTS_DIR/reply\"\n"))
    (set-file-modes curl #o755)))

(defun hintsight-tests--file (dir name)
  "Return the text of the file NAME in DIR."
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents (expand-file-name name dir)))
    (buffer-string)))

(defun hintsight-tests--wait (done)
  "Wait up to 5 seconds for the function DONE to return non-nil."
  (let ((end (+ (float-time) 5)))
    ;; a process answers only while Emacs waits for it
    (while (and (not (funcall done)) (< (float-time) end))
      (accept-process-output nil 0.05))))

(defun hintsight-tests--ollama (dir prefix suffix reply &optional sleep)
  "Ask `hintsight-llm-ollama' through the fake curl in DIR, which prints REPLY.
Return (ANSWER CANCEL): the car of ANSWER is `none' until the answer
comes.  Without SLEEP, wait for it; with it, curl waits SLEEP seconds."
  (let ((coding-system-for-write 'utf-8))
    (write-region reply nil (expand-file-name "reply" dir) nil 'silent))
  (let* ((exec-path (cons dir exec-path))
         (process-environment (append (list (concat "HINTSIGHT_TESTS_DIR=" dir)
                                            (format "HINTSIGHT_TESTS_SLEEP=%s" (or sleep 0)))
                                      process-environment))
         (answer (list 'none))
         (cancel (hintsight-llm-ollama prefix suffix (lambda (text) (setcar answer text)))))
    (unless sleep
      (hintsight-tests--wait (lambda () (not (eq (car answer) 'none)))))
    (list answer cancel)))

(describe "hintsight-llm-ollama"
  :var (dir)
  (before-each
    (setq dir (make-temp-file "hintsight-curl" t)
          hintsight-llm--error nil)
    (hintsight-tests--fake-curl dir))
  (after-each (delete-directory dir t))

  (it "posts the text to /api/generate and calls back with the answer"
    (let ((hintsight-llm-ollama-url "http://localhost:11434/"))
      (expect (caar (hintsight-tests--ollama
                     dir "Él dijo" nil "{\"response\":\" que sí\",\"done_reason\":\"stop\"}"))
              :to-equal " que sí"))
    (expect (car (last (split-string (hintsight-tests--file dir "args") "\n" t)))
            :to-equal "http://localhost:11434/api/generate")
    (let ((body (json-parse-string (hintsight-tests--file dir "body") :object-type 'plist)))
      (expect (plist-get body :model) :to-equal hintsight-llm-ollama-model)
      (expect (plist-get body :prompt) :to-equal "Él dijo")
      (expect (plist-member body :suffix) :to-be nil)
      (expect (plist-get body :stream) :to-be :false)
      (expect (plist-get body :options)
              :to-equal '(:num_predict 6 :temperature 0 :stop ["\n"]))))
  (it "sends the text after point as the suffix"
    (hintsight-tests--ollama dir "One" "two" "{\"response\":\" and\"}")
    (expect (plist-get (json-parse-string (hintsight-tests--file dir "body")
                                          :object-type 'plist)
                       :suffix)
            :to-equal "two"))
  (it "drops the letters at the end of an answer cut at its length limit"
    (expect (caar (hintsight-tests--ollama
                   dir "The" nil
                   "{\"response\":\" cat sat on the m\",\"done_reason\":\"length\"}"))
            :to-equal " cat sat on the ")
    (expect (caar (hintsight-tests--ollama
                   dir "The" nil "{\"response\":\" catastroph\",\"done_reason\":\"length\"}"))
            :to-equal " ")
    ;; a cut after a character that is no letter or digit cuts no word
    (expect (caar (hintsight-tests--ollama
                   dir "The" nil "{\"response\":\" ~org-element-d\",\"done_reason\":\"length\"}"))
            :to-equal " ~org-element-"))
  (it "calls back with nil and says why once when the request fails"
    (let ((start (with-current-buffer (messages-buffer) (point-max)))
          (missing "{\"error\":\"model 'x' not found\"}"))
      (expect (caar (hintsight-tests--ollama dir "The" nil missing)) :to-be nil)
      (expect (caar (hintsight-tests--ollama dir "The" nil missing)) :to-be nil)
      (expect (caar (hintsight-tests--ollama dir "The" nil "curl: (7) Failed to connect"))
              :to-be nil)
      (expect (with-temp-buffer
                (insert (hintsight-tests--messages-since start))
                (list (count-matches "model 'x' not found" (point-min) (point-max))
                      (count-matches "Failed to connect" (point-min) (point-max))))
              :to-equal '(1 1))))
  (it "never calls back once cancelled, and leaves no process"
    (pcase-let ((`(,answer ,cancel)
                 (hintsight-tests--ollama dir "The" nil "{\"response\":\" cat\"}" 2)))
      (funcall cancel)
      (accept-process-output nil 0.3)
      (expect (car answer) :to-be 'none)
      (expect (seq-filter (lambda (process)
                            (string-prefix-p "hintsight-llm" (process-name process)))
                          (process-list))
              :to-equal nil))))

;;; hintsight-tests.el ends here
