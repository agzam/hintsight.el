;;; hintsight-tests.el --- Tests for hintsight.el -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;; The bar, the mode and its keys, against the real completion-preview.
;; A batch frame answers nil to `pos-visible-in-window-p', so where the
;; bar lands on screen is left to the display tests.
;;
;;; Code:

(require 'buttercup)
(require 'completion-preview)
;; Loading the source expands its macros, which loads their libraries;
;; load them first, so the snapshot below holds only what hintsight adds.
(require 'easy-mmode)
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
  "Turn the mode off, forget the bar and the exits of the fixture."
  (hintsight-mode -1)
  (setq hintsight--overlay nil
        hintsight-tests--exits nil))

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
  (it "returns the start, index, common part and suffixes of a preview"
    (hintsight-tests--with-preview "pre"
      (expect (hintsight--preview)
              :to-equal '(1 0 "pre" ("p" "ss" "fix" "sume" "amble" "cision" "vention")))))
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
  (it "ends every face list with its own face over default"
    ;; An overlay string takes the face of the buffer text under it; with
    ;; `default' last the bar looks the same over a comment or a heading.
    (let ((str (hintsight--string 1 "pre" '("fix" "amble" "sume" "tend"
                                           "cision" "view"))))
      (expect (seq-every-p
               (lambda (i)
                 (equal (last (get-text-property i 'face str) 2)
                        '(hintsight-bar default)))
               (number-sequence 0 (1- (length str))))
              :to-be t)))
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

  (it "adds its two hooks and its keys, and takes all of them back"
    (let ((before (hintsight-tests--state)))
      (hintsight-mode)
      (expect (memq #'hintsight--refresh (default-value 'completion-preview-active-mode-hook))
              :to-be-truthy)
      (expect (memq #'hintsight--refresh (default-value 'post-command-hook))
              :to-be-truthy)
      (expect (memq 'hintsight--keys emulation-mode-map-alists) :to-be-truthy)
      (hintsight-mode -1)
      (let ((after (hintsight-tests--state)))
        (expect (seq-difference after before) :to-equal nil)
        (expect (seq-difference before after) :to-equal nil))))
  (it "binds M-1 to M-5 while a preview shows, and no key without one"
    (hintsight-mode)
    (with-temp-buffer
      (expect (key-binding (kbd "M-2")) :not :to-be #'hintsight-insert))
    (hintsight-tests--with-preview "pre"
      (expect (mapcar (lambda (n) (key-binding (kbd (format "M-%d" n))))
                      '(1 2 3 4 5))
              :to-equal (make-list 5 #'hintsight-insert))
      (hintsight-mode -1)
      (expect (key-binding (kbd "M-2")) :not :to-be #'hintsight-insert)))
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

;;; hintsight-tests.el ends here
