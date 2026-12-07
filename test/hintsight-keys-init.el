;;; hintsight-keys-init.el --- Init of the emacs -nw that hintsight-keys.el types into -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;; hintsight from HINTSIGHT_KEYS_LISP and cape from HINTSIGHT_KEYS_ELPA, a
;; fixture buffer that completes "bar" to seven words, and a server through
;; which the runner resets the buffer, waits for the bar and asks where the
;; display engine drew it.
;;
;;; Code:

;; A native compilation started here would outlive the Emacs the run kills.
(setq native-comp-jit-compilation nil)
(when-let* ((elpa (getenv "HINTSIGHT_KEYS_ELPA")))
  (setq package-user-dir elpa)
  (package-initialize))
(add-to-list 'load-path (getenv "HINTSIGHT_KEYS_LISP"))
(require 'hintsight)
(require 'server)

(setq inhibit-startup-screen t
      make-backup-files nil
      auto-save-default nil
      ring-bell-function #'ignore)

;; completion-preview binds no key to cycling.
(keymap-set completion-preview-active-mode-map "M-n" #'completion-preview-next-candidate)

(defconst hintsight-keys-words
  '("barrel" "baroque" "barnacle" "barometer" "barracuda" "barricade" "bartender")
  "What the fixture completes \"bar\" to, in the order the bar lists them.")

(defun hintsight-keys--capf ()
  "Complete the symbol at point from `hintsight-keys-words', unsorted."
  (when-let* ((bounds (bounds-of-thing-at-point 'symbol)))
    (list (car bounds) (cdr bounds)
          (lambda (string pred action)
            (if (eq action 'metadata)
                '(metadata (cycle-sort-function . identity))
              (complete-with-action action hintsight-keys-words string pred))))))

(defvar-local hintsight-keys-llm-answer nil
  "What the stub model answers in the fixture buffer; nil keeps the LLM mode off.")

(defun hintsight-keys--backend (_prefix _suffix callback)
  "Answer CALLBACK with `hintsight-keys-llm-answer' a little later, as a server does."
  (let ((timer (run-at-time 0.05 nil callback hintsight-keys-llm-answer)))
    (lambda () (cancel-timer timer))))

(setq hintsight-llm-backend #'hintsight-keys--backend)

(defun hintsight-keys-after-string ()
  "Return the text that the preview shows after point, or nil."
  (and completion-preview-active-mode
       (substring-no-properties (overlay-get completion-preview--overlay 'after-string))))

(defun hintsight-keys-reset (text after settings)
  "Show TEXT alone in the frame with point after AFTER and SETTINGS set.
SETTINGS is a list of (VARIABLE VALUE), each local to the fixture buffer."
  (hintsight-mode -1)
  (hintsight-echo-area-mode -1)
  (delete-other-windows)
  (when-let* ((old (get-buffer "fixture")))
    (kill-buffer old))
  (switch-to-buffer (get-buffer-create "fixture"))
  (insert text)
  (setq-local completion-at-point-functions (list #'hintsight-keys--capf)
              truncate-lines t)
  (pcase-dolist (`(,variable ,value) settings)
    (set (make-local-variable variable) value))
  (completion-preview-mode)
  (when hintsight-keys-llm-answer
    (hintsight-llm-mode))
  (goto-char (point-min))
  (search-forward after)
  (set-window-start (selected-window) (point-min))
  (hintsight-mode)
  t)

(defun hintsight-keys-busy-p ()
  "Non-nil while keys or a draw of the bar are still pending."
  (or (null (current-idle-time))
      (input-pending-p)
      (and hintsight--timer t)))

(defun hintsight-keys--row-starts ()
  "Return the positions the selected window shows in the first column of each row."
  (mapcar (lambda (row) (posn-point (posn-at-x-y 0 row)))
          (number-sequence 0 (1- (window-body-height)))))

(defun hintsight-keys--current (string)
  "Return the candidate that the bar STRING marks as current."
  (when-let* ((marked (seq-filter
                       (lambda (i)
                         (memq 'hintsight-current
                               (ensure-list (get-text-property i 'face string))))
                       (number-sequence 0 (1- (length string))))))
    (substring-no-properties string (car marked) (1+ (car (last marked))))))

(defun hintsight-keys-facts ()
  "Describe where the display engine draws the bar, or nil when none shows.
:side is the bar's row minus the word's row, :shift its first column
minus the word's, :whole whether its last character is on that row too.
:kept says no row start moved; :tail is how far the text after it moved."
  (when-let* ((bar hintsight--overlay)
              ((overlay-buffer bar))
              (string (overlay-get bar 'before-string))
              (first (string-match "[←¹]" string))
              (preview (hintsight--preview))
              (word (pos-visible-in-window-p (car preview) nil t)))
    (let* ((row (- (cadr word) (window-header-line-height) (window-tab-line-height)))
           (start (overlay-start bar))
           (end (overlay-end bar))
           (cols (number-sequence 0 (1- (window-body-width))))
           (shows (lambda (index col row)
                    (let ((at (posn-string (posn-at-x-y col row))))
                      (and (eq (car at) string) (eql (cdr at) index)))))
           (cell (seq-some
                  (lambda (row)
                    (when-let* ((col (seq-find (lambda (col) (funcall shows first col row))
                                               cols)))
                      (cons col row)))
                  (seq-filter (lambda (row) (< -1 row (window-body-height)))
                              (list (1- row) (1+ row)))))
           (with (list (hintsight-keys--row-starts)
                       (car (pos-visible-in-window-p end nil t))))
           (without (progn
                      (delete-overlay bar)
                      (prog1 (list (hintsight-keys--row-starts)
                                   (car (pos-visible-in-window-p end nil t)))
                        (move-overlay bar start end)))))
      (list :side (and cell (- (cdr cell) row))
            :shift (and cell (- (car cell) (car word)))
            :whole (and cell
                        (seq-some (lambda (col)
                                    (funcall shows (1- (length string)) col (cdr cell)))
                                  cols)
                        t)
            :text (substring-no-properties string first)
            :covers (- end start)
            :kept (equal (car with) (car without))
            :tail (and (< start end)
                       (not (eq (char-after end) ?\n))
                       (- (cadr with) (cadr without)))
            :current (hintsight-keys--current string)
            :width (window-body-width)))))

(setq server-socket-dir (getenv "HINTSIGHT_KEYS_SOCKETS")
      server-name "hintsight-keys")
(server-start)

;;; hintsight-keys-init.el ends here
