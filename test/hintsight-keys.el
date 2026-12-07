;;; hintsight-keys.el --- Real keys into emacs -nw under tmux -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;; Types each case into a terminal Emacs under a private tmux server, so no
;; window takes focus, and asks that Emacs through its server where the
;; display engine drew the bar.  make test-keys runs it.
;;
;;; Code:

(require 'server)
(require 'subr-x)

(defconst hintsight-keys--root
  (file-name-directory
   (directory-file-name (file-name-directory (or load-file-name buffer-file-name))))
  "The checkout.")

(defconst hintsight-keys--dir (expand-file-name ".sandbox/keys/" hintsight-keys--root)
  "Where the run keeps its sockets and the init directory and HOME it starts.")

(defconst hintsight-keys--lisp (or (getenv "HINTSIGHT_KEYS_LISP") hintsight-keys--root)
  "The directory the terminal Emacs loads hintsight.el from.")

(defconst hintsight-keys--page
  "¹barrel  ²baroque  ³barnacle  ⁴barometer  ⁵barracuda →"
  "The first page of the bar for the fixture's words.")

(defconst hintsight-keys--filler
  (concat "one two three four five six seven eight nine ten eleven twelve "
          "thirteen fourteen fifteen sixteen seventeen eighteen nineteen "
          "twenty thirty forty fifty sixty seventy eighty ninety hundred")
  "A line longer than two rows of the 80-column terminal.")

(defconst hintsight-keys--below
  (concat "word \n" (substring hintsight-keys--filler 0 70) "\nlast\n")
  "A word to complete over a row of text.")

;;; The terminal Emacs

(defun hintsight-keys--sh (program &rest args)
  "Run PROGRAM with ARGS and return its output; signal an error when it fails."
  (with-temp-buffer
    (let ((status (apply #'call-process program nil t nil args)))
      (unless (eql status 0)
        (error "%s %s: %s" program (string-join args " ") (string-trim (buffer-string))))
      (buffer-string))))

(defun hintsight-keys--tmux (&rest args)
  "Run tmux with ARGS on the private server of the run, without ~/.tmux.conf."
  (apply #'hintsight-keys--sh "tmux" "-f" "/dev/null"
         "-S" (expand-file-name "tmux.sock" hintsight-keys--dir) args))

(defun hintsight-keys--eval (form &optional seconds)
  "Evaluate FORM in the buffer the terminal Emacs shows, and return its value.
Signal an error when no answer comes within SECONDS, 30 by default."
  (let ((server-socket-dir (expand-file-name "sock/" hintsight-keys--dir))
        (seconds (or seconds 30)))
    (with-timeout (seconds (error "No answer in %ss to %S" seconds form))
      ;; a server request runs in whatever buffer is current, not the shown one
      (server-eval-at "hintsight-keys"
                      `(with-current-buffer (window-buffer (selected-window)) ,form)))))

(defun hintsight-keys--settle ()
  "Wait until the terminal Emacs has read the keys and drawn the bar."
  (sleep-for 0.2)
  (let ((end (+ (float-time) 10)))
    (while (and (< (float-time) end) (hintsight-keys--eval '(hintsight-keys-busy-p)))
      (sleep-for 0.1))))

(defun hintsight-keys--start ()
  "Start the terminal Emacs in an 80x24 tmux pane and wait for its server."
  (let ((sockets (expand-file-name "sock/" hintsight-keys--dir))
        (home (expand-file-name "home/" hintsight-keys--dir)))
    (ignore-errors (hintsight-keys--tmux "kill-server"))
    (when (file-directory-p hintsight-keys--dir)
      (delete-directory hintsight-keys--dir t))
    (make-directory sockets t)
    (set-file-modes sockets #o700)
    (make-directory home t)
    (hintsight-keys--tmux
     "new-session" "-d" "-s" "hk" "-x" "80" "-y" "24" "-c" home
     "env" "-i" (concat "HOME=" home) (concat "PATH=" (getenv "PATH"))
     (concat "LANG=" (or (getenv "LANG") "en_US.UTF-8"))
     (concat "TMPDIR=" (or (getenv "TMPDIR") "/tmp"))
     ;; A screen TERM keeps Emacs from querying the terminal at startup.
     "TERM=screen-256color"
     (concat "HINTSIGHT_KEYS_LISP=" hintsight-keys--lisp)
     (concat "HINTSIGHT_KEYS_ELPA=" package-user-dir)
     (concat "HINTSIGHT_KEYS_SOCKETS=" sockets)
     (expand-file-name invocation-name invocation-directory)
     "-nw" "-Q" "--init-directory" (expand-file-name "init" hintsight-keys--dir)
     "-l" (expand-file-name "test/hintsight-keys-init.el" hintsight-keys--root))
    (let ((end (+ (float-time) 30)))
      (while (and (not (file-exists-p (expand-file-name "hintsight-keys" sockets)))
                  (< (float-time) end))
        (sleep-for 0.25)))
    (hintsight-keys--settle)))

(defun hintsight-keys--stop ()
  "Stop the terminal Emacs and the tmux server."
  (ignore-errors (hintsight-keys--eval '(run-at-time 0.1 nil #'kill-emacs 0) 5))
  (sleep-for 0.3)
  (ignore-errors (hintsight-keys--tmux "kill-server")))

;;; Steps of a case

(defun hintsight-keys--reset (text after &rest settings)
  "Show TEXT with point after AFTER; SETTINGS are (VARIABLE VALUE) lists."
  (hintsight-keys--eval `(hintsight-keys-reset ,text ,after ',settings))
  (hintsight-keys--settle))

(defun hintsight-keys--type (&rest keys)
  "Type KEYS: a string types its characters, a symbol names a tmux key."
  (dolist (key keys)
    (if (stringp key)
        (hintsight-keys--tmux "send-keys" "-t" "=hk:" "-l" "--" key)
      (hintsight-keys--tmux "send-keys" "-t" "=hk:" (symbol-name key))))
  (hintsight-keys--settle))

(defun hintsight-keys--facts ()
  "Return where the terminal Emacs draws the bar, or nil when none shows."
  (hintsight-keys--eval '(hintsight-keys-facts)))

(defun hintsight-keys--bar-p ()
  "Non-nil while the bar sits in a buffer."
  (hintsight-keys--eval '(and hintsight--overlay (overlay-buffer hintsight--overlay) t)))

(defun hintsight-keys--echo-area ()
  "Return the bottom row of the terminal, where the echo area is."
  (thread-last (hintsight-keys--tmux "capture-pane" "-p" "-t" "=hk:")
               (string-lines)
               (last)
               (car)
               (string-trim)))

(defun hintsight-keys--placed (facts side covers)
  "Non-nil if FACTS put the whole first page SIDE rows off, covering COVERS."
  (and (equal (plist-get facts :side) side)
       (equal (plist-get facts :shift) 0)
       (equal (plist-get facts :covers) covers)
       (equal (plist-get facts :text) hintsight-keys--page)
       (plist-get facts :whole)
       (plist-get facts :kept)
       (memq (plist-get facts :tail) '(nil 0))))

(defun hintsight-keys--gone (keys)
  "Type bar, then KEYS; return (OK . GOT), OK when the bar showed and then went."
  (hintsight-keys--reset hintsight-keys--below "word ")
  (hintsight-keys--type "bar")
  (let ((shown (hintsight-keys--facts)))
    (apply #'hintsight-keys--type keys)
    (let ((after (hintsight-keys--bar-p)))
      (cons (and shown (not after)) (list :shown shown :after after)))))

;;; Cases

(defconst hintsight-keys--cases
  (list
   (cons "the fixture buffer runs completion-preview with hintsight-mode on"
         (lambda ()
           (hintsight-keys--reset "word \n" "word ")
           (let ((got (hintsight-keys--eval
                       '(list completion-preview-mode hintsight-mode
                              (and (memq 'hintsight--keys emulation-mode-map-alists) t)))))
             (cons (equal got '(t t t)) got))))

   (cons "three letters draw the bar over the row below, under the word"
         (lambda ()
           (hintsight-keys--reset hintsight-keys--below "word ")
           (hintsight-keys--type "bar")
           (let ((facts (hintsight-keys--facts)))
             (cons (and (hintsight-keys--placed facts 1 (length hintsight-keys--page))
                        (equal (plist-get facts :tail) 0)
                        (equal (plist-get facts :current) "barrel"))
                   facts))))

   ;; the word sits over the middle of a tab: the bar starts where the tab
   ;; starts, and a stretch after it fills the difference
   (cons "a bar narrower than the text it covers keeps the rest of the row in place"
         (lambda ()
           (hintsight-keys--reset
            (concat "word \n\t" (substring hintsight-keys--filler 0 60) "\nlast\n")
            "word " '(tab-width 8))
           (hintsight-keys--type "bar")
           (let ((facts (hintsight-keys--facts)))
             (cons (and (equal (plist-get facts :side) 1)
                        (equal (plist-get facts :shift) -5)
                        (equal (plist-get facts :covers) 52)
                        (plist-get facts :kept)
                        (equal (plist-get facts :tail) 0))
                   facts))))

   (cons "a short row below gets the bar after its text, still under the word"
         (lambda ()
           (hintsight-keys--reset (concat (make-string 20 ?x) " \nshort\nlast\n") "x ")
           (hintsight-keys--type "bar")
           (let ((facts (hintsight-keys--facts)))
             (cons (hintsight-keys--placed facts 1 0) facts))))

   (cons "on the last line of the buffer the bar opens a row below it"
         (lambda ()
           (hintsight-keys--reset "tail word " "word ")
           (hintsight-keys--type "bar")
           (let ((facts (hintsight-keys--facts)))
             (cons (hintsight-keys--placed facts 1 0) facts))))

   (cons "near the right edge the bar moves left to fit the window"
         (lambda ()
           (hintsight-keys--reset (concat (make-string 50 ?x) " ") "x ")
           (hintsight-keys--type "bar")
           (let ((facts (hintsight-keys--facts)))
             (cons (and (equal (plist-get facts :side) 1)
                        (equal (plist-get facts :shift)
                               (- (or (plist-get facts :width) 0)
                                  1 (length hintsight-keys--page) 51))
                        (plist-get facts :whole)
                        (plist-get facts :kept))
                   facts))))

   (cons "on the last row of the window the bar goes to the row above"
         (lambda ()
           (hintsight-keys--reset
            (concat (mapconcat (lambda (n) (format "line %d of plenty" n))
                               (number-sequence 1 60) "\n")
                    "\n")
            "line 30 of plenty")
           (hintsight-keys--eval
            '(set-window-start (selected-window)
                               (save-excursion
                                 (forward-line (- 1 (window-body-height)))
                                 (point))))
           (hintsight-keys--type " bar")
           (let ((facts (hintsight-keys--facts)))
             (cons (hintsight-keys--placed facts -1 0) facts))))

   ;; a second space, so the typed word does not run into "five"
   (cons "inside a wrapped paragraph the bar rewraps nothing"
         (lambda ()
           (hintsight-keys--reset
            (concat (string-replace "four five" "four  five" hintsight-keys--filler)
                    "\n\nlast\n")
            "three four " '(truncate-lines nil) '(word-wrap t))
           (hintsight-keys--type "bar")
           (let ((facts (hintsight-keys--facts)))
             (cons (and (hintsight-keys--placed facts 1 (length hintsight-keys--page))
                        (equal (plist-get facts :tail) 0))
                   facts))))

   ;; under "eleven" the bar would run past the end of the next row, which
   ;; wraps a column short of the bar's last one
   (cons "a bar wider than the rest of a wrapped row moves left, whole"
         (lambda ()
           (hintsight-keys--reset
            (concat (string-replace "eleven twelve" "eleven  twelve" hintsight-keys--filler)
                    "\n\nlast\n")
            "ten eleven " '(truncate-lines nil) '(word-wrap t))
           (hintsight-keys--type "bar")
           (let ((facts (hintsight-keys--facts)))
             (cons (and (equal (plist-get facts :side) 1)
                        (< (or (plist-get facts :shift) 0) 0)
                        (equal (plist-get facts :text) hintsight-keys--page)
                        (equal (plist-get facts :covers) (length hintsight-keys--page))
                        (plist-get facts :kept)
                        (equal (plist-get facts :tail) 0))
                   facts))))

   (cons "cycling moves the highlight to the next candidate"
         (lambda ()
           (hintsight-keys--reset hintsight-keys--below "word ")
           (hintsight-keys--type "bar" 'M-n)
           (let ((facts (hintsight-keys--facts)))
             (cons (and (hintsight-keys--placed facts 1 (length hintsight-keys--page))
                        (equal (plist-get facts :current) "baroque"))
                   facts))))

   (cons "M-3 inserts the third candidate and the bar goes"
         (lambda ()
           (hintsight-keys--reset hintsight-keys--below "word ")
           (hintsight-keys--type "bar")
           (let ((shown (hintsight-keys--facts)))
             (hintsight-keys--type 'M-3)
             (let ((after (hintsight-keys--bar-p))
                   (line (hintsight-keys--eval
                          '(save-excursion
                             (goto-char (point-min))
                             (buffer-substring-no-properties (point) (pos-eol))))))
               (cons (and shown (not after) (equal line "word barnacle"))
                     (list :shown shown :after after :line line))))))

   (cons "DEL right after M-3 takes the candidate back, and the bar marks it current"
         (lambda ()
           (hintsight-keys--reset hintsight-keys--below "word ")
           (hintsight-keys--type "bar" 'M-3 'BSpace)
           (let ((facts (hintsight-keys--facts))
                 (line (hintsight-keys--eval
                        '(save-excursion
                           (goto-char (point-min))
                           (buffer-substring-no-properties (point) (pos-eol))))))
             (cons (and (equal line "word bar")
                        (hintsight-keys--placed facts 1 (length hintsight-keys--page))
                        (equal (plist-get facts :current) "barnacle"))
                   (list :line line :facts facts)))))

   (cons "DEL after M-3 and a space deletes the space and nothing more"
         (lambda ()
           (hintsight-keys--reset hintsight-keys--below "word ")
           (hintsight-keys--type "bar" 'M-3 'Space 'BSpace)
           (let ((line (hintsight-keys--eval
                        '(save-excursion
                           (goto-char (point-min))
                           (buffer-substring-no-properties (point) (pos-eol))))))
             (cons (equal line "word barnacle") (list :line line)))))

   (cons "a space ends the word and the bar goes"
         (lambda () (hintsight-keys--gone '(Space))))

   (cons "a motion key removes the bar"
         (lambda () (hintsight-keys--gone '(C-b))))

   (cons "turning the mode off removes the bar, and typing draws none"
         (lambda ()
           (hintsight-keys--reset hintsight-keys--below "word ")
           (hintsight-keys--type "bar")
           (let ((shown (hintsight-keys--facts)))
             (hintsight-keys--eval '(hintsight-mode -1))
             (hintsight-keys--settle)
             (let ((off (hintsight-keys--bar-p)))
               (hintsight-keys--type "r")
               (let ((typed (hintsight-keys--bar-p))
                     (preview (hintsight-keys--eval '(and (hintsight--preview) t))))
                 (cons (and shown (not off) (not typed) preview)
                       (list :shown shown :off off :typed typed :preview preview)))))))

   (cons "M-o moves the bar into the echo area, and the preview stays"
         (lambda ()
           (hintsight-keys--reset hintsight-keys--below "word ")
           (hintsight-keys--type "bar" 'M-o)
           (let ((echo (hintsight-keys--echo-area))
                 (bar (hintsight-keys--bar-p))
                 (after (hintsight-keys--eval '(hintsight-keys-after-string))))
             (cons (and (equal echo hintsight-keys--page) (not bar) (equal after "rel"))
                   (list :echo echo :bar bar :after after)))))

   (cons "the next word keeps the bar in the echo area, and M-o brings it back"
         (lambda ()
           (hintsight-keys--reset hintsight-keys--below "word ")
           (hintsight-keys--type "bar" 'M-o 'Space "bar")
           (let ((echo (hintsight-keys--echo-area))
                 (bar (hintsight-keys--bar-p)))
             (hintsight-keys--type 'M-o)
             (let ((facts (hintsight-keys--facts))
                   (back (hintsight-keys--echo-area)))
               (cons (and (equal echo hintsight-keys--page)
                          (not bar)
                          (hintsight-keys--placed facts 1 (length hintsight-keys--page))
                          (not (equal back hintsight-keys--page)))
                     (list :echo echo :bar bar :facts facts :back back))))))

   (cons "with an idle delay the bar follows the delayed preview"
         (lambda ()
           (hintsight-keys--reset hintsight-keys--below "word "
                                  '(completion-preview-idle-delay 0.1))
           (hintsight-keys--type "bar")
           (sleep-for 0.5)
           (hintsight-keys--settle)
           (let ((facts (hintsight-keys--facts)))
             (cons (and (hintsight-keys--placed facts 1 (length hintsight-keys--page))
                        (equal (plist-get facts :current) "barrel"))
                   facts))))

   (cons "buffer words lead the bar, the nearest first, and words of the list follow"
         (lambda ()
           (let ((list (expand-file-name "words.txt" hintsight-keys--dir)))
             (with-temp-file list (insert "barley\nbarrel\nbargain\n"))
             (hintsight-keys--reset "barnacle\nbaroque baritone\nword \n" "word "
                                    '(completion-at-point-functions
                                      (hintsight-completion-at-point))
                                    (list 'hintsight-word-file list))
             (hintsight-keys--eval '(progn (hintsight--word-index hintsight-word-file) t))
             (hintsight-keys--type "bar")
             (let ((facts (hintsight-keys--facts)))
               (cons (and (equal (plist-get facts :text)
                                 "¹baritone  ²baroque  ³barnacle  ⁴barley  ⁵barrel →")
                          (equal (plist-get facts :current) "baritone"))
                     facts)))))

   (cons "a space after a word asks the model, and the preview shows its first word"
         (lambda ()
           (hintsight-keys--reset "word \nlast\n" "word "
                                  '(hintsight-keys-llm-answer " jumps over"))
           (hintsight-keys--type "fox" 'Space)
           (let ((after (hintsight-keys--eval '(hintsight-keys-after-string)))
                 (facts (hintsight-keys--facts)))
             (cons (and (equal after "jumps")
                        (equal (plist-get facts :text) "¹jumps")
                        (equal (plist-get facts :side) 1))
                   (list :after after :facts facts)))))

   (cons "TAB takes the model's word, and the bar goes"
         (lambda ()
           (hintsight-keys--reset "word \nlast\n" "word "
                                  '(hintsight-keys-llm-answer " jumps over"))
           (hintsight-keys--type "fox" 'Space)
           (let ((shown (hintsight-keys--eval '(hintsight-keys-after-string))))
             (hintsight-keys--type 'Tab)
             (let ((after (hintsight-keys--eval '(hintsight-keys-after-string)))
                   (bar (hintsight-keys--bar-p))
                   (line (hintsight-keys--eval
                          '(save-excursion
                             (goto-char (point-min))
                             (buffer-substring-no-properties (point) (pos-eol))))))
               (cons (and (equal shown "jumps")
                          (equal line "word fox jumps")
                          (not after)
                          (not bar))
                     (list :shown shown :line line :after after :bar bar))))))

   (cons "a character the suggestion does not go on with clears it"
         (lambda ()
           (hintsight-keys--reset "word \nlast\n" "word "
                                  '(hintsight-keys-llm-answer " jumps over"))
           (hintsight-keys--type "fox" 'Space)
           (let ((shown (hintsight-keys--eval '(hintsight-keys-after-string))))
             (hintsight-keys--type "x")
             (let ((after (hintsight-keys--eval '(hintsight-keys-after-string)))
                   (bar (hintsight-keys--bar-p))
                   (kept (hintsight-keys--eval 'hintsight-llm--suggestion)))
               (cons (and (equal shown "jumps") (not after) (not bar) (not kept))
                     (list :shown shown :after after :bar bar :kept kept))))))

   (cons "the bar leaves the window the user switched away from"
         (lambda ()
           (hintsight-keys--reset hintsight-keys--below "word ")
           (hintsight-keys--eval '(progn (split-window-below)
                                         (set-window-buffer (next-window)
                                                            (get-buffer-create "other"))
                                         t))
           (hintsight-keys--type "bar")
           (let ((shown (hintsight-keys--facts)))
             (hintsight-keys--type 'C-x "o")
             (let ((after (hintsight-keys--bar-p))
                   (selected (hintsight-keys--eval '(buffer-name (window-buffer)))))
               (cons (and shown (not after) (equal selected "other"))
                     (list :shown shown :after after :selected selected)))))))
  "Each case as (LABEL . FUNCTION); FUNCTION returns (OK . WHAT-IT-SAW).")

(defun hintsight-keys-main ()
  "Run every case, print one line each and the failures in full, then exit."
  (unless (executable-find "tmux")
    (princ "test-keys needs tmux on PATH\n")
    (kill-emacs 1))
  (let ((results
         (unwind-protect
             (progn
               (hintsight-keys--start)
               (mapcar
                (pcase-lambda (`(,label . ,run))
                  (pcase-let ((`(,ok . ,got)
                               (condition-case err
                                   (funcall run)
                                 (error (cons nil (list :error err))))))
                    (princ (format "%s  %s\n" (if ok "PASS" "FAIL") label))
                    (unless ok
                      (princ (format "      got: %S\n" got)))
                    (cons label ok)))
                hintsight-keys--cases))
           (hintsight-keys--stop))))
    (let ((failed (seq-remove #'cdr results)))
      (princ (format "%d cases, %d failed\n" (length results) (length failed)))
      (kill-emacs (if failed 1 0)))))

;;; hintsight-keys.el ends here
