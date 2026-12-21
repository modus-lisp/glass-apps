;;;; desk.lisp -- Lem in a window of the glass desk (vessel's app.lisp desk: the T420, PCs).
;;;;
;;;; The window is a glass-term terminal that is never fed bytes: each tick copies the rows
;;;; Lem changed in the grid (grid.lisp) into the terminal's cells and lets glass-term draw
;;;; them, with its glyph cache.  Keys arrive as X keysyms with the modifiers as keys of their
;;;; own, and go to Lem as Lem keys.  Lem runs on a thread of its own where threads share the
;;;; heap (bare x64), else as a coroutine of the desk's thread (main-thread.lisp).
(in-package :lem-glass)

(defun %cl-user (name) (find-symbol name "COMMON-LISP-USER"))

(defparameter *keysym-names*
  '((#xff08 . "Backspace") (#xff09 . "Tab") (#xff0d . "Return") (#xff8d . "Return")
    (#xff1b . "Escape") (#xffff . "Delete") (#xff50 . "Home") (#xff51 . "Left")
    (#xff52 . "Up") (#xff53 . "Right") (#xff54 . "Down") (#xff55 . "PageUp")
    (#xff56 . "PageDown") (#xff57 . "End") (#xff63 . "Insert") (#x20 . "Space")))

(defun %keysym->sym (ks)
  "Lem's name for keysym KS, and whether a held Shift is part of the key (named keys) rather
   than already in the character (printable ones).  NIL for keys Lem has no name for."
  (cond ((cdr (assoc ks *keysym-names*)) (values (cdr (assoc ks *keysym-names*)) t))
        ((<= #xffbe ks #xffc9) (values (format nil "F~D" (+ 1 (- ks #xffbe))) t))
        ((or (<= #x21 ks #x7e) (<= #xa0 ks #xff)) (values (string (code-char ks)) nil))
        ((<= #x1000100 ks #x110ffff) (values (string (code-char (- ks #x1000000))) nil))
        ;; a C0 code from a keyboard that applies Control itself (the Zero's)
        ((< 0 ks 32) (values (string (char-downcase (code-char (+ ks 64)))) :ctrl))
        (t nil)))

(defun %font ()
  (let ((v (%cl-user "*KILN-MONO-FONT*")))
    (or (and v (boundp v) (symbol-value v)) (glass:default-font))))

(defun %copy-rows (tm g)
  "Copy G's dirty rows and its cursor into glass-term terminal TM, all from one screen."
  (grid-call-with-dirty g (lambda (rows) (%copy-rows-1 tm g rows))))

(defun %copy-rows-1 (tm g rows)
  (let ((cols (min (grid-cols g) (glass-term::terminal-cols tm))))
    (dolist (r rows)
      (when (< r (glass-term::terminal-rows tm))
        (dotimes (c cols)
          (multiple-value-bind (ch fg bg bold) (grid-cell g r c)
            (setf (glass-term::tchar tm c r) (glass-term::mkchar (char-code ch) bold)
                  (glass-term::tcolor tm c r) (glass-term::mkcolor fg bg))))))
    (multiple-value-bind (x y) (grid-cursor g)
      (setf (glass-term::terminal-cx tm) (min x (max 0 (1- (glass-term::terminal-cols tm))))
            (glass-term::terminal-cy tm) (min y (max 0 (1- (glass-term::terminal-rows tm))))))
    (when rows (incf (glass-term::terminal-gen tm)))
    rows))

(defun %start-lem (cols rows)
  "Lem as a coroutine of the desk's thread where the image has them (hosted x64, whose
   threads share no state), else on its own editor thread (bare x64: a thread allocates in
   region 0 and may store anywhere)."
  (if (let ((s (find-symbol "COROUTINES-START" "COMMON-LISP-USER"))) (and s (fboundp s)))
      (start-here :cols cols :rows rows)
      (start :cols cols :rows rows)))

(defun %lem-alive-p ()
  "Whether Lem runs: its coroutine not done, or its editor thread alive."
  (if *lem* (not (%co "COROUTINE-DONE-P" *lem*)) (running-p)))

(defun lem-app (fb)
  "The Editor window: the desk's app contract, (values on-key on-pointer tick copy-p close
   resize text-p)."
  (let ((tm (glass-term:make-terminal :cols 20 :rows 4 :ppem 15 :font (%font) :nerd-font nil
                                      :pty (lambda (s) (declare (ignore s)) nil)))
        (ctrl nil) (meta nil) (shift nil) (super nil) (esc nil))
    (glass-term:resize-terminal-px tm (glass:fb-width fb) (glass:fb-height fb))
    (setf (glass-term:terminal-fb tm) fb
          (glass-term::terminal-drawn-chars tm) nil)
    (glass:fb-fill fb *default-background*)
    (if (%lem-alive-p)
        (resize (glass-term::terminal-cols tm) (glass-term::terminal-rows tm))
        (%start-lem (glass-term::terminal-cols tm) (glass-term::terminal-rows tm)))
    (values
     (lambda (down ks)
       (cond ((member ks '(#xffe3 #xffe4)) (setf ctrl down))
             ((member ks '(#xffe9 #xffea #xffe7 #xffe8)) (setf meta down))
             ((member ks '(#xffe1 #xffe2)) (setf shift down))
             ((member ks '(#xffeb #xffec)) (setf super down))
             ((not down) nil)
             (t (multiple-value-bind (sym kind) (%keysym->sym ks)
                  (when sym
                    ;; Lem gone (it ended, or an error took it down): the next key starts it again
                    (unless (%lem-alive-p)
                      (%start-lem (glass-term::terminal-cols tm) (glass-term::terminal-rows tm)))
                    (cond
                      ;; ESCAPE, THEN A KEY: Meta and that key, as in Emacs, for a keyboard
                      ;; whose Alt the desk does not see; Escape twice is Escape
                      ((and (equal sym "Escape") (not (or ctrl meta super)) (not esc)) (setf esc t))
                      (t (send-key (if (and ctrl (= (length sym) 1)) (string-downcase sym) sym)
                                   :ctrl (or ctrl (eq kind :ctrl))
                                   :meta (or meta (and esc (not (equal sym "Escape"))))
                                   :super super :shift (and shift (eq kind t)))
                         (setf esc nil))))))))
     nil
     (lambda ()
       (%run-due-timers)
       (when *lem* (pump))
       (%copy-rows tm *grid*)
       (glass-term::render tm)
       (glass-term:terminal-take-dirty tm))
     nil
     nil
     (lambda (w h)
       (glass-term:resize-terminal-px tm w h)
       (setf (glass-term::terminal-drawn-chars tm) nil)
       (resize (glass-term::terminal-cols tm) (glass-term::terminal-rows tm)))
     t)))

(defun %on-desk (desk dw dh)
  (funcall (%cl-user "%KILN-DESK-REGISTER-APP") desk "Editor" #'lem-app
           :width (min dw 760) :height (min (- dh 80) 560)))

(let ((hooks (%cl-user "*KILN-DESK-SETUP-HOOKS*")))
  (when (and hooks (boundp hooks))
    (setf (symbol-value hooks)
          (append (remove '%on-desk (symbol-value hooks)) (list '%on-desk)))))
