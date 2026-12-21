;;;; suite.lisp -- glass-apps' tests.  A program's tests run when the program can be loaded
;;;; (Lem: lem.asd is on the source registry) and are reported skipped otherwise,
;;;; so the suite runs in a workspace that has none of them.
(defpackage :glass-apps-test (:use :cl) (:export #:run))
(in-package :glass-apps-test)

(defvar *failures* 0)

(defun check (name ok)
  "Report check NAME; a failed one also shows the grid, as it was then."
  (format t "~&  ~:[FAIL~;ok  ~] ~a~%" ok name)
  (unless ok
    (incf *failures*)
    (ignore-errors
     (let ((g (symbol-value (find-symbol "*GRID*" "LEM-GLASS"))))
       (dotimes (r (funcall (sym "GRID-ROWS" "LEM-GLASS") g))
         (format t "       |~a~%" (grid-text r)))))))

(defun sym (name package) (symbol-function (find-symbol name package)))

(defun grid-text (row)
  "Row ROW of Lem's grid as a string, trailing spaces trimmed."
  (let* ((g (symbol-value (find-symbol "*GRID*" "LEM-GLASS")))
         (cols (funcall (sym "GRID-COLS" "LEM-GLASS") g))
         (s (make-string cols)))
    (dotimes (c cols) (setf (char s c) (funcall (sym "GRID-CELL" "LEM-GLASS") g row c)))
    (string-right-trim " " s)))

(defun grid-has (text)
  (let ((g (symbol-value (find-symbol "*GRID*" "LEM-GLASS"))))
    (loop for r below (funcall (sym "GRID-ROWS" "LEM-GLASS") g)
          thereis (search text (grid-text r)))))

(defun count-in (text row)
  (loop with s = (grid-text row) for at = (search text s) then (search text s :start2 (1+ at))
        while at count t))

(defvar *coroutine* nil "Lem runs as a coroutine of this thread (hosted Modus), pumped here.")

(defun wait-until (test &optional (secs 20))
  (loop repeat (* secs 10)
        do (when *coroutine* (funcall (sym "PUMP" "LEM-GLASS")))
        when (funcall test) return t
        do (sleep 0.1)))

(defun wait-for (text &optional (secs 20)) (wait-until (lambda () (grid-has text)) secs))

(defun lem-there-p ()
  "Whether lem.asd is on the source registry, found WITHOUT reading it where ASDF can (reading
   it needs its DEFSYSTEM-DEPENDS-ON, deploy, which QUICKLOAD installs and FIND-SYSTEM would
   not).  An ASDF without the source-registry search (Modus's) is asked FIND-SYSTEM."
  (let ((search (and (find-package "ASDF/SOURCE-REGISTRY")
                     (find-symbol "SYSDEF-SOURCE-REGISTRY-SEARCH" "ASDF/SOURCE-REGISTRY"))))
    (if (and search (fboundp search))
        (funcall search "lem")
        (ignore-errors (asdf:find-system "lem/core" nil)))))

(defun compile-error-p (e)
  "Whether E is UIOP's COMPILE-FILE-ERROR, on a UIOP that has it."
  (let ((type (find-symbol "COMPILE-FILE-ERROR" "UIOP")))
    (and type (typep e type))))

(define-condition lem-does-not-build (error) ((reason :initarg :reason :reader reason)))

(defun load-lem ()
  "Load the grid and Lem under it.  An error in a file of another system than glass-apps' is
   Lem's (or a dependency's) on this Lisp -- upstream Lem uses SB-DEBUG:MAP-BACKTRACE, which an
   SBCL from 2022 does not have -- and is LEM-DOES-NOT-BUILD, not a failure of the glue."
  (handler-bind ((error
                   (lambda (e)
                     (when (and (compile-error-p e) (not (search "glass-apps" (princ-to-string e))))
                       (error 'lem-does-not-build :reason (princ-to-string e)))))
                 (warning #'muffle-warning))
    (%load-lem)))

(defun %load-lem ()
  ;; Lem's own dependencies are Quicklisp releases: QUICKLOAD installs any that are missing
  (progn
    (if (find-package "QL")
        ;; lem.asd's application system has :DEFSYSTEM-DEPENDS-ON deploy, needed to READ the
        ;; file, before Quicklisp's own fetching of missing systems is in play
        (progn (uiop:symbol-call :ql :quickload "deploy" :silent t)
               (uiop:symbol-call :ql :quickload "glass-apps/lem-grid" :silent t))
        (asdf:load-system "glass-apps/lem-grid"))))

(defun lem-tests ()
  "Lem drawing into a 60 x 12 grid, driven by keys as the desk's window drives it."
  (let ((key (sym "SEND-KEY" "LEM-GLASS")))
    ;; Lem's editor thread where threads share a heap (SBCL, bare Modus); a coroutine where
    ;; they do not (hosted Modus), as the desk's Editor window does it
    (setf *coroutine* (and (find-symbol "COROUTINES-START" "COMMON-LISP-USER")
                           (fboundp (find-symbol "COROUTINES-START" "COMMON-LISP-USER"))))
    (funcall (sym (if *coroutine* "START-HERE" "START") "LEM-GLASS") :cols 60 :rows 12)
    (check "Lem starts and draws its buffer's name" (wait-for "*tmp*"))
    (dolist (k '("h" "i" "Space" "t" "h" "e" "r" "e")) (funcall key k))
    (check "typed text reaches the grid" (wait-for "hi there"))
    (funcall key "x" :ctrl t) (funcall key "3")
    (check "C-x 3 splits the window: the text twice on one row"
           (wait-until (lambda ()
                         (let ((g (symbol-value (find-symbol "*GRID*" "LEM-GLASS"))))
                           (loop for r below (funcall (sym "GRID-ROWS" "LEM-GLASS") g)
                                 thereis (>= (count-in "hi there" r) 2))))))
    (funcall key "x" :meta t)
    (dolist (k '("d" "e" "s" "c" "r" "i" "b" "e" "-" "b" "i" "n" "d" "i" "n" "g" "s" "Return"))
      (funcall key k))
    (check "M-x describe-bindings shows the global keymap" (wait-for "global-keymap"))
    (funcall key "g" :ctrl t)
    (funcall key "x" :ctrl t) (funcall key "f" :ctrl t)
    (check "C-x C-f asks for a file" (wait-for "Find File"))
    (funcall key "g" :ctrl t)
    ;; two buffers: what Lem draws shows only once it says the screen is whole
    (let ((g (symbol-value (find-symbol "*GRID*" "LEM-GLASS")))
          (put (symbol-function (find-symbol "%PUT" "LEM-GLASS"))))
      (funcall put g 0 0 "@@@" 0 0 nil)
      (check "a draw is not shown before UPDATE-DISPLAY" (not (search "@@@" (grid-text 0))))
      (funcall (sym "GRID-PUBLISH" "LEM-GLASS") g)
      (check "...and is after it" (search "@@@" (grid-text 0))))))

(defun run ()
  (setf *failures* 0)
  (format t "~&glass-apps:~%")
  (if (lem-there-p)
      (handler-case (progn (load-lem) (lem-tests))
        (lem-does-not-build (c)
          (format t "~&  skip Lem: Lem itself does not build on this Lisp:~%    ~a~%" (reason c))))
      (format t "~&  skip Lem: no lem.asd on the source registry~%"))
  (when (plusp *failures*) (error "~d check~:p failed" *failures*))
  t)
