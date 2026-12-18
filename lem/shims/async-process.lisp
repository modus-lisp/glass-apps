;;;; async-process.lisp -- the five ASYNC-PROCESS functions lem-process calls,
;;;; on UIOP:LAUNCH-PROGRAM, for Modus.
;;;;
;;;; Upstream async-process is a C library through CFFI.  Modus has no CFFI, so
;;;; the Lem loader defines the system "async-process" as this file before
;;;; lem-process asks for it (see lem/lisp-mode.lisp).  Where there are no
;;;; child processes (a bare desk), CREATE-PROCESS signals an error: Lem's own
;;;; Lisp connection does not need one.

(defpackage :async-process
  (:use :cl)
  (:export #:create-process #:delete-process #:process-alive-p
           #:process-receive-output #:process-send-input #:process-pid))
(in-package :async-process)

(defstruct (process (:constructor %make-process (info)))
  info)

(defun create-process (command &key nonblock (buffer-size 2048) directory)
  "Start COMMAND (a list of strings) with piped stdin and merged stdout/stderr."
  (declare (ignore nonblock buffer-size))
  (%make-process
   (if directory
       (uiop:with-current-directory (directory)
         (uiop:launch-program command :input :stream :output :stream
                                      :error-output :output))
       (uiop:launch-program command :input :stream :output :stream
                                    :error-output :output))))

(defun process-pid (process)
  (uiop:process-info-pid (process-info process)))

(defun process-alive-p (process)
  (uiop:process-alive-p (process-info process)))

(defun delete-process (process)
  (let ((info (process-info process)))
    (when (uiop:process-alive-p info)
      (uiop:terminate-process info))
    (uiop:close-streams info)))

(defun process-send-input (process string)
  (let ((s (uiop:process-info-input (process-info process))))
    (write-string string s)
    (force-output s)))

(defun process-receive-output (process)
  "What the child has written: blocks for the first character, then takes
   whatever else is ready.  NIL at end of file."
  (let* ((s (uiop:process-info-output (process-info process)))
         (c (read-char s nil nil)))
    (when c
      (with-output-to-string (out)
        (write-char c out)
        (loop for d = (read-char-no-hang s nil nil)
              while d do (write-char d out))))))
