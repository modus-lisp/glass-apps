;;;; main-thread.lisp -- Lem on the desk's own thread, as a coroutine.
;;;;
;;;; Lem runs its command loop on an editor thread of its own.  Modus threads share no heap
;;;; (a thread may not store its objects into shared memory), and Lem's editor thread changes
;;;; global state everywhere, so here the command loop runs as a COROUTINE of the thread
;;;; that shows the grid: one heap, one thread, control handed over explicitly.  PUMP runs
;;;; Lem until it has nothing to do; Lem waits for an event in one place, RECEIVE-EVENT, and
;;;; there it hands control back instead of blocking.
;;;;
;;;; LOAD-TIME PATCH: LEM-CORE::RECEIVE-EVENT is redefined here, unchanged except that an
;;;; empty queue yields to the caller of PUMP rather than waiting on a condition variable.
(in-package :lem-glass)

(defvar *lem* nil "Lem's coroutine, or NIL.")
(defvar *main* 0 "The coroutine that runs PUMP (the desk's).")

(defun %yield ()
  "Hand control back to PUMP's caller; return when PUMP is called again."
  (funcall (intern "COROUTINE-TRANSFER" "COMMON-LISP-USER") *main* :waiting))

(in-package :lem-core)

(defun receive-event (timeout)
  "Lem's RECEIVE-EVENT (event-queue.lisp), but an empty queue yields to the desk (see
   glass-apps' lem/main-thread.lisp) where Lem's would wait.  TIMEOUT is in seconds, or NIL."
  (let ((deadline (and timeout
                       (+ (get-internal-real-time)
                          (round (* timeout internal-time-units-per-second))))))
    (loop
      (if (and lem-glass::*lem* (zerop (event-queue-length)))
          (if (and deadline (>= (get-internal-real-time) deadline))
              (return nil)
              (lem-glass::%yield))
          ;; on Lem's own thread (no coroutine), its wait as Lem has it
          (let ((e (dequeue *editor-event-queue*
                            :timeout (if lem-glass::*lem* 0 timeout) :timeout-value :timeout)))
            (cond ((null e) (return nil))
                  ((eql e :timeout) (unless lem-glass::*lem* (return nil)))
                  ((eql e :resize)
                   (when (>= 1 (event-queue-length))
                     (update-on-display-resized)))
                  ((or (functionp e) (symbolp e))
                   (funcall e))
                  (t (return e))))))))

(in-package :lem-glass)

(defun %co (name &rest args)
  (apply (intern name "COMMON-LISP-USER") args))

(defun %editor-body (args)
  "What LEM-CORE::RUN-EDITOR-THREAD's thread runs, on this coroutine."
  (lem-core::with-editor-stream ()
    (lem-core::set-global-timer-manager (make-instance 'lem-core::lem-timer-manager))
    (setf lem-core::*in-the-editor* t)
    (lem-core::setup)
    (lem-core::end-editor (lem-core::toplevel-command-loop (lambda () (lem-core::init args)))
                          (lambda (report) (declare (ignore report)) nil)))
  (setf lem-core::*in-the-editor* nil)
  :ended)

(defun start-here (&key (cols 80) (rows 24) args)
  "Start Lem as a coroutine of this thread on a fresh COLS x ROWS grid, and run it until it
   waits.  PUMP runs it again."
  (unless (and *lem* (not (%co "COROUTINE-DONE-P" *lem*)))
    (%co "COROUTINES-START")
    (setf *main* (%co "COROUTINE-CURRENT"))
    (setf *grid* (make-grid cols rows))
    (setf lem-core::*implementation* (make-instance 'glass))
    (let ((parsed (lem-core::parse-args args)))
      (setf *lem* (%co "COROUTINE-CREATE" (lambda (v) (declare (ignore v)) (%editor-body parsed)))))
    (pump))
  *grid*)

(defun pump ()
  "Run Lem until it waits for an event.  NIL once Lem has ended."
  (when (and *lem* (not (%co "COROUTINE-DONE-P" *lem*)))
    (%run-due-timers)
    (%co "COROUTINE-TRANSFER" *lem* nil)
    (not (%co "COROUTINE-DONE-P" *lem*))))

;;; ---- timers and background jobs without threads -------------------------------------------
;;; Lem gives every timer a thread that sleeps and then posts the timer's function as an
;;; event, and runs a background job on a thread of its own.  Here a timer is a due time that
;;; PUMP checks, and a job runs as an event.  LOAD-TIME PATCHES of LEM-CORE::START-TIMER-THREAD,
;;; LEM-CORE::STOP-TIMER-THREAD and LEM-CORE::CALL-BACKGROUND-JOB.
(defvar *timers* nil "((TIMER DUE-TIME MS REPEAT-P MANAGER) ...)")

(in-package :lem/common/timer)

(defun start-timer-thread (timer ms repeat-p)
  (push (list timer (+ (get-internal-real-time) (lem-glass::%ms->ticks ms)) ms repeat-p
              *timer-manager*)
        lem-glass::*timers*))

(defun stop-timer-thread (timer)
  ;; as the timer's thread does when told to stop
  (when (find timer lem-glass::*timers* :key #'first)
    (setf lem-glass::*timers* (remove timer lem-glass::*timers* :key #'first))
    (expire-timer timer)))

(in-package :lem-core)

(defun call-background-job (function cont)
  (send-event
   (lambda ()
     (let ((result (handler-case (funcall function)
                     (error (c) (message "~A" c) (return-from call-background-job nil)))))
       (funcall cont result)))))

(in-package :lem-glass)

(defun %ms->ticks (ms) (round (* ms internal-time-units-per-second) 1000))

(defun %run-due-timers ()
  "Post every due timer's function to Lem, as its timer thread would."
  (let ((now (get-internal-real-time)))
    (dolist (e (copy-list *timers*))
      (destructuring-bind (timer due ms repeat-p manager) e
        (when (>= now due)
          (if repeat-p
              (setf (second e) (+ now (%ms->ticks ms)))
              (setf *timers* (remove e *timers*)))
          (lem/common/timer::send-timer-notification
           manager (lambda () (lem/common/timer::call-timer-function timer))))))))
