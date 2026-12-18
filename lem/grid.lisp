;;;; grid.lisp -- Lem's frontend protocol (LEM-IF) on a character grid.
;;;;
;;;; Lem runs its editor on a thread of its own (LEM-CORE::RUN-EDITOR-THREAD) and asks the
;;;; frontend to draw through LEM-IF generics.  Here every draw lands in a grid of cells --
;;;; a character, a foreground and background colour (#xRRGGBB) and a bold bit -- under a
;;;; lock, and Lem's UPDATE-DISPLAY shows the screen it finished (two buffers, below).
;;;; Whatever shows the grid (the glass window in desk.lisp, a test) takes the dirty rows with
;;;; GRID-TAKE-DIRTY and reads cells with GRID-CELL.  Keys
;;;; go the other way with SEND-KEY.  Nothing here draws pixels or blocks the caller.
(defpackage :lem-glass
  (:use :cl)
  (:export #:glass #:*grid* #:make-grid #:grid-cols #:grid-rows #:grid-cell
           #:grid-take-dirty #:grid-call-with-dirty #:grid-cursor #:grid-changed-p #:grid-lock
           #:start #:start-here #:pump #:send-key #:resize #:running-p #:*default-foreground* #:*default-background*))
(in-package :lem-glass)

(defvar *default-foreground* #xd8dee9)
(defvar *default-background* #x15181e)

;;; ---- the grid ---------------------------------------------------------------------------
;;; TWO BUFFERS.  Lem draws a screen in many calls (clear, each line, the modelines, the
;;; borders) and says it is done with UPDATE-DISPLAY.  It draws into the BACK cells (CHARS ...)
;;; and marks rows PENDING; UPDATE-DISPLAY copies the pending rows to the FRONT cells (SHOWN-
;;; ...) and marks them DIRTY, all under the lock, and the window reads only the front.  With
;;; one buffer the window copied rows in the middle of a redisplay: M-x describe-bindings over a
;;; split screen showed the new list beside the old divider and window (the T420 demo, 00:33).
(defstruct (grid (:constructor %make-grid))
  cols rows
  chars fgs bgs bolds pending                   ; Lem's back buffer, and its rows drawn since
  shown-chars shown-fgs shown-bgs shown-bolds   ; the front: the last whole screen
  dirty                                         ; front rows changed since the window took them
  (cursor-x 0) (cursor-y 0)                     ; Lem's, as it draws
  (shown-x 0) (shown-y 0)                       ; the front's
  (changed nil)                         ; any row dirty since the last take
  (lock (bt2:make-lock :name "lem-glass grid")))

(defun make-grid (cols rows)
  (flet ((cells (init) (make-array (list rows cols) :initial-element init)))
    (let ((g (%make-grid :cols cols :rows rows
                         :chars (cells #\Space) :fgs (cells *default-foreground*)
                         :bgs (cells *default-background*) :bolds (cells nil)
                         :shown-chars (cells #\Space) :shown-fgs (cells *default-foreground*)
                         :shown-bgs (cells *default-background*) :shown-bolds (cells nil)
                         :pending (make-array rows :initial-element nil)
                         :dirty (make-array rows :initial-element t))))
      (setf (grid-changed g) t)
      g)))

(defun grid-publish (g)
  "Lem's screen is whole: its pending rows and cursor become the front's (LEM-IF:UPDATE-DISPLAY)."
  (bt2:with-lock-held ((grid-lock g))
    (let ((p (grid-pending g)) (cols (grid-cols g)))
      (dotimes (r (grid-rows g))
        (when (aref p r)
          (dotimes (c cols)
            (setf (aref (grid-shown-chars g) r c) (aref (grid-chars g) r c)
                  (aref (grid-shown-fgs g) r c) (aref (grid-fgs g) r c)
                  (aref (grid-shown-bgs g) r c) (aref (grid-bgs g) r c)
                  (aref (grid-shown-bolds g) r c) (aref (grid-bolds g) r c)))
          (setf (aref p r) nil (aref (grid-dirty g) r) t (grid-changed g) t)))
      (unless (and (eql (grid-shown-x g) (grid-cursor-x g)) (eql (grid-shown-y g) (grid-cursor-y g)))
        (setf (grid-shown-x g) (grid-cursor-x g) (grid-shown-y g) (grid-cursor-y g)
              (grid-changed g) t)))))

(defvar *grid* (make-grid 80 24) "The grid Lem draws into.")

(defun grid-cell (g row col)
  "The cell at ROW, COL of the last whole screen: (values CHAR FG BG BOLD)."
  (values (aref (grid-shown-chars g) row col) (aref (grid-shown-fgs g) row col)
          (aref (grid-shown-bgs g) row col) (aref (grid-shown-bolds g) row col)))

(defun grid-cursor (g) (values (grid-shown-x g) (grid-shown-y g)))

(defun grid-changed-p (g) (grid-changed g))

(defun %take-dirty (g)
  (let ((rows nil) (d (grid-dirty g)))
    (dotimes (r (length d))
      (when (aref d r) (push r rows) (setf (aref d r) nil)))
    (setf (grid-changed g) nil)
    (nreverse rows)))

(defun grid-take-dirty (g)
  "The rows changed since the last call, as a list, and clear the marks."
  (bt2:with-lock-held ((grid-lock g)) (%take-dirty g)))

(defun grid-call-with-dirty (g fn)
  "FN on the rows changed since the last take (marks cleared), under the lock: its GRID-CELL
   and GRID-CURSOR calls all read one screen, never a publish half way through."
  (bt2:with-lock-held ((grid-lock g)) (funcall fn (%take-dirty g))))

(defun %put (g row col string fg bg bold)
  (when (and (<= 0 row) (< row (grid-rows g)))
    (let ((cols (grid-cols g)))
      (loop for ch across string
            for c from col
            when (and (<= 0 c) (< c cols))
              do (setf (aref (grid-chars g) row c) ch
                       (aref (grid-fgs g) row c) fg
                       (aref (grid-bgs g) row c) bg
                       (aref (grid-bolds g) row c) bold))
      (setf (aref (grid-pending g) row) t))))

(defun %fill (g row col end fg bg)
  (when (< col end)
    (%put g row col (make-string (- end col) :initial-element #\Space) fg bg nil)))

;;; ---- colours ----------------------------------------------------------------------------
(defun %rgb (color default)
  "COLOR (a Lem colour, a name or #rrggbb string, or NIL) as #xRRGGBB."
  (let ((c (cond ((null color) nil)
                 ((typep color 'lem/common/color:color) color)
                 ((stringp color) (lem:parse-color color))
                 (t nil))))
    (if c
        (logior (ash (lem:color-red c) 16) (ash (lem:color-green c) 8) (lem:color-blue c))
        default)))

(defvar *foreground* nil)
(defvar *background* nil)
(defun %fg () (or *foreground* *default-foreground*))
(defun %bg () (or *background* *default-background*))

(defun %attribute-colors (attribute)
  "ATTRIBUTE (an attribute, its name, or NIL) as (values FG BG BOLD)."
  (let* ((cursorp (or (eq attribute 'lem:cursor)
                      (and attribute (not (symbolp attribute))
                           (lem-core::attribute-value attribute :cursor))))
         (a (lem:ensure-attribute attribute nil))
         (window-bg lem-if:*background-color-of-drawing-window*)
         (fg (%rgb (and a (lem:attribute-foreground a)) (%fg)))
         (bg (%rgb (or (and a (lem:attribute-background a)) window-bg) (%bg))))
    (when (or cursorp (and a (lem:attribute-reverse a)))
      (rotatef fg bg))
    (values fg bg (and a (lem:attribute-bold a) t))))

;;; ---- views ------------------------------------------------------------------------------
(defstruct view x y width height modeline type border border-shape)

(defclass glass (lem:implementation) ()
  (:default-initargs :name :glass :redraw-after-modifying-floating-window t))

(defmethod lem-if:display-width ((i glass)) (grid-cols *grid*))
(defmethod lem-if:display-height ((i glass)) (grid-rows *grid*))
(defmethod lem-if:get-background-color ((i glass))
  (let ((c (%bg))) (lem:make-color (ldb (byte 8 16) c) (ldb (byte 8 8) c) (ldb (byte 8 0) c))))
(defmethod lem-if:get-foreground-color ((i glass))
  (let ((c (%fg))) (lem:make-color (ldb (byte 8 16) c) (ldb (byte 8 8) c) (ldb (byte 8 0) c))))
(defmethod lem-if:update-foreground ((i glass) color-name)
  (setf *foreground* (%rgb color-name nil)))
(defmethod lem-if:update-background ((i glass) color-name)
  (setf *background* (%rgb color-name nil)))
(defmethod lem-if:update-cursor-shape ((i glass) cursor-type)
  (declare (ignore cursor-type)) nil)
(defmethod lem-if:get-char-width ((i glass)) 1)
(defmethod lem-if:get-char-height ((i glass)) 1)

(defmethod lem-if:make-view ((i glass) window x y width height use-modeline)
  (make-view :x x :y y :width width :height height :modeline use-modeline
             :type (cond ((or (lem:floating-window-p window) (lem:attached-window-p window)) :floating)
                         ((lem:header-window-p window) :header)
                         (t :tile))
             :border (let ((b (lem:window-border window))) (and b (< 0 b) b))
             :border-shape (and (lem:floating-window-p window)
                                (lem:floating-window-border-shape window))))
(defmethod lem-if:delete-view ((i glass) view) (declare (ignore view)) nil)
(defmethod lem-if:clear ((i glass) view)
  (bt2:with-lock-held ((grid-lock *grid*))
    (dotimes (r (+ (view-height view) (if (view-modeline view) 1 0)))
      (%fill *grid* (+ (view-y view) r) (view-x view) (+ (view-x view) (view-width view))
             (%fg) (%bg)))))
(defmethod lem-if:set-view-size ((i glass) view width height)
  (setf (view-width view) width (view-height view) height))
(defmethod lem-if:set-view-pos ((i glass) view x y)
  (setf (view-x view) x (view-y view) y))
(defmethod lem-if:view-width ((i glass) view) (view-width view))
(defmethod lem-if:view-height ((i glass) view) (view-height view))

(defmethod lem-if:object-width ((i glass) object)
  (typecase object
    (lem-core::eol-cursor-object 0)
    (lem-core::extend-to-eol-object 0)
    (lem-core::image-object 0)
    (lem-core::text-object (lem-core:string-width (lem-core::text-object-string object)))
    (t 0)))
(defmethod lem-if:object-height ((i glass) object) (declare (ignore object)) 1)

(defun %draw-object (view object x y)
  "Draw OBJECT at view column X, view row Y (the modeline is row HEIGHT)."
  (let ((row (+ (view-y view) y))
        (col (+ (view-x view) x))
        (end (+ (view-x view) (view-width view))))
    (typecase object
      (lem-core::eol-cursor-object
       (when (lem-core::eol-cursor-object-true-cursor-p object)
         (setf (grid-cursor-x *grid*) col (grid-cursor-y *grid*) row))
       (let ((c (%rgb (lem-core::eol-cursor-object-color object) (%fg))))
         (when (< col end) (%put *grid* row col " " (%bg) c nil))))
      (lem-core::extend-to-eol-object
       (%fill *grid* row col end (%fg)
              (%rgb (lem-core::extend-to-eol-object-color object) (%bg))))
      (lem-core::line-end-object
       (multiple-value-bind (fg bg bold) (%attribute-colors (lem-core::text-object-attribute object))
         (%put *grid* row (+ col (lem-core::line-end-object-offset object))
               (lem-core::text-object-string object) fg bg bold)))
      (lem-core::text-object
       (let ((attribute (lem-core::text-object-attribute object)))
         (when (and attribute (lem:cursor-attribute-p attribute))
           (setf (grid-cursor-x *grid*) col (grid-cursor-y *grid*) row))
         (multiple-value-bind (fg bg bold) (%attribute-colors attribute)
           (let ((s (lem-core::text-object-string object)))
             (%put *grid* row col (subseq s 0 (max 0 (min (length s) (- end col)))) fg bg bold)))))
      (t nil))))

(defmethod lem-if:render-line ((i glass) view x y objects height)
  (declare (ignore height))
  (bt2:with-lock-held ((grid-lock *grid*))
    (let ((row (+ (view-y view) y)))
      (%fill *grid* row (+ (view-x view) x) (+ (view-x view) (view-width view))
             (%fg) (%rgb lem-if:*background-color-of-drawing-window* (%bg))))
    (dolist (o objects)
      (%draw-object view o x y)
      (incf x (lem-if:object-width i o)))))

(defmethod lem-if:render-line-on-modeline ((i glass) view left-objects right-objects
                                          default-attribute height)
  (declare (ignore height))
  (bt2:with-lock-held ((grid-lock *grid*))
    (let ((y (view-height view)))
      (multiple-value-bind (fg bg) (%attribute-colors default-attribute)
        (%fill *grid* (+ (view-y view) y) (view-x view) (+ (view-x view) (view-width view)) fg bg))
      (let ((x 0))
        (dolist (o left-objects) (%draw-object view o x y) (incf x (lem-if:object-width i o))))
      (let ((x (view-width view)))
        (dolist (o right-objects)
          (decf x (lem-if:object-width i o))
          (%draw-object view o x y))))))

(defmethod lem-if:clear-to-end-of-window ((i glass) view y)
  (bt2:with-lock-held ((grid-lock *grid*))
    (loop for r from y below (view-height view)
          do (%fill *grid* (+ (view-y view) r) (view-x view) (+ (view-x view) (view-width view))
                    (%fg) (%bg)))))

(defmethod lem-if:update-display ((i glass)) (grid-publish *grid*))
;;; Borders, as Lem's ncurses frontend draws them: a box around a floating window (its BORDER
;;; cells outside the view), a rule left of a tile that does not start at column 0, and one
;;; under a tile with no modeline.
(defun %border-colors ()
  (values (%rgb "#888888" (%fg)) (%bg)))

(defun %draw-border (view)
  (let* ((b (view-border view))
         (shape (view-border-shape view))
         (x0 (- (view-x view) b)) (y0 (- (view-y view) b))
         (x1 (+ (view-x view) (view-width view) (1- b)))
         (y1 (+ (view-y view) (view-height view) (if (view-modeline view) 1 0) (1- b))))
    (multiple-value-bind (fg bg) (%border-colors)
      (flet ((at (r c ch) (%put *grid* r c (string ch) fg bg nil)))
        (if (eq shape :left-border)
            (loop for r from (view-y view) to (1- (+ (view-y view) (view-height view)))
                  do (at r x0 #\BOX_DRAWINGS_LIGHT_VERTICAL))
            (progn
              (loop for c from (1+ x0) below x1
                    do (at y0 c #\BOX_DRAWINGS_LIGHT_HORIZONTAL)
                       (at y1 c #\BOX_DRAWINGS_LIGHT_HORIZONTAL))
              (loop for r from (1+ y0) below y1
                    do (at r x0 #\BOX_DRAWINGS_LIGHT_VERTICAL)
                       (at r x1 #\BOX_DRAWINGS_LIGHT_VERTICAL))
              (if (eq shape :drop-curtain)
                  (progn (at y0 x0 #\BOX_DRAWINGS_LIGHT_VERTICAL_AND_RIGHT)
                         (at y0 x1 #\BOX_DRAWINGS_LIGHT_VERTICAL_AND_LEFT))
                  (progn (at y0 x0 #\BOX_DRAWINGS_LIGHT_DOWN_AND_RIGHT)
                         (at y0 x1 #\BOX_DRAWINGS_LIGHT_DOWN_AND_LEFT)))
              (at y1 x0 #\BOX_DRAWINGS_LIGHT_UP_AND_RIGHT)
              (at y1 x1 #\BOX_DRAWINGS_LIGHT_UP_AND_LEFT)))))))

(defmethod lem-if:redraw-view-after ((i glass) view)
  (bt2:with-lock-held ((grid-lock *grid*))
    (when (view-border view) (%draw-border view))
    (when (eq (view-type view) :tile)
      (multiple-value-bind (fg bg) (%border-colors)
        (when (< 0 (view-x view))
          (loop for r from (max 0 (1- (view-y view)))
                  to (+ (view-y view) (view-height view))
                do (%put *grid* r (1- (view-x view))
                         (string #\BOX_DRAWINGS_LIGHT_VERTICAL) fg bg nil)))
        (when (and (not (view-modeline view))
                   (< (+ (view-y view) (view-height view)) (grid-rows *grid*)))
          (%put *grid* (+ (view-y view) (view-height view)) (max 0 (1- (view-x view)))
                (make-string (+ (view-width view) 2)
                             :initial-element #\BOX_DRAWINGS_LIGHT_HORIZONTAL)
                fg bg nil))))))

(defvar *clipboard* "")
(defmethod lem-if:clipboard-paste ((i glass)) *clipboard*)
(defmethod lem-if:clipboard-copy ((i glass) text) (setf *clipboard* text))

;;; ---- running ----------------------------------------------------------------------------
(defvar *editor-thread* nil)

(defmethod lem-if:invoke ((i glass) function)
  "Start the editor thread and return: the caller's loop (the desk) keeps running and
   feeds keys with SEND-KEY."
  (setf *editor-thread* (funcall function nil (lambda (report) (declare (ignore report))
                                                (setf *editor-thread* nil))))
  *editor-thread*)

(defun running-p () (and *editor-thread* (bt2:thread-alive-p *editor-thread*)))

(defun start (&key (cols 80) (rows 24) args)
  "Start Lem on a fresh COLS x ROWS grid, unless it is already running."
  (unless (running-p)
    (setf *grid* (make-grid cols rows))
    (lem-core::invoke-frontend
     (lambda (&optional initialize finalize)
       (lem-core::run-editor-thread initialize (lem-core::parse-args args) finalize))
     :implementation (make-instance 'glass)))
  *grid*)

(defun send-key (sym &key ctrl meta shift super)
  "Give Lem the key SYM (\"a\", \"Return\", \"Up\" ...).  C-] aborts, as in Lem's frontends."
  (let ((key (lem:make-key :ctrl ctrl :meta meta :shift shift :super super :sym sym)))
    (if (lem:match-key key :ctrl t :sym "]")
        (lem:send-abort-event *editor-thread* nil)
        (lem:send-event key))))

(defun resize (cols rows)
  "A new grid of COLS x ROWS; Lem redraws into it."
  (unless (and (= cols (grid-cols *grid*)) (= rows (grid-rows *grid*)))
    (setf *grid* (make-grid cols rows))
    (when (running-p)
      (lem:send-event (lambda () (lem:update-on-display-resized))))))
