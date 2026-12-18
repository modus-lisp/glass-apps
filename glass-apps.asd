;;;; glass-apps -- other people's programs on glass: the glue that makes each one a window.
;;;;
;;;; One system per program, so loading one never pulls in another's dependencies.  The
;;;; program itself is not here and is not changed: each system depends on it as it is.
;;;;
;;;;   glass-apps/lem-grid   Lem's display protocol (lem-if) on a character grid.  No glass
;;;;                         dependency, so it runs headless (the tests use it).
;;;;   glass-apps/lem        Lem as the desk's Editor window, on the grid.
;;;;   glass-apps/lem-lisp   Lem's Lisp mode, talking to this image through micros (Lem's
;;;;                         swank) on the modus-swank backend.

(defsystem "glass-apps"
  :description "Glue that puts other people's programs on glass as windows; see the sub-systems."
  :license "MIT"
  :in-order-to ((test-op (test-op "glass-apps/test"))))

(defsystem "glass-apps/lem-grid"
  :description "A Lem frontend on a character grid that a glass window paints."
  :license "MIT"
  :depends-on ("lem/core" "bordeaux-threads")
  :components ((:module "lem" :components ((:file "grid") (:file "main-thread")))))

(defsystem "glass-apps/lem"
  :description "Lem as the Editor window of the glass desk."
  :license "MIT"
  :depends-on ("glass-apps/lem-grid" "glass-term")
  :components ((:module "lem" :components ((:file "desk")))))

;;; What lem-lisp-mode needs that Modus cannot load: async-process (a C library, for
;;; lem-process) and dexador (cl+ssl, for one Quickdocs command).  Their stand-ins are a
;;; system of ours, which glass-apps/lem-lisp loads first; the names lem-lisp-mode asks for
;;; are defined here only on Modus, so a workspace's real ones are untouched everywhere else.
(defsystem "glass-apps/lem-lisp-stand-ins"
  :description "async-process and dexador as far as lem-lisp-mode uses them, for Modus."
  :license "MIT"
  :components ((:module "lem/shims" :components ((:file "async-process") (:file "dexador")))))

#+modus
(defsystem "async-process" :depends-on ("glass-apps/lem-lisp-stand-ins"))

#+modus
(defsystem "dexador" :depends-on ("glass-apps/lem-lisp-stand-ins"))

(defsystem "glass-apps/lem-lisp"
  :description "Lem's Lisp mode on Modus: micros with the modus-swank backend, then lem-lisp-mode."
  :license "MIT"
  ;; the backend before micros reads it, the stand-ins before lem-lisp-mode asks for them
  :depends-on (#+modus "modus-swank/micros" #+modus "glass-apps/lem-lisp-stand-ins" "lem-lisp-mode"))

(defsystem "glass-apps/test"
  :description "glass-apps' tests: each program's glue, where the program is there to load."
  :license "MIT"
  :components ((:module "test" :components ((:file "suite"))))
  :perform (test-op (o c) (uiop:symbol-call :glass-apps-test :run)))
