;;;; glass-apps -- other people's programs on glass: the glue that makes each one a window.
;;;;
;;;; One system per program, so loading one never pulls in another's dependencies.  The
;;;; program itself is not here and is not changed: each system depends on it as it is.
;;;;
;;;;   glass-apps/lem-grid   Lem's display protocol (lem-if) on a character grid.  No glass
;;;;                         dependency, so it runs headless (the tests use it).
;;;;   glass-apps/lem        Lem as the desk's Editor window, on the grid.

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

(defsystem "glass-apps/test"
  :description "glass-apps' tests: each program's glue, where the program is there to load."
  :license "MIT"
  :components ((:module "test" :components ((:file "suite"))))
  :perform (test-op (o c) (uiop:symbol-call :glass-apps-test :run)))
