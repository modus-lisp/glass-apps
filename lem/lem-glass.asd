;;;; lem-glass -- Lem's display protocol (lem-if) on a character grid, for glass.
;;;; The grid half has no glass dependency, so it runs headless; the desk window that
;;;; paints the grid and feeds keys is lem-glass/desk.
(defsystem "lem-glass"
  :description "A Lem frontend on a character grid that a glass window paints."
  :license "MIT"
  :depends-on ("lem/core" "bordeaux-threads")
  :components ((:file "grid") (:file "main-thread")))

(defsystem "lem-glass/desk"
  :description "Lem as the Editor window of the glass desk."
  :depends-on ("lem-glass" "glass-term")
  :components ((:file "desk")))
