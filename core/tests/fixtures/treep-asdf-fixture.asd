(asdf:defsystem "treep-asdf-fixture"
  :defsystem-depends-on ("treep")
  :depends-on ("treep")
  :serial t
  :components ((:file "package")
               ("treep:source-file" "language")
               (:file "consumer")))
