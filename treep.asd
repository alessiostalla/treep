(defsystem "treep"
  :version "0.1.0"
  :author "Alessio Stalla"
  :license "AGPL"
  :defsystem-depends-on ("treep-asdf")
  :depends-on ("treep-asdf" "closer-mop" "clutter" "doplus" "fset" "trivial-gray-streams")
  :serial t
  :components ((:module "core/src"
                :serial t
                :components
                ((:file "packages")
		 (:file "concepts")
		 (:file "forms")
		 (:file "annotations")
		 (:file "io")
		 (:file "load")
		 (:file "install")
		 (:file "migrate")
		 (:file "transform")
		 (:file "eval")
		 (:file "asdf")))
               ("treep/asdf:source-file" "languages/tree-operations"
                :package "TREEP" :into-language "treep")
               (:file "core/src/tree-operations"))
  :description "Treep is a Tree Processing language, or a Language Workbench Core for CLOS"
  :in-order-to ((test-op (test-op "treep/tests"))))

(defsystem "treep/tests"
  :author "Alessio Stalla"
  :license "AGPL"
  :depends-on ("treep" "try")
  :components ((:module "core/tests"
                :components
                ((:file "packages")
		 (:file "io")
		 (:file "annotations")
		 (:file "install")
		 (:file "asdf")
		 (:file "tree-operations")
		 (:file "migrate")
		 (:file "suite"))))
  :description "Test system for treep"
  :perform (test-op (op c) (symbol-call :treep/tests :run)))

(defsystem "treep/lionweb"
  :depends-on ("treep" "lionweb-common-lisp")
  :components ((:file "core/src/lionweb"))
  :description "Optional Treep to LionWeb conversion"
  :in-order-to ((test-op (test-op "treep/lionweb/tests"))))

(defsystem "treep/lionweb/tests"
  :depends-on ("treep/lionweb" "try")
  :components ((:file "core/tests/lionweb"))
  :perform (test-op (op c)
             (declare (ignore op c))
             (symbol-call :treep/lionweb/tests :run)))

(defsystem "treep/server"
  :version "0.1.0"
  :author "Alessio Stalla"
  :license "AGPL"
  :depends-on ("treep" "ningle" "cl-json")
  :components ((:module "server/src"
                :components
                ((:file "server"))))
  :description "HTTP access to the running Treep image")
