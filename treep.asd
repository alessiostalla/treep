(defsystem "treep"
  :version "0.1.0"
  :author "Alessio Stalla"
  :license "AGPL"
  :depends-on ("closer-mop" "clutter" "doplus" "fset" "trivial-gray-streams")
  :components ((:module "core/src"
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
		 (:file "asdf"))))
  :description "Treep is a Language Workbench core for CLOS"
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
