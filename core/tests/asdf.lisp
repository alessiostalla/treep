(in-package :treep/tests)

(deftest test-asdf ()
  (let* ((treep:*system* (make-instance 'treep::system
                                      :languages (list treep:*treep*)))
         (component (make-instance 'treep:source-file :name "language"
                                  :parent (asdf:find-system "treep")
                                  :pathname (asdf:system-relative-pathname
                                             "treep" "core/tests/fixtures/language.treep"))))
    (is (string= "treep" (pathname-type (asdf:component-pathname component))))
    ;; Omitting :PACKAGE still registers definitions in the active system.
    (treep::load-source-file component)
    (is (not (null (find-language "asdf-fixture"))))
    (is (null (treep::system-roots treep:*system*)))
    ;; An invalid package must fail before installing any definitions.
    (let ((treep:*system* (make-instance 'treep::system)))
      (signals (error)
        (treep::load-source-file
                      (make-instance 'treep:source-file :name "language"
                                     :parent (asdf:find-system "treep")
                                     :pathname (asdf:component-pathname component)
                                     :package "TREEP/TESTS/NO-SUCH-PACKAGE")))
      (is (null (known-languages))))
    ;; A real ASDF plan verifies ordering against a subsequent Lisp component.
    ;; Reset only the fixture so repeated runs reload it into the fresh Treep
    ;; system, without :FORCE options that conflict with an enclosing TEST-OP.
    (asdf:clear-system "treep-asdf-fixture")
    (asdf:load-asd (asdf:system-relative-pathname
                    "treep" "core/tests/fixtures/treep-asdf-fixture.asd"))
    (asdf:compile-system "treep-asdf-fixture")
    (asdf:load-system "treep-asdf-fixture")
    (let* ((symbol (find-symbol "node" "TREEP/TESTS/ASDF-FIXTURE"))
           (class (find-class symbol))
           (node (make-instance class)))
      (is (not (null (find-language "asdf-fixture"))))
      (is (eq class (treep::ensure-concept-implementation
                     (lookup-concept "node" (find-language "asdf-fixture")))))
      (set-feature node "value" "installed")
      (is (string= "installed" (get-feature node "value"))))))
