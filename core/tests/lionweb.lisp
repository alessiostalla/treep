(defpackage #:treep/lionweb/tests
  (:use #:cl #:try)
  (:export #:run))
(in-package #:treep/lionweb/tests)

(deftest test-conversion ()
  (let* ((language (treep:read-form
                    (make-string-input-stream
                     "(define-language name:\"example\" concepts:[(concept name:\"item\" features:[(attribute name:\"title\") (containment name:\"children\" multiplicity:(multiplicity min:0)) (reference name:\"link\")])])")))
         (definition (treep:lookup-concept "item" language))
         (class (treep::ensure-concept-implementation definition))
         (root (make-instance class))
         (child (make-instance class))
         (outside (make-instance class))
         (outside-child (make-instance class))
         (conversion (treep/lionweb:make-conversion))
         (lion-language (treep/lionweb:convert-language conversion language)))
    (treep:set-feature root "title" "root")
    (treep:set-feature root "children" (list child))
    (treep:set-feature root "link" (treep::ref :target outside))
    (treep:set-feature outside "children" (list outside-child))
    (treep:set-feature outside "link" root)
    (is (= 1 (length (lionweb/m3:language-elements lion-language))))
    (let* ((concept (first (lionweb/m3:language-elements lion-language)))
           (chunk (treep/lionweb:convert-instances conversion root))
           (serialized-root (lionweb:instance-by-id chunk
                                                   (treep/lionweb:converted-id conversion root)))
           (serialized-outside (lionweb:instance-by-id
                                chunk (treep/lionweb:converted-id conversion outside)))
           (serialized-outside-child (lionweb:instance-by-id
                                      chunk (treep/lionweb:converted-id conversion outside-child))))
      (is (= 3 (length (lionweb/m3:classifier-features concept))))
      (is (= 4 (length (lionweb:serialization-chunk-instances chunk))))
      (is (string= "root" (lionweb:property-value serialized-root "treep-example-item-title")))
      (is (equal (lionweb:children-ids serialized-root)
                 (list (treep/lionweb:converted-id conversion child))))
      (is (equal (lionweb:serialized-classifier-instance-parent serialized-outside-child)
                 (treep/lionweb:converted-id conversion outside)))
      (is (equal (lionweb:serialized-reference-entry-reference
                  (first (lionweb:reference-values serialized-outside "treep-example-item-link")))
                 (treep/lionweb:converted-id conversion root)))
      (is (lionweb:validation-success-p (lionweb:validate-chunk chunk)))
      (is (stringp (lionweb:write-json-chunk chunk))))))

(deftest test-inheritance ()
  (let* ((language (treep:read-form
                    (make-string-input-stream
                     "(define-language name:\"derived\" concepts:[(concept name:\"base\" features:[(attribute name:\"text\")]) (concept name:\"special\" superconcepts:[(ref path:~base)])])")))
         (conversion (treep/lionweb:make-conversion))
         (converted (treep/lionweb:convert-language conversion language))
         (base (lionweb/m3:require-element converted "base"))
         (special (lionweb/m3:require-element converted "special")))
    (is (eq base (lionweb/m3:concept-extends special)))
    (is (= 1 (length (lionweb/m3:all-properties special))))))

(defun run ()
  (let ((result (try '(test-conversion test-inheritance test-booleans) :debug nil :print 'unexpected)))
    (unless (passedp result)
      (error "Treep LionWeb tests failed: ~A" result))
    result))

(deftest test-booleans ()
  (is (equal "false" (treep/lionweb::%wire-value 'treep:f "Boolean")))
  (is (equal "true" (treep/lionweb::%wire-value t "Boolean")))
  (is (null (treep/lionweb::%wire-value nil "Boolean"))))
