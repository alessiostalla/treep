(defpackage #:treep/rich-code/tests
  (:use #:cl #:try)
  (:export #:run))
(in-package #:treep/rich-code/tests)

(deftest test-rich-code ()
  (let* ((snapshot (treep/rich-code:document-snapshot
                    "(binding name:\"x\" value:(ref path:~missing)) (constant value:#f) (constant value:#t)"))
         (forms (gethash "forms" snapshot))
         (concepts (gethash "concepts" snapshot)))
    (is (= 3 (length forms)))
    (is (find "treep:set-feature" concepts :key (lambda (c) (gethash "key" c)) :test #'equal))
    (is (stringp (json:encode-json-to-string snapshot))))
  (let* ((snapshot (treep/rich-code:core-snapshot))
         (concepts (gethash "concepts" snapshot))
         (definition (find "treep:concept" concepts :key (lambda (c) (gethash "key" c)) :test #'equal)))
    (is (find "features" (gethash "features" definition)
              :key (lambda (f) (gethash "name" f)) :test #'equal)))
  ;; Explicit false leaves the slot bound, distinct from a missing constant value.
  (let ((false (treep:read-form (make-string-input-stream "(constant value:#f)")))
        (true (treep:read-form (make-string-input-stream "(constant value:#t)"))))
    (is (eq 'treep:f (treep:get-feature false "value")))
    (is (eq t (treep:get-feature true "value"))))
  (signals (error) (treep/rich-code:document-snapshot "(unknown-concept)")))

(deftest test-editor-annotations ()
  (is (null (treep:lookup-concept "checkbox" treep:*treep*)))
  (is (treep:lookup-concept "checkbox" treep/rich-code:*editor-language*))
  (let* ((snapshot (treep/rich-code:document-snapshot
                    "(define-language name:\"demo\" concepts:[(concept name:\"base\" features:[@(editor:checkbox label:\"Enabled\") (attribute name:\"enabled\")]) (concept name:\"child\" superconcepts:[(ref path:~base)])])"))
         (child (find "demo:child" (gethash "concepts" snapshot)
                      :key (lambda (c) (gethash "key" c)) :test #'equal))
         (feature (find "enabled" (gethash "features" child)
                        :key (lambda (f) (gethash "name" f)) :test #'equal)))
    (is (equal "checkbox" (gethash "widget" (gethash "editor" feature))))
    (is (equal "Enabled" (gethash "label" (gethash "editor" feature))))))

(deftest test-text-values ()
  (is (null (treep:lookup-concept "text-value" treep:*treep*)))
  (is (treep:lookup-concept "text-value" treep/rich-code:*editor-language*))
  (let* ((snapshot (treep/rich-code:document-snapshot
                    "(editor:text-value syntax:\"multiplicity\" text:\" not valid yet \" original:(multiplicity min:0 max:1))"))
         (value (aref (gethash "forms" snapshot) 0))
         (text (find "text" (gethash "features" value)
                     :key (lambda (feature) (gethash "name" feature)) :test #'equal)))
    (is (equal "editor:text-value" (gethash "concept" value)))
    ;; Reading an editor node preserves text; it does not process or substitute it.
    (is (equal "\" not valid yet \"" (gethash "source" (gethash "value" text))))))

(defun run ()
  (let ((result (try '(test-rich-code test-editor-annotations test-text-values) :debug nil :print 'unexpected)))
    (unless (passedp result) (error "Rich code tests failed: ~A" result))
    result))
