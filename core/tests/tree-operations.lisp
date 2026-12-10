(in-package :treep/tests)

(defun operation (name &rest operands)
  (let ((operation (make-instance
                    (treep::ensure-concept-implementation
                     (lookup-concept name treep:*treep*)))))
    (loop for (name value) on operands by #'cddr
          do (set-feature operation name value))
    operation))

(defun literal (value)
  (operation "constant" "value" value))

(defclass evaluation-probe ()
  ((key :initarg :key :reader probe-key)))

(defmethod evaluate ((probe evaluation-probe) environment)
  (push (probe-key probe) (cdr (assoc :evaluated environment)))
  (cdr (assoc (probe-key probe) environment)))

(defun operation-model ()
  (let ((language (read-form (make-string-input-stream
                             "(define-language name:\"operation-test\" concepts:[
  (concept name:\"node\" features:[
    (attribute name:\"label\")
    (attribute name:\"type\")
    (containment name:\"child\")
    (containment name:\"children\" multiplicity:(multiplicity))
    (reference name:\"links\" multiplicity:(multiplicity))
    (reference name:\"bounded\" multiplicity:(multiplicity min:1 max:2))
  ])
])"))))
    (setf (treep::used-languages language) (list treep:*treep*))
    language))

(defun evaluate-write (node feature value)
  (evaluate (operation "set-feature" "node" (literal node)
                       "feature" feature "value" (literal value)) nil))

(defun evaluate-add (node feature value)
  (evaluate (operation "add-element" "node" (literal node)
                       "feature" feature "value" (literal value)) nil))

(defun evaluate-remove (node feature value)
  (evaluate (operation "remove-element" "node" (literal node)
                       "feature" feature "value" (literal value)) nil))

(deftest test-tree-operations ()
  (test-operation-evaluation)
  (test-operation-collections)
  (test-operation-containments)
  (test-feature-references)
  (test-evaluation-bindings)
  (test-let-blocks)
  (test-complete-tree-example))

(deftest test-operation-evaluation ()
  (let* ((treep:*language* (operation-model))
         (concept (lookup-concept "node"))
         (class (treep::ensure-concept-implementation concept))
         (source (make-instance class)))
    ;; Definitions from both Treep source files belong to the core language.
    (dolist (name '("constant" "binding" "let" "create-node" "get-feature"
                    "set-feature" "add-element" "remove-element"))
      (is (eq treep:*treep* (treep::concept-language (lookup-concept name)))))
    (dolist (designator (list concept class "node" (make-path :name "node")
                              (treep::ref :target concept)
                              (treep::ref :path (make-path :name "node"))))
      (is (eq class (class-of (evaluate (operation "create-node" "concept" (literal designator)) nil)))))
    ;; Creation can compute the concept by reading a feature at runtime.
    (set-feature source "type" concept)
    (is (eq class (class-of
                   (evaluate (operation "create-node" "concept"
                                        (operation "get-feature" "node" (literal source) "feature" "type")) nil))))
    (is (string= "hello" (evaluate-write source "label" "hello")))
    (let* ((child (make-instance class))
           (read-label (operation "get-feature" "node" (literal source) "feature" "label")))
      (evaluate-write source "child" child)
      (is (string= "hello" (evaluate
                            (operation "set-feature" "node" (literal child)
                                       "feature" "label" "value" read-label) nil)))
      ;; Nested reads navigate to a descendant without copying it.
      (is (string= "hello" (evaluate
                            (operation "get-feature" "node"
                                       (operation "get-feature" "node" (literal source) "feature" "child")
                                       "feature" "label") nil))))
    ;; Textual syntax and round-tripping use the Treep-defined concepts.
    (let* ((form (read-form (make-string-input-stream "(create-node concept:~node)")))
           (text (with-output-to-string (stream) (write-form form stream))))
      (is (eq class (class-of (evaluate form nil))))
      (is (eq class (class-of (evaluate (read-form (make-string-input-stream text)) nil)))))
    (signals (error) (evaluate (operation "create-node" "concept" "missing") nil))
    (signals (error) (evaluate (operation "create-node" "concept" 42) nil))
    (signals (error) (evaluate-write source "missing" 42))
    ;; Operands are evaluated once, left to right, with the caller's environment.
    (let ((environment (list (cons :node source) (cons :feature "label")
                             (cons :value "from environment") (cons :evaluated nil))))
      (is (string= "from environment"
                   (evaluate
                    (operation "set-feature"
                               "node" (make-instance 'evaluation-probe :key :node)
                               "feature" (make-instance 'evaluation-probe :key :feature)
                               "value" (make-instance 'evaluation-probe :key :value))
                    environment)))
      (is (equal '(:value :feature :node) (cdr (assoc :evaluated environment)))))
    (is (= 42 (evaluate 42 nil)))
    (is (null (evaluate (literal nil) nil)))))

(deftest test-operation-collections ()
  (let* ((treep:*language* (operation-model))
         (class (treep::ensure-concept-implementation (lookup-concept "node")))
         (node (make-instance class))
         (a (make-instance class))
         (b (make-instance class)))
    ;; An unbound collection starts empty; insertion appends in order.
    (is (equal (list a) (evaluate-add node "links" a)))
    (is (equal (list a b) (evaluate-add node "links" b)))
    (is (null (treep::form-container a)))
    (is (equal (list b) (evaluate-remove node "links" a)))
    (is (equal (list b) (evaluate-remove node "links" a)))
    (evaluate-add node "links" b)
    (is (equal (list b) (evaluate-remove node "links" b)))
    ;; Dynamic feature names are expressions too.
    (is (equal (list b a) (evaluate-add node (literal "links") a)))
    (evaluate-write node "label" "scalar")
    (signals (error) (evaluate-add node "label" a))
    (signals (error) (evaluate-remove node "label" a))
    (is (string= "scalar" (get-feature node "label")))
    (evaluate-add node "bounded" a)
    (evaluate-add node "bounded" b)
    (signals (error) (evaluate-add node "bounded" a))
    (is (equal (list a b) (get-feature node "bounded")))
    (evaluate-remove node "bounded" b)
    (signals (error) (evaluate-remove node "bounded" a))
    (is (equal (list a) (get-feature node "bounded")))
    (signals (error) (evaluate-write node "links" 42))
    (is (equal (list b a) (get-feature node "links")))))

(deftest test-operation-containments ()
  (let* ((treep:*language* (operation-model))
         (class (treep::ensure-concept-implementation (lookup-concept "node")))
         (parent (make-instance class))
         (other (make-instance class))
         (a (make-instance class))
         (b (make-instance class)))
    (evaluate-add parent "children" a)
    (is (eq parent (treep::container-form (treep::form-container a))))
    (signals (error) (evaluate-add parent "children" a))
    (signals (error) (evaluate-add other "children" a))
    (signals (error) (evaluate-write parent "child" a))
    (signals (error) (evaluate-add a "children" parent))
    (signals (error) (evaluate-add parent "children" parent))
    (signals (error) (evaluate-add parent "children" 42))
    (is (equal (list a) (get-feature parent "children")))
    (is (null (evaluate-remove parent "children" a)))
    (is (null (treep::form-container a)))
    (evaluate-add other "children" a)
    (is (eq other (treep::container-form (treep::form-container a))))
    ;; Replacing and clearing containments detaches the previous children.
    (evaluate-write other "children" (list b))
    (is (null (treep::form-container a)))
    (is (eq other (treep::container-form (treep::form-container b))))
    (evaluate-write other "children" nil)
    (is (null (treep::form-container b)))
    (evaluate-write parent "child" a)
    (evaluate-write parent "child" b)
    (is (null (treep::form-container a)))
    (is (eq parent (treep::container-form (treep::form-container b))))
    (evaluate-write parent "child" nil)
    (is (null (treep::form-container b)))))

(deftest test-feature-references ()
  (let* ((treep:*language* (operation-model))
         (concept (lookup-concept "node"))
         (class (treep::ensure-concept-implementation concept))
         (node (make-instance class))
         (reference (read-form (make-string-input-stream "(ref path:~node:label)")))
         (environment (make-hash-table :test #'equal)))
    (is (eq (treep::lookup-feature "label" class) (evaluate reference nil)))
    (is (eq (evaluate reference nil)
            (evaluate (read-form (make-string-input-stream
                                 "(ref path:~operation-test:node:label)")) nil)))
    ;; A node binding does not change the meaning of a concept-feature path.
    (setf (gethash "node" environment) node)
    (is (eq (evaluate reference nil) (evaluate reference environment)))
    (is (string= "copied" (evaluate-write node reference "copied")))
    (is (string= "copied" (evaluate (operation "get-feature" "node" (literal node)
                                              "feature" reference) environment)))
    (let* ((text (with-output-to-string (stream) (write-form reference stream)))
           (roundtrip (read-form (make-string-input-stream text))))
      (is (eq (evaluate reference nil) (evaluate roundtrip nil))))
    (is (null (treep::ref-target reference)))
    ;; Inherited features are resolved through the concept's effective slots.
    (let ((derived (read-form (make-string-input-stream
                              "(concept name:\"derived\" superconcepts:[(ref path:~node)])"))))
      (install derived :into treep:*language*)
      (let* ((instance (make-instance (treep::ensure-concept-implementation derived)))
             (inherited (read-form (make-string-input-stream "(ref path:~derived:label)"))))
        (is (string= "inherited" (evaluate-write instance inherited "inherited")))
        (is (string= "inherited" (get-feature instance "label")))))
    (is (eq (lookup-concept '("treep" "binding"))
            (evaluate (read-form (make-string-input-stream "(ref path:~treep:binding)")) nil)))
    (dolist (text '("(ref path:~node:missing)"
                    "(ref path:~operation-test:node:missing)"
                    "(ref path:~operation-test:missing:label)"
                    "(ref path:~operation-test:node:label:extra)"))
      (signals (error) (evaluate (read-form (make-string-input-stream text)) nil)))))

(deftest test-evaluation-bindings ()
  (let* ((environment (make-hash-table :test #'equal))
         (binding (operation "binding" "name" "value" "value" (literal nil)))
         (reference (treep::ref :path (make-path :name "value"))))
    (is (null (evaluate binding environment)))
    (is (nth-value 1 (gethash "value" environment)))
    (is (null (evaluate reference environment)))
    (setf (gethash "value" environment) 42)
    (is (= 42 (evaluate reference environment)))
    (is (= 7 (evaluate (treep::ref :target 7) environment)))
    (signals (error) (evaluate reference (make-hash-table :test #'equal)))
    (signals (error) (evaluate binding nil))))

(deftest test-let-blocks ()
  (let ((environment (make-hash-table :test #'equal)))
    (setf (gethash "x" environment) 10
          (gethash "nil-value" environment) nil)
    (flet ((run (source) (evaluate (read-form (make-string-input-stream source)) environment)))
      ;; Initializers see the outer bindings, not their siblings.
      (is (= 10 (run "(let bindings:[(binding name:\"x\" value:20) (binding name:\"y\" value:(ref path:~x))] body:[(ref path:~y)])")))
      (is (= 20 (run "(let bindings:[(binding name:\"x\" value:20)] body:[(ref path:~x)])")))
      (is (= 10 (gethash "x" environment)))
      (is (not (nth-value 1 (gethash "y" environment))))
      (signals (error) (run "(let bindings:[(binding name:\"new-name\" value:1) (binding name:\"y\" value:(ref path:~new-name))])"))
      (is (not (nth-value 1 (gethash "new-name" environment))))
      ;; Nested scopes inherit values, may shadow them, and do not leak changes.
      (is (= 20 (run "(let bindings:[(binding name:\"x\" value:20)] body:[(let bindings:[(binding name:\"x\" value:30)] body:[(ref path:~x)]) (ref path:~x)])")))
      (is (= 30 (run "(let bindings:[(binding name:\"x\" value:20)] body:[(let bindings:[(binding name:\"y\" value:(ref path:~x))] body:[(ref path:~y) 30])])")))
      (is (null (run "(let bindings:[(binding name:\"x\" value:(ref path:~nil-value))] body:[(ref path:~x)])")))
      (is (null (run "(let)")))
      (is (= 2 (run "(let body:[1 2])")))
      ;; A binding expression in the body modifies only the local environment.
      (is (= 40 (run "(let body:[(binding name:\"x\" value:40) (ref path:~x)])")))
      (is (= 10 (gethash "x" environment)))
      (signals (error) (run "(let body:[(binding name:\"x\" value:99) (ref path:~missing)])"))
      (is (= 10 (gethash "x" environment)))
      (signals (error) (run "(let bindings:[1])"))
      (signals (error) (run "(let bindings:[(binding name:\"x\" value:(binding name:\"leaked\" value:1)) (binding name:\"x\" value:2)])"))
      (is (not (nth-value 1 (gethash "leaked" environment)))))
    (is (= 42 (evaluate (read-form (make-string-input-stream
                                   "(let bindings:[(binding name:\"answer\" value:42)] body:[(ref path:~answer)])")) nil)))
    (signals (error) (evaluate (make-instance 'treep::|let|) '(invalid-environment)))
    ;; Initializers run left to right, and their outer side effects are visible.
    (let ((form (read-form (make-string-input-stream
                           "(let bindings:[(binding name:\"a\" value:(binding name:\"effect\" value:1)) (binding name:\"b\" value:(binding name:\"effect\" value:2))] body:[(ref path:~effect)])"))))
      (is (= 2 (evaluate form environment)))
      (is (= 2 (gethash "effect" environment)))
      (let* ((text (with-output-to-string (stream) (write-form form stream)))
             (copy (read-form (make-string-input-stream text))))
        (is (= 2 (evaluate copy environment)))))))

(deftest test-complete-tree-example ()
  (with-open-file (stream (asdf:system-relative-pathname
                          "treep" "examples/build-tree.treep"))
    (let ((treep:*language* (read-form stream)))
      (setf (treep::used-languages treep:*language*) (list treep:*treep*))
      (let* ((program (treep:load stream treep:*language*))
             (previous-root nil))
        (is (= 1 (length program)))
        (is (typep (first program) 'treep::|let|))
        ;; Reuse the parsed program, but keep every run's bindings local.
        (dotimes (run 2)
          (let* ((environment (make-hash-table :test #'equal))
                 (root (evaluate (first program) environment))
                 (kept (first (get-feature root "children")))
                 (leaf (first (get-feature kept "children"))))
            (is (zerop (hash-table-count environment)))
            (is (string= "original" (get-feature root "label")))
            (is (= 1 (length (get-feature root "children"))))
            (is (= 1 (length (get-feature kept "children"))))
            (is (eq root (treep::container-form (treep::form-container kept))))
            (is (eq kept (treep::container-form (treep::form-container leaf))))
            (is (not (slot-boundp leaf (closer-mop:slot-definition-name
                                      (treep::lookup-feature "children" leaf)))))
            (when previous-root (is (not (eq previous-root root))))
            (setf previous-root root)))))))
