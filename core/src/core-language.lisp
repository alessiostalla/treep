(in-package :treep)

(defconcept constant ()
  ((value :initarg :value :accessor constant-value :feature-name "value" :kind :attribute))
  (:language *treep*))

(defconcept binding (named)
  ((value :initarg :value :accessor binding-value :feature-name "value" :kind :containment))
  (:language *treep*))

(defconcept (let-block "let") ()
  ((bindings :initarg :bindings :reader let-bindings :initform nil
             :feature-name "bindings" :kind :containment :multiplicity (0))
   (body :initarg :body :reader let-body :initform nil
         :feature-name "body" :kind :containment :multiplicity (0)))
  (:language *treep*))

(setf (slot-value (concept-definition (find-class 'constant)) 'features)
      (list (make-instance 'attribute :name "value"))
      (slot-value (concept-definition (find-class 'binding)) 'features)
      (list (make-instance 'attribute :name "name")
            (make-instance 'containment :name "value"))
      (slot-value (concept-definition (find-class 'let-block)) 'features)
      (list (make-instance 'containment :name "bindings" :multiplicity (make-instance 'multiplicity))
            (make-instance 'containment :name "body" :multiplicity (make-instance 'multiplicity))))

(defmethod evaluate ((form constant) environment)
  (declare (ignore environment))
  (constant-value form))

(defmethod evaluate ((form binding) environment)
  (unless (hash-table-p environment)
    (error "Evaluating a binding requires a hash-table environment"))
  (setf (gethash (name-of form) environment)
        (evaluate (binding-value form) environment)))

(defmethod evaluate ((form let-block) environment)
  (unless (or (null environment) (hash-table-p environment))
    (error "Evaluating let requires NIL or a hash-table environment"))
  (let ((names (make-hash-table :test #'equal)))
    (dolist (binding (let-bindings form))
      (check-type binding binding)
      (let ((name (name-of binding)))
        (check-type name string)
        (when (gethash name names) (error "Duplicate let binding ~S" name))
        (setf (gethash name names) t)))
    (let ((values (mapcar (lambda (binding) (evaluate (binding-value binding) environment))
                          (let-bindings form)))
          (local (make-hash-table :test #'equal)))
      (when environment
        (maphash (lambda (name value) (setf (gethash name local) value)) environment))
      (loop for binding in (let-bindings form) for value in values
            do (setf (gethash (name-of binding) local) value))
      (let ((result nil))
        (dolist (expression (let-body form) result)
          (setf result (evaluate expression local)))))))
