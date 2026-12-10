(in-package :treep)

;; Preserve empty binding/body collections when the syntax omits them.
(defmethod initialize-instance :after ((form |let|) &key)
  (dolist (name '("bindings" "body"))
    (let ((feature (lookup-feature name form)))
      (unless (slot-boundp form (closer-mop:slot-definition-name feature))
        (set-feature form feature nil)))))

(defmethod evaluate ((form |constant|) environment)
  (declare (ignore environment))
  (get-feature form "value"))

(defmethod evaluate ((form |binding|) environment)
  (unless (hash-table-p environment)
    (error "Evaluating a binding requires a hash-table environment"))
  (setf (gethash (get-feature form "name") environment)
        (evaluate (get-feature form "value") environment)))

(defmethod evaluate ((form |let|) environment)
  (unless (or (null environment) (hash-table-p environment))
    (error "Evaluating let requires NIL or a hash-table environment"))
  (let ((names (make-hash-table :test #'equal)))
    (dolist (binding (get-feature form "bindings"))
      (check-type binding |binding|)
      (let ((name (get-feature binding "name")))
        (check-type name string)
        (when (gethash name names) (error "Duplicate let binding ~S" name))
        (setf (gethash name names) t)))
    (let ((values (mapcar (lambda (binding) (evaluate (get-feature binding "value") environment))
                          (get-feature form "bindings")))
          (local (make-hash-table :test #'equal)))
      (when environment
        (maphash (lambda (name value) (setf (gethash name local) value)) environment))
      (loop for binding in (get-feature form "bindings") for value in values
            do (setf (gethash (get-feature binding "name") local) value))
      (let ((result nil))
        (dolist (expression (get-feature form "body") result)
          (setf result (evaluate expression local)))))))
