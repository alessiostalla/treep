(in-package :treep)

(defgeneric evaluate (form environment)
  (:documentation "Evaluates a Treep form to produce a value"))

(defmethod evaluate ((form form) env)
  "Tree nodes with no defined evaluation rule are self-evaluating, in Lisp fashion."
  (declare (ignore env))
  form)

(defmethod evaluate (value environment)
  (declare (ignore environment))
  value)

(defmethod evaluate ((form constant) environment)
  (declare (ignore environment))
  (constant-value form))

(defmethod evaluate ((form binding) environment)
  (unless (hash-table-p environment)
    (error "Evaluating a binding requires a hash-table environment"))
  (setf (gethash (name-of form) environment)
        (evaluate (binding-value form) environment)))

(defun lookup-definition-reference (path)
  (let ((parts (when path (path-components path))))
    (labels ((feature-in (concept name)
               (when concept
                 (let ((class (ensure-concept-implementation concept)))
                   (unless (closer-mop:class-finalized-p class)
                     (closer-mop:finalize-inheritance class))
                   (or (lookup-feature name class)
                       (error "Unknown feature ~S in concept ~S" name (concept-name concept)))))))
      (case (length parts)
        (0 nil)
        (1 (lookup-concept parts))
        (2
         ;; A concept-local feature path, or a language-qualified concept path.
         ;; Three components explicitly qualify a feature with its language.
         (let ((concept (lookup-concept (first parts))))
           (if concept
               (feature-in concept (second parts))
               (lookup-concept parts))))
        (3 (feature-in (lookup-concept (butlast parts)) (car (last parts))))
        (otherwise (error "Not a definition reference path: ~S" path))))))

(defmethod evaluate ((form ref) environment)
  (or (ref-target form)
      (let ((path (ref-path form)))
        ;; Bindings are local to this evaluation. Do not cache their values in
        ;; REF-TARGET: the same program may run again in another environment.
        (when (and (hash-table-p environment) path (null (path-parent path)))
          (multiple-value-bind (value presentp) (gethash (path-name path) environment)
            (when presentp (return-from evaluate value))))
        (or (lookup-definition-reference path)
            (error "Unresolved reference ~S" path)))))

(let ((eval-transform (make-instance 'transform :name "eval"
				     :applicable (lambda (tr n) (declare (ignore tr n)) t)
				     :function (lambda (tr n) (declare (ignore tr)) (evaluate n nil))))) ;; TODO extend the transform protocol to allow passing arguments
  (setf (slot-value eval-transform 'container) (make-container :form *treep*))
  (publish-transform eval-transform))
