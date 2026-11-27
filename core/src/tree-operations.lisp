(in-package :treep)

(defun creation-concept (designator)
  (etypecase designator
    (concept designator)
    (concept-definition (ensure-concept-implementation designator))
    ((or string path)
     (let ((definition (lookup-concept designator)))
       (unless definition
         (error "Unknown concept ~S in ~S" designator *language*))
       (ensure-concept-implementation definition)))
    (ref (creation-concept
          (resolve-ref designator
                       (lambda (ref)
                         (or (lookup-concept (ref-path ref))
                             (error "Unknown concept reference ~S" (ref-path ref)))))))))

(defmethod evaluate ((operation |create-node|) environment)
  (make-instance (creation-concept
                  (evaluate (get-feature operation "concept") environment))))

(defmethod evaluate ((operation |get-feature|) environment)
  (let* ((node (evaluate (get-feature operation "node") environment))
         (feature (evaluate (get-feature operation "feature") environment)))
    (get-feature node feature)))

(defun operation-feature (node designator)
  (or (resolve-feature designator node)
      (error "Unknown feature ~S in ~S" designator node)))

(defun collection-feature-p (feature)
  (let ((multiplicity (feature-multiplicity feature)))
    (and (consp multiplicity) (not (eql (cdr multiplicity) 1)))))

(defun check-operation-value (node feature value)
  ;; Validate before changing the tree, including the parent links.
  (when (collection-feature-p feature)
    (unless (listp value)
      (error "Collection ~S requires a list: ~S" (feature-name feature) value))
    (let* ((size (length value))
           (multiplicity (feature-multiplicity feature))
           (min (car multiplicity))
           (max (cdr multiplicity)))
      (unless (and (>= size min) (or (null max) (<= size max)))
        (error "Value ~S does not satisfy multiplicity ~S of ~S"
               value multiplicity (feature-name feature)))))
  (when (containment? feature)
    (let ((children (if (collection-feature-p feature) value (when value (list value)))))
      (unless (= (length children) (length (remove-duplicates children :test #'eq)))
        (error "A containment cannot contain the same node twice"))
      (dolist (child children)
        (unless (typep child 'form)
          (error "A containment value must be a node: ~S" child))
        (let ((owner (form-container child)))
          (when (and owner
                     (not (and (eq (container-form owner) node)
                               (eq (container-slot owner) feature))))
            (error "Node ~S is already contained; remove it before inserting it elsewhere" child)))
        (loop for ancestor = node then (let ((owner (form-container ancestor)))
                                        (when owner (container-form owner)))
              while ancestor
              when (eq child ancestor)
                do (error "Containment would create a cycle"))))))

(defun set-operation-feature (node feature value)
  (check-operation-value node feature value)
  (set-feature node feature value))

(defmethod evaluate ((operation |set-feature|) environment)
  (let* ((node (evaluate (get-feature operation "node") environment))
         (feature (operation-feature node (evaluate (get-feature operation "feature") environment)))
         (value (evaluate (get-feature operation "value") environment)))
    (set-operation-feature node feature value)))

(defun evaluate-collection-operation (operation environment addp)
  (let* ((node (evaluate (get-feature operation "node") environment))
         (feature (operation-feature node (evaluate (get-feature operation "feature") environment)))
         (value (evaluate (get-feature operation "value") environment))
         (slot (closer-mop:slot-definition-name feature)))
    (unless (collection-feature-p feature)
      (error "Feature ~S is not a collection" (feature-name feature)))
    (let ((elements (when (slot-boundp node slot) (get-feature node feature))))
      (unless (listp elements)
        (error "Collection ~S is not represented by a list" (feature-name feature)))
      (set-operation-feature node feature
                             (if addp
                                 (append elements (list value))
                                 (remove value elements :test #'eql :count 1))))))

(defmethod evaluate ((operation |add-element|) environment)
  (evaluate-collection-operation operation environment t))

(defmethod evaluate ((operation |remove-element|) environment)
  (evaluate-collection-operation operation environment nil))
