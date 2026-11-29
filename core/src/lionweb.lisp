(defpackage #:treep/lionweb
  (:use #:cl)
  (:export #:make-conversion #:converted-languages #:convert-language
           #:convert-instances #:converted-id))
(in-package #:treep/lionweb)

(defstruct (conversion (:constructor %make-conversion))
  (revision "1")
  (version lionweb/m3:+current-lionweb-version+)
  (languages (make-hash-table :test #'eq))
  (concepts (make-hash-table :test #'eq))
  (ids (make-hash-table :test #'eq))
  (next-id 0))

(defun make-conversion (&key (revision "1")
                             (version lionweb/m3:+current-lionweb-version+))
  "Create a conversion context. Reuse it to retain node IDs across chunks."
  (%make-conversion :revision revision :version version))

(defun %key (&rest parts)
  (let ((text (format nil "~{~A~^-~}" parts)))
    (let ((clean (lionweb:clean-id text)))
      (if (plusp (length clean)) clean "treep"))))

(defun converted-id (conversion form)
  "Return the stable ID assigned to FORM within CONVERSION."
  (or (gethash form (conversion-ids conversion))
      (setf (gethash form (conversion-ids conversion))
            (format nil "treep-node-~D" (incf (conversion-next-id conversion))))))

(defun converted-languages (conversion)
  (loop for language being the hash-values of (conversion-languages conversion)
        collect language))

(defun %class-definition (class)
  (and (typep class 'treep:concept) (treep:concept-definition class)))

(defun %class-language (class)
  (let ((definition (%class-definition class)))
    (if definition
        (or (treep::concept-language definition) treep:*treep*)
        treep:*treep*)))

(defun %class-name (class)
  (let ((definition (%class-definition class)))
    (if definition (treep:concept-name definition)
        (string-downcase (symbol-name (class-name class))))))

(defun %class-for-definition (definition)
  (treep::ensure-concept-implementation definition))

(defun %direct-feature-slots (class)
  (remove-if (lambda (slot)
               (or (null (treep:feature-name slot))
                   (eq (treep::feature-kind slot) :internal)
                   (treep::feature-transient? slot)))
             (closer-mop:class-direct-slots class)))

(defun %multiple-p (multiplicity)
  (let ((maximum (if (typep multiplicity 'treep::multiplicity)
                     (treep::multiplicity-max multiplicity)
                     (if (consp multiplicity) (cdr multiplicity) multiplicity))))
    (not (eql maximum 1))))

(defun %optional-p (multiplicity)
  (let ((minimum (if (typep multiplicity 'treep::multiplicity)
                     (treep::multiplicity-min multiplicity)
                     (if (consp multiplicity) (car multiplicity) 1))))
    (or (null minimum) (zerop minimum))))

(defun %slot-type (slot)
  (let ((type (closer-mop:slot-definition-type slot)))
    (cond ((eq type 'string) "String")
          ((eq type 'integer) "Integer")
          ((member type '(cl:boolean treep:boolean)) "Boolean")
          (t "String"))))

(defun %convert-class (conversion class)
  (or (gethash class (conversion-concepts conversion))
      (let* ((language (%class-language class))
             (target-language (convert-language conversion language))
             (name (%class-name class))
             (key (%key (lionweb/m3:element-key target-language) name))
             (concept (lionweb/m3:make-concept
                       name :language target-language :id key :key key)))
        (setf (gethash class (conversion-concepts conversion)) concept)
        (when (eq class (find-class 'treep::form))
          (lionweb/m3:extend-concept
           concept (lionweb/m3:builtin-element "Node" (conversion-version conversion))))
        (let* ((parents (remove-if-not (lambda (candidate)
                                         (typep candidate 'treep:concept))
                                       (closer-mop:class-direct-superclasses class)))
               (parent (first parents)))
          (when (rest parents)
            (error "LionWeb concepts have one base concept; ~A has ~D Treep parents"
                   name (length parents)))
          (when parent
            (lionweb/m3:extend-concept concept (%convert-class conversion parent))))
        (dolist (slot (%direct-feature-slots class))
          (let* ((name (treep:feature-name slot))
                 (key (%key (lionweb/m3:element-key concept) name))
                 (multiplicity (treep::feature-multiplicity slot))
                 (common (list :owner concept :id key :key key
                               :optional (%optional-p multiplicity))))
            (case (treep::feature-kind slot)
              (:attribute
               (apply #'lionweb/m3:make-property name
                      :type (lionweb/m3:builtin-element (%slot-type slot)
                                                        (conversion-version conversion))
                      common))
              (:containment
               (apply #'lionweb/m3:make-containment name
                      :type (lionweb/m3:builtin-element "Node" (conversion-version conversion))
                      :multiple (%multiple-p multiplicity) common))
              (:reference
               (apply #'lionweb/m3:make-reference name
                      :type (lionweb/m3:builtin-element "Node" (conversion-version conversion))
                      :multiple (%multiple-p multiplicity) common)))))
        concept)))

(defun convert-language (conversion language)
  "Return a LionCore language for a Treep language, including its concepts and dependencies."
  (check-type conversion conversion)
  (check-type language treep:language)
  (or (gethash language (conversion-languages conversion))
      (let* ((key (%key "treep" (treep:language-name language)))
             (result (lionweb/m3:make-language
                      (treep:language-name language) :id key :key key
                      :version (conversion-revision conversion)
                      :lionweb-version (conversion-version conversion))))
        (setf (gethash language (conversion-languages conversion)) result)
        (unless (eq language treep:*treep*)
          (lionweb/m3:add-dependency result (convert-language conversion treep:*treep*)))
        (dolist (dependency (treep::used-languages language))
          (unless (eq dependency language)
            (lionweb/m3:add-dependency result (convert-language conversion dependency))))
        ;; FORM and NAMED are implicit Treep concepts used by ordinary classes.
        (when (eq language treep:*treep*)
          (%convert-class conversion (find-class 'treep::form))
          (%convert-class conversion (find-class 'treep::named)))
        (dolist (definition (reverse (treep:concepts language)))
          (%convert-class conversion (%class-for-definition definition)))
        result)))

(defun %values (value)
  (if (listp value) value (and value (list value))))

(defun %wire-value (value type)
  (cond ((null value) nil)
        ((equal type "Integer")
         (unless (integerp value) (error "Expected an integer, got ~S" value))
         (format nil "~D" value))
        ((equal type "Boolean")
         (cond ((eq value 'treep:f) "false")
               ((eq value t) "true")
               (t (error "Expected a Treep Boolean, got ~S" value))))
        ((stringp value) value)
        ((treep:path-p value)
         (format nil "~{~A~^:~}" (treep::path-components value)))
        (t (princ-to-string value))))

(defun %reference-target (value)
  (if (typep value 'treep::ref)
      (or (treep::ref-target value)
          (error "Unresolved Treep reference ~S cannot be converted" value))
      value))

(defun convert-instances (conversion roots)
  "Convert ROOTS and every contained or referred form to a LionWeb chunk.
Returns the chunk; use CONVERTED-LANGUAGES for its LionCore definitions."
  (check-type conversion conversion)
  (let ((chunk (lionweb:make-serialization-chunk
                :format-version (conversion-version conversion)))
        (seen (make-hash-table :test #'eq)))
    (labels ((visit (form &optional parent)
               (check-type form treep::form)
               (when (gethash form seen)
                 (when parent
                   (let ((old (lionweb:serialized-classifier-instance-parent
                               (gethash form seen))))
                     (if old
                         (unless (equal old parent)
                           (error "Form ~S has inconsistent containment" form))
                         (setf (lionweb:serialized-classifier-instance-parent
                                (gethash form seen)) parent))))
                 (return-from visit (gethash form seen)))
               (let* ((class (class-of form))
                      (concept (%convert-class conversion class))
                      (id (converted-id conversion form))
                      (instance (lionweb:make-serialized-classifier-instance
                                 :id id :parent parent
                                 :classifier (lionweb/m3:meta-pointer-for concept))))
                 (setf (gethash form seen) instance)
                 (lionweb:add-classifier-instance chunk instance)
                 (dolist (feature (lionweb/m3:all-features concept))
                   (let* ((name (lionweb/m3:element-name feature))
                          (slot (treep::lookup-feature name class))
                          (value (and slot (slot-boundp form (closer-mop:slot-definition-name slot))
                                      (treep:get-feature form slot)))
                          (pointer (lionweb/m3:meta-pointer-for feature)))
                     (when value
                       (etypecase feature
                         (lionweb/m3:property
                          (lionweb:set-property-value
                           instance pointer (%wire-value value
                                                         (lionweb/m3:element-name
                                                          (lionweb/m3:feature-type feature)))))
                         (lionweb/m3:containment
                          (dolist (child (%values value))
                            (unless (typep child 'treep::runtime-only-annotation)
                              (lionweb:add-child instance pointer (converted-id conversion child))
                              (visit child id))))
                         (lionweb/m3:reference
                          (dolist (target (%values value))
                            (let ((referred (%reference-target target)))
                              (check-type referred treep::form)
                              (lionweb:add-reference-value instance pointer
                                                           (converted-id conversion referred))
                              (visit referred))))))))
                 instance)))
      (dolist (root (%values roots)) (visit root)))
    chunk))
