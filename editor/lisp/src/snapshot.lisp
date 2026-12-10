(in-package #:treep/rich-code)

;; The wire format carries Treep syntax values, not evaluated Lisp objects.
;; In particular, a reference remains a form containing a path, even unresolved.
(defun object (&rest pairs)
  (let ((result (make-hash-table :test #'equal)))
    (loop for (key value) on pairs by #'cddr do (setf (gethash key result) value))
    result))

(defun sequence-json (values) (coerce values 'vector))

(defun persistent-features (class)
  (unless (closer-mop:class-finalized-p class)
    (closer-mop:finalize-inheritance class))
  (let ((seen (make-hash-table :test #'eq))
        (names nil))
    (labels ((visit (current)
               (when (or (gethash current seen) (not (typep current 'treep:concept)))
                 (return-from visit))
               (setf (gethash current seen) t)
               (dolist (parent (closer-mop:class-direct-superclasses current)) (visit parent))
               (let* ((direct (closer-mop:class-direct-slots current))
                      (definition (treep:concept-definition current))
                      ;; Treep definitions are authoritative; Lisp-backed core
                      ;; concepts fall back to their direct slot declaration order.
                      (declared (when definition
                                  (loop for feature in (treep:features definition)
                                        for slot = (find (treep:feature-name feature) direct
                                                         :key #'treep:feature-name :test #'equal)
                                        when slot collect slot))))
                 (dolist (slot (append declared direct))
                   (let ((name (treep:feature-name slot)))
                     (when (and name (not (member name names :test #'equal)))
                       (push name names)))))))
      (visit class))
    (loop for name in (nreverse names)
          for slot = (treep::lookup-feature name class)
          when (and slot (not (treep::feature-transient? slot))) collect slot)))

(defun concept-key (definition)
  (format nil "~A:~A"
          (treep:language-name (or (treep::concept-language definition) treep:*treep*))
          (treep:concept-name definition)))

(defun bounds (feature)
  (let ((multiplicity (treep::feature-multiplicity feature)))
    (typecase multiplicity
      (treep::multiplicity
       (cons (treep::multiplicity-min multiplicity) (treep::multiplicity-max multiplicity)))
      (cons multiplicity)
      (t (cons 1 multiplicity)))))

(defun multiple-p (feature) (not (eql 1 (cdr (bounds feature)))))

(defun value-json (value)
  (typecase value
    (treep::form
     (object "kind" "form" "concept" (concept-key (treep::concept-of value))
             "features"
             (sequence-json
              (loop for slot in (persistent-features (class-of value))
                    for name = (treep:feature-name slot)
                    when (slot-boundp value (closer-mop:slot-definition-name slot))
                      append
                      (let ((item (treep:get-feature value slot)))
                        (when (equal name "annotations")
                          (setf item (remove-if (lambda (annotation)
                                                 (typep annotation 'treep::runtime-only-annotation))
                                               item)))
                        (when (or item (and (multiple-p slot) (not (equal name "annotations"))))
                          (list (object "name" name "value"
                                        (if (and (null item) (multiple-p slot))
                                            (object "kind" "list" "items" #())
                                            (value-json item))))))))))
    (cons (object "kind" "list" "items" (sequence-json (mapcar #'value-json value))))
    (t
     (object "kind" "literal" "source"
             (cond ((null value) (error "NIL denotes absence, not a Treep literal"))
                   ((eq value 'treep:f) "#f")
                   ((eq value t) "#t")
                   ((or (stringp value) (numberp value) (treep:path-p value))
                    (with-output-to-string (out) (treep:write-form value out)))
                   (t (error "Cannot edit runtime value ~S as Treep source" value)))))))

(defun concept-json (definition)
  (let ((class (treep::ensure-concept-implementation definition))
        (label (concept-label-annotation definition))
        (order (concept-editor-annotation definition 'feature-order))
        (syntax (checked-syntax-name (concept-editor-annotation definition 'text-syntax))))
    (when order
      (let ((names (feature-order-names order))
            (available (mapcar #'treep:feature-name (persistent-features class))))
        (unless (and (every #'stringp names)
                     (= (length names) (length (remove-duplicates names :test #'equal)))
                     (every (lambda (name) (member name available :test #'equal)) names))
          (error "Feature order must name distinct existing features of ~A" (treep:concept-name definition)))))
    (object "key" (concept-key definition) "name" (treep:concept-name definition)
            "editor" (when (or label order syntax)
                       (object "label" (when label (block-label-text label))
                               "featureOrder" (when order (sequence-json (feature-order-names order)))
                               "syntax" syntax))
            "features"
            (sequence-json
             (loop for slot in (persistent-features class)
                   for annotation = (checkbox-annotation class (treep:feature-name slot))
                   for syntax = (checked-syntax-name (feature-editor-annotation class (treep:feature-name slot) 'text-syntax))
                   for inline = (feature-editor-annotation class (treep:feature-name slot) 'inline-value)
                   for after = (when inline (inline-value-after inline))
                   do (when (and after
                                 (not (find after (persistent-features class)
                                            :key #'treep:feature-name :test #'equal)))
                        (error "Unknown inline placement target ~A" after))
                   do (when (and inline (not syntax))
                        (error "Inline value requires text syntax: ~A" (treep:feature-name slot)))
                   do (when (and annotation (or (multiple-p slot)
                                                (not (eq (treep::feature-kind slot) :attribute))))
                        (error "Checkbox requires a single attribute: ~A" (treep:feature-name slot)))
                   do (when (and syntax (or annotation (multiple-p slot)
                                           (eq (treep::feature-kind slot) :reference)))
                        (error "Text syntax requires a single attribute or containment: ~A" (treep:feature-name slot)))
                   collect (object "name" (treep:feature-name slot)
                                   "kind" (string-downcase (treep::feature-kind slot))
                                   "min" (or (car (bounds slot)) 0)
                                   "max" (cdr (bounds slot))
                                   "multiple" (multiple-p slot)
                                   "editor" (cond (syntax (object "widget" "text-syntax" "syntax" syntax
                                                                  "inline" (not (null inline)) "after" after))
                                                  (annotation (object "widget" (if (typep annotation 'flag) "flag" "checkbox")
                                                      "command" (when (typep annotation 'flag) (flag-command annotation))
                                                      "label" (or (checkbox-label annotation)
                                                                  (treep:feature-name slot)))))))))))

(defun snapshot (forms languages)
  (object "format" "treep-rich-code-1"
          "concepts" (sequence-json
                      (loop for language in languages append
                            (mapcar #'concept-json (reverse (treep:concepts language)))))
          "forms" (sequence-json (mapcar #'value-json forms))))

(defun contains-text-value-p (value)
  (let ((seen (make-hash-table :test #'eq)))
    (labels ((visit (item)
               (cond ((typep item 'text-value) t)
                     ((listp item) (some #'visit item))
                     ((and (typep item 'treep::form) (not (gethash item seen)))
                      (setf (gethash item seen) t)
                      (some (lambda (slot)
                              (and (slot-boundp item (closer-mop:slot-definition-name slot))
                                   (visit (treep:get-feature item slot))))
                            (persistent-features (class-of item)))))))
      (visit value))))

(defun document-snapshot (source)
  "Read SOURCE without installing or evaluating it and return a JSON-ready snapshot."
  (let* ((default (make-instance 'treep:language :name "document"
                                 :used-languages (list treep:*treep*)))
         (language default)
         (languages (list *editor-language* treep:*treep*))
         (forms nil))
    (with-input-from-string (stream source)
      (loop while (peek-char t stream nil) do
          (let ((form (treep:read-form stream (reading-context language))))
          (when (and (typep form 'treep:language) (contains-text-value-p form))
            (error "Editor text values in a language definition require substitution before language processing. Reopen the rich-document JSON to continue editing; substitution is not implemented yet."))
          (push form forms)
          (typecase form
            (treep:language
             (unless (equal (treep:language-name form) "treep")
               (when (find (treep:language-name form) languages :key #'treep:language-name :test #'equal)
                 (error "Duplicate language ~S" (treep:language-name form)))
               (push form languages)))
            (treep::reference-language
             (let ((selected (or (treep:find-language (treep::language-ref-name form) languages)
                                 (error "Unknown language ~S" (treep::language-ref-name form)))))
               ;; Keep core forms available without mutating the user's language.
               (setf language selected)))))))
    (snapshot (nreverse forms) (reverse languages))))

(defun core-snapshot ()
  "Reflect effective CLOS slots, including bootstrapped core features."
  (let* ((definitions
           (loop for definition in (reverse (treep:concepts treep:*treep*))
                 for class = (treep::ensure-concept-implementation definition)
                 collect
                 (make-instance 'treep:concept-definition
                   :name (treep:concept-name definition)
                   :features
                   (loop for slot in (persistent-features class)
                         for annotation = (checkbox-annotation class (treep:feature-name slot))
                         collect
                         (let ((feature (make-instance
                          (ecase (treep::feature-kind slot)
                            (:attribute 'treep::attribute)
                            (:containment 'treep::containment)
                            (:reference 'treep::reference))
                          :name (treep:feature-name slot)
                          :multiplicity (make-instance 'treep::multiplicity
                                          :min (or (car (bounds slot)) 0)
                                          :max (cdr (bounds slot))))))
                           (when annotation
                             (treep:set-feature feature "annotations"
                                                (list (if (typep annotation 'flag)
                                                          (make-instance 'flag :label (checkbox-label annotation) :command (flag-command annotation))
                                                          (make-instance 'checkbox :label (checkbox-label annotation))))))
                           feature)))))
         (language (make-instance 'treep:language :name "treep")))
    (loop for definition in (reverse (treep:concepts treep:*treep*))
          for reflected in definitions
          for annotation = (concept-label-annotation definition)
          when annotation do
            (treep:set-feature reflected "annotations"
                               (list (make-instance 'block-label :text (block-label-text annotation)))))
    (loop for definition in (reverse (treep:concepts treep:*treep*))
          for reflected in definitions
          for annotation = (concept-editor-annotation definition 'feature-order)
          when annotation do
            (treep:set-feature reflected "annotations"
                               (append (treep:form-annotations reflected)
                                       (list (make-instance 'feature-order :names (feature-order-names annotation))))))
    (loop for definition in (reverse (treep:concepts treep:*treep*))
          for reflected in definitions
          for annotation = (concept-editor-annotation definition 'text-syntax)
          when annotation do
            (treep:set-feature reflected "annotations"
                               (append (treep:form-annotations reflected)
                                       (list (make-instance 'text-syntax :name (text-syntax-name annotation))))))
    (loop for definition in (reverse (treep:concepts treep:*treep*))
          for reflected in definitions
          for class = (treep::ensure-concept-implementation definition) do
            (loop for feature in (treep:features reflected)
                  do (dolist (type '(text-syntax inline-value))
                       (let ((annotation (feature-editor-annotation class (treep:feature-name feature) type)))
                         (when annotation
                           (treep:set-feature feature "annotations"
                                              (append (treep:form-annotations feature)
                                                      (list (if (eq type 'text-syntax)
                                                                (make-instance 'text-syntax :name (text-syntax-name annotation))
                                                                (make-instance 'inline-value :after (inline-value-after annotation)))))))))))
    (treep:set-feature language "concepts" definitions)
    (snapshot (list language) (list treep:*treep* *editor-language*))))
