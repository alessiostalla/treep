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
  (remove-if (lambda (slot)
               (or (null (treep:feature-name slot))
                   (treep::feature-transient? slot)))
             (closer-mop:class-slots class)))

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
                        (when (or item (not (equal name "annotations")))
                          (list (object "name" name "value"
                                        (if (and (null item) (multiple-p slot))
                                            (object "kind" "list" "items" #())
                                            (value-json item))))))))))
    (cons (object "kind" "list" "items" (sequence-json (mapcar #'value-json value))))
    (t
     (object "kind" "literal" "source"
             (cond ((null value) "#f")
                   ((eq value t) "#t")
                   ((or (stringp value) (numberp value) (treep:path-p value))
                    (with-output-to-string (out) (treep:write-form value out)))
                   (t (error "Cannot edit runtime value ~S as Treep source" value)))))))

(defun concept-json (definition)
  (let ((class (treep::ensure-concept-implementation definition)))
    (object "key" (concept-key definition) "name" (treep:concept-name definition)
            "features"
            (sequence-json
             (loop for slot in (persistent-features class)
                   for annotation = (checkbox-annotation class (treep:feature-name slot))
                   do (when (and annotation (or (multiple-p slot)
                                                (not (eq (treep::feature-kind slot) :attribute))))
                        (error "Checkbox requires a single attribute: ~A" (treep:feature-name slot)))
                   collect (object "name" (treep:feature-name slot)
                                   "kind" (string-downcase (treep::feature-kind slot))
                                   "min" (or (car (bounds slot)) 0)
                                   "max" (cdr (bounds slot))
                                   "multiple" (multiple-p slot)
                                   "editor" (when annotation
                                              (object "widget" "checkbox"
                                                      "label" (or (checkbox-label annotation)
                                                                  (treep:feature-name slot))))))))))

(defun snapshot (forms languages)
  (object "format" "treep-rich-code-1"
          "concepts" (sequence-json
                      (loop for language in languages append
                            (mapcar #'concept-json (reverse (treep:concepts language)))))
          "forms" (sequence-json (mapcar #'value-json forms))))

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
                                                (list (make-instance 'checkbox :label (checkbox-label annotation)))))
                           feature)))))
         (language (make-instance 'treep:language :name "treep")))
    (treep:set-feature language "concepts" definitions)
    (snapshot (list language) (list treep:*treep* *editor-language*))))
