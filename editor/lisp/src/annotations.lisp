(defpackage #:treep/rich-code
  (:use #:cl)
  (:export #:document-snapshot #:core-snapshot #:checkbox #:block-label #:feature-order
           #:text-syntax #:text-value #:inline-value #:flag #:*editor-language*))
(in-package #:treep/rich-code)

;; Presentation concepts belong to this optional module, never to TREEP:*TREEP*.
(defvar *editor-language*
  (make-instance 'treep:language :name "editor" :used-languages (list treep:*treep*)))

(treep::defconcept checkbox (treep::annotation)
  ((label :initarg :label :initform nil :reader checkbox-label
          :feature-name "label" :kind :attribute))
  (:language *editor-language*))

(treep::defconcept flag (checkbox)
  ((command :initarg :command :initform nil :reader flag-command :feature-name "command" :kind :attribute))
  (:language *editor-language*))

(treep::defconcept block-label (treep::annotation)
  ((text :initarg :text :reader block-label-text :feature-name "text" :kind :attribute :type string))
  (:language *editor-language*))

(treep::defconcept feature-order (treep::annotation)
  ((names :initarg :names :initform nil :reader feature-order-names
          :feature-name "names" :kind :attribute :multiplicity (0)))
  (:language *editor-language*))

(treep::defconcept text-syntax (treep::annotation)
  ((name :initarg :name :reader text-syntax-name :feature-name "name" :kind :attribute :type string))
  (:language *editor-language*))

(treep::defconcept inline-value (treep::annotation)
  ((after :initarg :after :initform nil :reader inline-value-after :feature-name "after" :kind :attribute))
  (:language *editor-language*))

;; Raw editor text is data. A future processing pass can replace this node;
;; defining it here does not add any Treep evaluation or substitution rule.
(treep::defconcept text-value ()
  ((syntax :initarg :syntax :reader text-value-syntax :feature-name "syntax" :kind :attribute :type string)
   (text :initarg :text :reader text-value-text :feature-name "text" :kind :attribute :type string)
   (target :initarg :target :initform nil :feature-name "target" :kind :attribute)
   (original :initarg :original :initform nil :feature-name "original" :kind :containment))
  (:language *editor-language*))

(defun checked-syntax-name (annotation)
  (when annotation
    (let ((name (text-syntax-name annotation)))
      (unless (equal name "multiplicity") (error "Unknown editor text syntax ~S" name))
      name)))

(defun reading-context (language)
  (make-instance 'treep:language :name (treep:language-name language)
                 :used-languages (remove-duplicates
                                  (list language treep:*treep* *editor-language*))))

;; Additional editor descriptions of bootstrapped core definitions. They do not
;; mutate the core definitions, whose feature lists are sometimes incomplete.
(defparameter *core-editor-definitions*
  (with-open-file (stream (asdf:component-pathname
                          (asdf:find-component "treep/editor" "core-editor.treep")))
    (loop while (peek-char t stream nil)
          collect (treep:read-form stream (reading-context treep:*treep*)))))

(defun core-editor-definition (definition)
  (when (and definition (eq (treep::concept-language definition) treep:*treep*))
    (find (treep:concept-name definition) *core-editor-definitions*
          :key #'treep:concept-name :test #'equal)))

(defun concept-editor-annotation (definition type)
  (let ((annotations
          (remove-if-not (lambda (annotation) (typep annotation type))
                         (append (treep:form-annotations definition)
                                 (let ((overlay (core-editor-definition definition)))
                                   (when overlay (treep:form-annotations overlay)))))))
    (when (rest annotations) (error "Duplicate ~A annotation on ~A" type (treep:concept-name definition)))
    (first annotations)))

(defun concept-label-annotation (definition)
  (let ((annotation (concept-editor-annotation definition 'block-label)))
    (when annotation
      (unless (and (stringp (block-label-text annotation))
                   (plusp (length (block-label-text annotation))))
        (error "An editor block label must be a nonempty string")))
    annotation))

(defun feature-editor-annotation (class feature-name type)
  "Look up the nearest declaration, following effective feature inheritance."
  (dolist (parent (closer-mop:class-precedence-list class))
    (when (typep parent 'treep:concept)
      (let* ((definition (treep:concept-definition parent))
             (overlay (core-editor-definition definition))
             (feature (or (and definition (find feature-name (treep:features definition)
                                               :key #'treep:feature-name :test #'equal))
                          (and overlay (find feature-name (treep:features overlay)
                                             :key #'treep:feature-name :test #'equal)))))
        (when feature
          (let ((annotations (remove-if-not (lambda (a) (typep a type))
                                            (treep:form-annotations feature))))
            (when (rest annotations)
              (error "Duplicate ~A annotation on ~A" type feature-name))
            (return (first annotations))))))))

(defun checkbox-annotation (class feature-name)
  (feature-editor-annotation class feature-name 'checkbox))
