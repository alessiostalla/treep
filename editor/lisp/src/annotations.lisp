(defpackage #:treep/rich-code
  (:use #:cl)
  (:export #:document-snapshot #:core-snapshot #:checkbox #:*editor-language*))
(in-package #:treep/rich-code)

;; Presentation concepts belong to this optional module, never to TREEP:*TREEP*.
(defvar *editor-language*
  (make-instance 'treep:language :name "editor" :used-languages (list treep:*treep*)))

(treep::defconcept checkbox (treep::annotation)
  ((label :initarg :label :initform nil :reader checkbox-label
          :feature-name "label" :kind :attribute))
  (:language *editor-language*))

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

(defun checkbox-annotation (class feature-name)
  "Look up the nearest declaration, following effective feature inheritance."
  (dolist (parent (closer-mop:class-precedence-list class))
    (when (typep parent 'treep:concept)
      (let* ((definition (treep:concept-definition parent))
             (overlay (and definition
                           (eq (treep::concept-language definition) treep:*treep*)
                           (find (treep:concept-name definition) *core-editor-definitions*
                                 :key #'treep:concept-name :test #'equal)))
             (feature (or (and definition (find feature-name (treep:features definition)
                                               :key #'treep:feature-name :test #'equal))
                          (and overlay (find feature-name (treep:features overlay)
                                             :key #'treep:feature-name :test #'equal)))))
        (when feature
          (let ((annotations (remove-if-not (lambda (a) (typep a 'checkbox))
                                            (treep:form-annotations feature))))
            (when (rest annotations)
              (error "Duplicate checkbox annotation on ~A" feature-name))
            (return (first annotations))))))))
