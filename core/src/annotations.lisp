(in-package :treep)

(defconcept annotation () ()
  (:language *treep*))

(defconcept runtime-only-annotation (annotation) ()
  (:language *treep*))

(defconcept source-information (runtime-only-annotation)
  ((file :initarg :file :reader source-file :initform nil :feature-name "file" :kind :attribute)
   (start-line :initarg :start-line :reader source-start-line :initform nil :feature-name "start-line" :kind :attribute)
   (start-column :initarg :start-column :reader source-start-column :initform nil :feature-name "start-column" :kind :attribute)
   (end-line :initarg :end-line :reader source-end-line :initform nil :feature-name "end-line" :kind :attribute)
   (end-column :initarg :end-column :reader source-end-column :initform nil :feature-name "end-column" :kind :attribute))
  (:language *treep*))

(defconcept documentation (annotation)
  ((text :initarg :text :reader documentation-text :initform nil :feature-name "text" :kind :attribute))
  (:language *treep*))

(defun add-annotation! (annotation form)
  (setf (form-container annotation)
	(make-container :form form :slot (make-container :form form :slot (resolve-feature 'annotations form))))
  (push annotation (form-annotations form))
  annotation)


(defconcept lisp-package (annotation)
  ((name :initarg :name :reader lisp-package-name :feature-name "name" :kind :attribute :type string))
  (:language *treep*))

(setf (slot-value (concept-definition (find-class 'lisp-package)) 'features)
      (list (make-instance 'attribute :name "name")))

(defun language-lisp-package (language)
  (let ((annotations (remove-if-not (lambda (annotation) (typep annotation 'lisp-package))
                                    (form-annotations language))))
    (when (rest annotations)
      (error "Multiple Lisp packages declared for language ~S" (language-name language)))
    (when annotations
      (let ((name (lisp-package-name (first annotations))))
        (or (find-package name)
            (error "No Lisp package named ~S for language ~S" name (language-name language)))))))

(add-annotation! (make-instance 'lisp-package :name "TREEP") *treep*)
