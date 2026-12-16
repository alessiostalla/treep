(in-package :treep)

(defconcept (reference-language "language") ()
  ((ref :initarg :ref :reader language-ref :feature-name "ref" :kind :reference :type ref))
  (:language *treep*))

(setf (slot-value (concept-definition (find-class 'reference-language)) 'features)
      (list (make-instance 'reference :name "ref")))

(defmethod form-filled ((form reference-language))
  (let ((reference (language-ref form)))
    (check-type reference ref)))

(defclass system ()
  ((languages :accessor system-languages :initform nil :initarg :languages)
   (roots :accessor system-roots :initform nil)))

(defvar *system* (make-instance 'system :languages (list *treep*)) "The active system")

(defun known-languages (&optional (system *system*))
  (system-languages system))

(defun find-language (name &optional (languages (known-languages)))
  (find name languages :key #'language-name :test #'string=))

(define-condition not-a-language (error)
  ((name :initarg :name)
   (candidates :initarg :candidates)))

(defun resolve-language-reference (form &optional (languages (known-languages)))
  ;; Path lookup is per load; caching would retain languages from another system.
  (let ((reference (language-ref form)))
    (check-type reference ref)
    (let* ((parts (when (ref-path reference) (path-components (ref-path reference))))
           (target (or (ref-target reference)
                       (when (= 1 (length parts)) (find-language (first parts) languages)))))
      (unless (typep target 'language)
        (error 'not-a-language :name (or (ref-target reference) parts) :candidates languages))
      target)))

(defun map-source-forms (function stream &optional (language *language*) (languages (known-languages)))
  (typecase stream
    (source-position-tracking-input-stream
     (let ((*language* language))
       (loop while (peek-char t stream nil)
             for form = (read-form stream *language*)
             do (typecase form
                  (reference-language
                   (setf *language*
                         (resolve-language-reference form languages)))
                  (language (push form languages)))
                (funcall function form *language*))))
    (stream
     (map-source-forms function (make-instance 'source-position-tracking-input-stream :stream stream) language languages))
    (string
     (with-open-file (stream stream)
       (map-source-forms function stream language languages)))
    (t (error "Not a stream designator: ~S" stream))))

(defun load (stream &optional (language *language*) (languages (known-languages)))
  (let (forms)
    (map-source-forms (lambda (form language)
                        (declare (ignore language))
                        (push form forms))
                      stream language languages)
    (nreverse forms)))
