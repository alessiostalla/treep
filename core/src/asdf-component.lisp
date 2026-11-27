(defpackage :treep/asdf
  (:use :cl)
  (:export #:source-file #:source-file-package #:source-file-into-language))

(in-package :treep/asdf)

;; Only the component declaration is needed while parsing TREEP's DEFSYSTEM.
;; Reading and installation are supplied by the runtime before these actions run.
(defclass source-file (asdf:source-file)
  ((package :initarg :package :initform nil :reader source-file-package)
   (into-language :initarg :into-language :initform nil :reader source-file-into-language))
  (:default-initargs :type "treep")
  (:documentation "A Treep source file, optionally installed into a package or language."))

(defmethod asdf:perform ((operation asdf:compile-op) (component source-file))
  (declare (ignore operation))
  (uiop:symbol-call :treep :load-source-file component))

(defmethod asdf:perform ((operation asdf:load-op) (component source-file))
  (declare (ignore operation))
  (uiop:symbol-call :treep :load-source-file component))
