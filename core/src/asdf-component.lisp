(defpackage :treep/asdf
  (:use :cl)
  (:export #:source-file))

(in-package :treep/asdf)

;; Only the component declaration is needed while parsing TREEP's DEFSYSTEM.
;; Reading and installation are supplied by the runtime before these actions run.
(defclass source-file (asdf:source-file) ()
  (:default-initargs :type "treep")
  (:documentation "Treep source installed using its active languages and their annotations."))

(defmethod asdf:perform ((operation asdf:compile-op) (component source-file))
  (declare (ignore operation))
  (uiop:symbol-call :treep :load-source-file component))

(defmethod asdf:perform ((operation asdf:load-op) (component source-file))
  (declare (ignore operation))
  (uiop:symbol-call :treep :load-source-file component))
