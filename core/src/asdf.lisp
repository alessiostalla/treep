(in-package :treep)

(defun load-source-file (component)
  (map-source-forms
   (lambda (form language)
     (typecase form
       (reference-language nil)
       (concept-definition (install form :into language))
       (t (install form))))
   (namestring (asdf:component-pathname component))))
