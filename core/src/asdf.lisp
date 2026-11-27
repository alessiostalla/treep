(in-package :treep)

(defun load-source-file (component)
  ;; Resolve the package before reading or installing anything. Package creation
  ;; belongs in a preceding Lisp component, just as it does for IN-PACKAGE.
  (let* ((package-name (treep/asdf:source-file-package component))
         (package (when package-name
                    (or (find-package package-name)
                        (error "No package named ~S for Treep source ~A"
                               package-name (asdf:component-pathname component)))))
         (language-name (treep/asdf:source-file-into-language component))
         (language (when language-name
                     (or (find-language language-name)
                         (error "No language named ~S for Treep source ~A"
                                language-name (asdf:component-pathname component)))))
         (forms (load (namestring (asdf:component-pathname component))
                      (or language *language*))))
    (dolist (form forms)
      ;; LANGUAGE selects the reader language; it is not a system root.
      (unless (typep form 'reference-language)
        (install form :into (or language *system*))
        (when package
          (install-into-package form package))))))
