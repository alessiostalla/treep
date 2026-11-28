;; Invoked by the local development server. Stdout is reserved for JSON.
(require :asdf)
(asdf:initialize-output-translations
 `(:output-translations (t (,(namestring (merge-pathnames "treep-rich-code-cache/" (uiop:temporary-directory)))
                            :implementation)) :ignore-inherited-configuration))
(push (merge-pathnames "../" (uiop:pathname-directory-pathname *load-truename*)) asdf:*central-registry*)
(unless (find-package :ql)
  (load (or (uiop:getenv "TREEP_QUICKLISP_SETUP")
            (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname)))))
(let ((*standard-output* *error-output*))
  (ql:quickload :treep/editor :silent t))
(handler-case
    (json:encode-json
     (if (member "--core" (uiop:command-line-arguments) :test #'equal)
         (treep/rich-code:core-snapshot)
         (treep/rich-code:document-snapshot (uiop:slurp-stream-string *standard-input*)))
     *standard-output*)
  (error (condition)
    (json:encode-json (treep/rich-code::object "error" (princ-to-string condition)) *standard-output*)
    (uiop:quit 1)))
