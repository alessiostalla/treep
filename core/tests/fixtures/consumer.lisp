(in-package :treep/tests/asdf-fixture)

;; This must work while compiling this file, and when loading its cached FASL
;; in an image where the Treep definitions have not previously been installed.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (assert (find-class '|node| nil))
  (assert (treep:find-language "asdf-fixture")))

(defclass consumer (|node|) ())
