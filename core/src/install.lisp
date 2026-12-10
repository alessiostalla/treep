(in-package :treep)

(defun install (object &key (into *system*) (allow-redefinition t))
  (if (listp object)
      (dolist (element object)
	(install-element element into allow-redefinition))
      (install-element object into allow-redefinition)))

(defgeneric install-element (object place allow-redefinition))
(defmethod install-element (object place allow-redefinition)
  (declare (ignore allow-redefinition))
  (error "Unsupported: install ~S into ~S" object place))

;; Install into a system

(defmethod install-element ((l language) (s system) allow-redefinition)
  (let ((package (language-lisp-package l))
        (existing (find-language (language-name l) (system-languages s))))
    (when existing
      (if allow-redefinition
	  (setf (system-languages s) (remove existing (system-languages s))) ;; TODO migrate roots?
	  (error "A language named ~S already exists and redefinition is not allowed" (language-name l))))
    (prog1 (push l (system-languages s))
      (when package (install-into-package l package allow-redefinition)))))

(defmethod install-element (e (s system) allow-redefinition)
  (pushnew e (system-roots s))) ;; TODO honor allow-redefinition when forms adhere to an equality protocol

;; Extend an existing language

(defmethod install-element ((c concept-definition) (l language) allow-redefinition)
  (let ((package (language-lisp-package l))
        (existing (gethash (concept-name c) (concepts-map l))))
    (when (and existing (not allow-redefinition))
      (error "A concept named ~S already exists in ~S" (concept-name c) l))
    (when existing
      (setf (slot-value l 'concepts) (remove existing (concepts l))))
    (push c (slot-value l 'concepts))
    (prog1 (setf (gethash (concept-name c) (concepts-map l)) c
                 (form-container c) (make-container :form l :slot (resolve-feature 'concepts l)))
      (when package (install-into-package c package allow-redefinition)))))

;; Install into a Lisp package

(defmethod install-element ((l language) (p package) allow-redefinition)
  (dolist (c (concepts l))
    (install-element c p allow-redefinition)))

(defmethod install-element ((c concept-definition) (p package) allow-redefinition)
  (let ((impl (ensure-concept-implementation c)))
    (install-element impl p allow-redefinition)))

(defmethod install-element ((c concept) (p package) allow-redefinition)
  (let* ((class-name (class-name c))
	 (existing (find-symbol (symbol-name class-name) p)))
    (if (and existing (not (eq existing class-name)))
	(if allow-redefinition
	    (setf (class-name c) existing)
	    (error "A symbol named ~S already exists in ~S" (symbol-name class-name) p))
	(import class-name p))
    (closer-mop:ensure-class-using-class c (class-name c)
					 :metaclass (class-of c)
					 :direct-superclasses (closer-mop:class-direct-superclasses c))))

(defun install-into-package (lang &optional (package *package*) (allow-redefinition t))
  (install lang :into package :allow-redefinition allow-redefinition))
