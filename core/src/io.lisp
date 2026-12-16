(in-package :treep)

(define-condition premature-end-of-form (error) ())
(define-condition unexpected-character (error)
  ((character :initarg :character)))
(define-condition not-a-name (error)
  ((starting-with :initarg :starting-with)))

(defun is-space-character (ch)
  (or (char= ch #\Space) (char= ch #\Tab) (char= ch #\Linefeed) (char= ch #\Return)))

(defclass source-position-tracking-input-stream (trivial-gray-streams:fundamental-character-input-stream)
  ((underlying-stream :initarg :stream :reader underlying-stream-of)
   (line :initform 1 :accessor stream-line)
   (column :initform 0 :accessor stream-column)))

(defmethod trivial-gray-streams:stream-read-char ((stream source-position-tracking-input-stream))
  (let ((char (read-char (underlying-stream-of stream) nil :eof)))
    (unless (eq char :eof)
      (if (char= char #\Newline)
          (progn
            (incf (stream-line stream))
            (setf (stream-column stream) 0))
          (incf (stream-column stream))))
    char))

(defmethod trivial-gray-streams:stream-unread-char ((stream source-position-tracking-input-stream) char)
  (unread-char char (underlying-stream-of stream))
  ;; Note: Precise unread column tracking requires a small stack/history
  (if (char= char #\Newline)
      (decf (stream-line stream))
      (decf (stream-column stream))))

(defmethod trivial-gray-streams:stream-read-line ((stream source-position-tracking-input-stream))
  (multiple-value-bind (string eof?)
      (trivial-gray-streams:stream-read-line (underlying-stream-of stream))
    (unless eof? (incf (stream-line stream)))
    (setf (stream-column stream) 0)
    (values string eof?)))

(defun read-form (stream &optional (language *language*))
  (let* ((source-info
	  (when (typep stream 'source-position-tracking-input-stream)
	    (make-instance 'source-information
			   :start-line (stream-line stream)
			   :start-column (1- (stream-column stream)))))
	 (form (read-form-without-source-info stream language)))
    (when (and source-info (typep form 'form) (not (find-if (lambda (a) (typep a 'source-information)) (form-annotations form))))
      (setf (slot-value source-info 'end-line) (stream-line stream))
      (setf (slot-value source-info 'end-column) (stream-column stream))
      (add-annotation! source-info form))
    (values form source-info)))
    
(defun read-form-without-source-info (stream language)
  (let ((ch (peek-char t stream)))
    (cond
      ((char= ch #\()
       (read-proper-form stream language))
      ((char= ch #\@)
       (read-char stream)
       (let ((annotation (read-form stream language))
	     (annotated (read-form stream language)))
	 (add-annotation! annotation annotated)
	 annotated))
      ((char= ch #\~)
	 (read-path stream))
      ((or (digit-char-p ch) (char= ch #\+) (char= ch #\-) (char= ch #\.))
       (let* ((*read-eval* nil)
              (*readtable* (copy-readtable)))
         ;; A collection's closing bracket must terminate the number token.
         ;; By default, ] is a constituent character in Lisp, so <digits>] would be read as a symbol.
         (set-syntax-from-char #\] #\))
         (let ((num (cl:read stream)))
           (if (numberp num)
               num
               (error "Not a number: ~S" num)))))
      ((char= ch #\#)
       (read-special-literal stream))
      ((char= ch #\")
       (let* ((*read-eval* nil)
	      (str (cl:read stream)))
	 (if (stringp str)
	     str
	     (error "Not a string: ~S" str))))
      (t (error 'unexpected-character :character ch)))))

(defun read-proper-form (stream language)
  (let ((ch (read-char stream t)))
    (unless (char= ch #\()
      (error 'unexpected-character :character ch)))
  (let* ((name (read-name stream))
	 ;; Core syntax remains readable when selecting an independent language.
         (concept (or (lookup-concept name language)
                      (when (null (cdr name)) (lookup-concept name *treep*)))))
    (if concept
	(let ((concept-class (ensure-concept-implementation concept)))
	  (if concept-class
	      (let ((form (make-instance concept-class)))
		(fill-form form stream language)
		form)
	      (error "Concept ~S is not implemented" concept)))
	(error "Unknown concept ~S in ~S" name language))))

(defun read-special-literal (stream)
  (read-char stream) ; consume the # prefix
  (let ((ch (peek-char nil stream)))
    (cond
      ((or (char= ch #\t) (char= ch #\T))
       (read-char stream)
       t)
      ((or (char= ch #\f) (char= ch #\F))
       (read-char stream)
       'f)
      (t (error "Not a boolean: ~A" ch)))))

(defun read-list (stream language element-reader)
  (peek-char t stream)
  (let ((ch (read-char stream t)))
    (unless (char= ch #\[)
      (error 'unexpected-character :character ch)))
  (let ((result nil))
    (do+ read-list-loop
      (if (char= (peek-char t stream) #\])
		  (progn
		    (read-char stream)
		    (return-from read-list-loop (nreverse result)))
		  (push (funcall element-reader stream language) result)))))

(defun fill-form (form stream language)
  (do+ fill-form-loop
     (let ((ch (peek-char t stream)))
       (if (char= ch #\))
	   (progn
	     (read-char stream)
	     (return-from fill-form-loop))
	   (let* ((name (read-name stream))
		  (feature (resolve-feature name form)))
	     (unless feature
	       (error "Unknown feature ~S in ~S" name form))
	     (set-feature form name
                  (flet ((read-value (stream language)
                           (multiple-value-bind (value source-info) (read-form stream language)
                             (when (and (or (reference? feature) (containment? feature)) (path-p value))
                               (setf value (ref :path value))
                               (when source-info
                                 (setf (slot-value source-info 'end-line) (stream-line stream)
                                       (slot-value source-info 'end-column) (stream-column stream))
                                 (add-annotation! source-info value)))
                             value)))
                    (let ((mult (feature-multiplicity feature)))
                      (if (or (null mult) (equal mult 1) (equal (cdr mult) 1))
                          (read-value stream language)
                          (read-list stream language #'read-value)))))))))
  (form-filled form))

(defgeneric form-filled (form)
  (:documentation "Hook method called after reading a form, to give it a chance to sanitize, canonicalize, and in general transform its constituents"))

(defmethod form-filled (form)
  (declare (ignore form)))

(defmethod form-filled ((form ref))
  (check-ref-path form))

(defmethod form-filled ((form language))
  (let ((concepts (concepts form)))
    (let ((concepts-map (make-hash-table :test #'equal)))
      (dolist (c concepts)
	(setf (gethash (concept-name c) concepts-map) c))
      (setf (slot-value form 'concepts-map) concepts-map))))

(defun identifier-start-char? (ch)
  (or (alpha-char-p ch) (char= ch #\_) (char= ch #\-) (char= ch #\+) (char= ch #\*)))

(defun identifier-char? (ch)
  (or (identifier-start-char? ch)  (digit-char-p ch)))

(defun read-simple-name (stream)
  (let ((start (peek-char nil stream nil nil)))
    (unless (and start (identifier-start-char? start))
      (error 'not-a-name :starting-with start)))
  (with-output-to-string (out)
    (do+ (doplus::while (let ((ch (peek-char nil stream nil nil)))
                         (and ch (identifier-char? ch))))
      (write-char (read-char stream) out))))

(defun read-name (stream)
  (peek-char t stream)
  (let ((segments nil))
    (do+ read-name-loop
      (push (read-simple-name stream) segments)
      (let ((ch (peek-char nil stream nil nil)))
        (unless (and ch (char= ch #\:))
          (return-from read-name-loop (nreverse segments)))
        (read-char stream)
        (let ((next (peek-char nil stream nil nil)))
          (when (and next (char= next #\:))
            (error "The :: sequence is invalid"))
          (unless (and next (identifier-start-char? next))
            (return-from read-name-loop (nreverse segments))))))))

(defun read-path (stream)
  (read-char stream)
  (let ((path nil))
    (do+ read-path-loop
      (setf path (make-path :name (read-simple-name stream) :parent path))
      (let ((ch (peek-char nil stream nil nil)))
        (unless (and ch (char= ch #\:))
          (return-from read-path-loop path))
        (read-char stream)
        (let ((next (peek-char nil stream nil nil)))
          (unless (and next (identifier-start-char? next))
            (error 'not-a-name :starting-with next)))))))

(defun write-form (form stream &optional (language *language*))
  (typecase form
    (boolean (princ (if (eq form 'f) "#f" "#t") stream))
    (form (write-proper-form form stream language))
    (path
     (write-char #\~ stream)
     (write-path form stream))
    (null nil)
    (t (write form :stream stream))))

(defun feature-transient? (f)
  (or (eq (feature-kind f) :internal)
      (let ((computed (feature-computed f)))
        (and computed (not (eq computed 'treep:f))))))

(defun write-feature-value (value feature stream language)
  (write-form
   (if (and (or (reference? feature) (containment? feature))
            (eq (class-of value) (find-class 'ref))
            (ref-path value)
            (every (lambda (annotation) (typep annotation 'runtime-only-annotation))
                   (form-annotations value)))
       (ref-path value)
       value)
   stream language))

(defun write-proper-form (form stream language)
  (dolist (a (form-annotations form))
    (unless (typep a 'runtime-only-annotation)
      (princ "@" stream)
      (write-form a stream language)
      (terpri stream)))
  (princ "(" stream)
  (let ((concept (concept-of form)))
    (write-concept-name concept stream language)
    (do+
      (for f (in (features concept)))
      (when (or (feature-transient? f)
                (equal (feature-name f) "annotations")
                (let ((slot (resolve-feature f form)))
                  (and slot (not (slot-boundp form (closer-mop:slot-definition-name slot))))))
        (skip))
      (let ((v (get-feature form f)))
	(when v
	  (princ " " stream)
	  (princ (feature-name f) stream)
	  (princ ":" stream)
	  (if (listp v)
	      (let ((first t))
		(princ "[" stream)
		(dolist (v v)
		  (if first
		      (setf first nil)
		      (princ " " stream))
		  (write-feature-value v f stream language))
		(princ "]" stream))
	      (write-feature-value v f stream language))))))
  (princ ")" stream))

(defun write-concept-name (concept stream ref-language)
  (let ((lang (concept-language concept)))
    (when (and lang (not (eq lang ref-language))) ;; TODO only print the language when necessary
      (princ (language-name lang) stream)
      (princ #\: stream)))
  (princ (concept-name concept) stream))

(defun write-path (path stream)
  (when (path-parent path)
    (write-path (path-parent path) stream)
    (write-char #\: stream))
  (let ((name (path-name path)))
    (unless (and (plusp (length name))
                 (identifier-start-char? (char name 0))
                 (every #'identifier-char? name))
      (error "Not a printable path segment: ~S" name))
    (princ name stream)))
      
