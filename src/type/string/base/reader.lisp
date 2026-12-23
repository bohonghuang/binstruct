(in-package #:binstruct)

(defparser base-char ()
  (for ((code (unsigned-byte 8)))
    (declare (type (unsigned-byte 8) code))
    (code-char code)))

(defparser simple-base-string/fixed-length (size)
  (for ((list (rep (base-char) size size)))
    (declare (type list list))
    (coerce list 'simple-base-string)))

(defparser positive-byte ()
  (satisfies (lambda (byte) (not (eql byte #x00)))))

(defparser simple-base-string/null-terminated ()
  (for ((list (prog1 (rep (positive-byte)) (eql #x00))))
    (declare (type list list))
    (map 'simple-base-string #'code-char list)))

(defmethod parsonic::expand-expr ((op (eql 'simple-base-string)) &rest args)
  (destructuring-bind (&optional (length '*)) args
    (parsonic::expand
     (case length
       (* `(simple-base-string/null-terminated))
       (t `(simple-base-string/fixed-length ,length))))))

(defmethod lisp-type-expr ((name (eql 'simple-base-string)) &rest args)
  (declare (ignore args))
  'simple-base-string)

(defmethod parsonic::expand-expr ((op (eql 'string-right-trim)) &rest args)
  (destructuring-bind (type &optional (char-bag ''(#\Nul))) (reverse args)
    (with-gensyms (string)
      `(for ((,string ,type))
         (string-right-trim ,char-bag ,string)))))

(defmethod lisp-type-expr ((name (eql 'string-right-trim)) &rest args)
  (lisp-type (lastcar args)))
