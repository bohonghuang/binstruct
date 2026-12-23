(in-package #:binstruct)

(defmethod parsonic::expand-expr ((op (eql 'string-right-trim)) &rest args)
  (destructuring-bind (type &optional (char-bag ''(#\Nul))) (reverse args)
    (with-gensyms (string)
      (parsonic::expand
       `(for ((,string ,type))
          (string-right-trim ,char-bag ,string))))))

(defmethod lisp-type-expr ((name (eql 'string-right-trim)) &rest args)
  (lisp-type (lastcar args)))
