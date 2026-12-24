(in-package #:binstruct)

(defparser string-right-trim (parser &optional (char-bag '(#\Nul)))
  (for ((string parser))
    (string-right-trim char-bag string)))

(defmethod lisp-type-expr ((name (eql 'string-right-trim)) &rest args)
  (destructuring-bind (type &optional char-bag) args
    (declare (ignore char-bag))
    (lisp-type type)))
