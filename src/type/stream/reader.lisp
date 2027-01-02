(in-package #:binstruct)

(defmethod lisp-type-expr ((name (eql 'stream)) &rest args)
  (declare (ignore args))
  'stream)

(defmethod expand-reader-type-expr ((name (eql 'stream)) &rest args)
  (finish-reader-partial-byte)
  (destructuring-bind (type) args
    (destructuring-ecase type
      ((simple-array element-type (size))
       (destructuring-ecase element-type
         ((unsigned-byte width)
          (assert (= width 8))))
       (if (eq size '*)
           '(stream)
           `(stream (skip ,size)))))))
