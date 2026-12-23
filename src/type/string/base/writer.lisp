(in-package #:binstruct)

(declaim (ftype (function (emitter-output simple-base-string &optional non-negative-fixnum)) emit-simple-base-string))
(defun emit-simple-base-string (output string &optional (length (length string)))
  (loop :initially (assert (= (length string) length))
        :for i :of-type non-negative-fixnum :below length
        :do (emitter-output-byte output (char-code (aref string i)))))

(defmethod expand-writer-type-expr ((name (eql 'simple-base-string)) &rest args)
  (destructuring-bind (&optional (length '*)) args
    (once-only (*value*)
      (case length
        (* `(progn (emit-simple-base-string ,*output* ,*value*) (emitter-output-byte ,*output* 0)))
        (t `(emit-simple-base-string ,*output* ,*value* ,length))))))

(defmethod expand-writer-type-expr ((name (eql 'base-char)) &rest args)
  (declare (ignore args))
  `(emitter-output-byte ,*output* (char-code ,*value*)))

(defmethod expand-writer-type-expr ((name (eql 'string-right-trim)) &rest args)
  (destructuring-bind (type &optional (char-bag ''(#\Nul))) (reverse args)
    (with-gensyms (reference)
      (let ((,reference ,(type-default-value type)))))))
