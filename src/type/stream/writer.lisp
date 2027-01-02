(in-package #:binstruct)

(defmethod expand-writer-type-expr ((name (eql 'stream)) &rest args)
  (declare (ignore args))
  `(progn
     ,(finish-writer-partial-byte)
     (copy-stream ,*value* (emitter-output-stream ,*output*) :element-type '(unsigned-byte 8))))
