(in-package #:binstruct)

(defclass looped-binary-input-stream (trivial-gray-streams:fundamental-binary-input-stream)
  ((data :type (array (unsigned-byte 8) (*)) :initarg :data)
   (position :type non-negative-fixnum :initform 0)
   (loop-start :type non-negative-fixnum :initarg :loop-start :initform 0)
   (loop-end :type non-negative-fixnum :initarg :loop-end)))

(defmethod trivial-gray-streams::stream-element-type ((stream looped-binary-input-stream))
  '(unsigned-byte 8))

(defmethod trivial-gray-streams:stream-file-position ((stream looped-binary-input-stream))
  (slot-value stream 'position))

(defmethod (setf trivial-gray-streams:stream-file-position) (position (stream looped-binary-input-stream))
  (setf (slot-value stream 'position) position))

(defmethod trivial-gray-streams:stream-read-byte ((stream looped-binary-input-stream))
  (with-slots (data position loop-start loop-end) stream
    (prog1 (aref data (if (< position loop-end)
                          position
                          (+ loop-start (mod (- position loop-start)
                                             (- (min loop-end (length data)) loop-start)))))
      (incf position))))

(defun parser-required-arg-count (parser)
  (loop :with form := (ensure-list parser)
        :for count :from 0 :below (length form)
        :do (ignore-errors
             (macroexpand `(parsonic::parser/compile ,(subseq form 0 (1+ count)) (simple-array (unsigned-byte 8) (*))))
             (return count))
        :finally (assert nil)))

(defmethod expand-writer-type-expr ((name (eql 'string-right-trim)) &rest args)
  (destructuring-bind (type &optional (char-bag ''(#\Nul))) (reverse args)
    (with-gensyms (encode string bytes byte stream)
      `(progn
         ,(finish-writer-partial-byte)
         (let* ((,bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0))
                (,stream (make-instance 'looped-binary-input-stream :data ,bytes)))
           (declare (dynamic-extent ,bytes ,stream))
           (flet ((,encode (,string)
                    ,(expand-writer-type-unit
                      (subseq (ensure-list type) 0 (1+ (parser-required-arg-count type)))
                      :output `(lambda (,byte) (vector-push-extend ,byte ,bytes))
                      :value string)))
             (,encode ,*value*)
             (vector-pop ,bytes)
             (setf (slot-value ,stream 'loop-start) (length ,bytes))
             (,encode (coerce (string (elt ,char-bag 0)) ',(lisp-type type)))
             (vector-pop ,bytes)
             (setf (slot-value ,stream 'loop-end) (length ,bytes))
             (let ((,string (parser-run (parser ,(expand-reader-type-unit type))
                                        (the parsonic::binary-input-stream ,stream))))
               ,(let ((*value* string))
                  (expand-writer-type type)))))))))
