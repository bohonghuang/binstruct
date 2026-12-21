(in-package #:binstruct)

(defun lisp-type-default-value (type)
  (destructuring-case (ensure-list type)
    ((or &rest args)
     (loop :for arg :in args
           :do (ignore-errors (return (lisp-type-default-value arg)))
           :finally (error "Cannot determine a default value for type ~S." type)))
    ((t &rest args)
     (eswitch (type :test #'subtypep)
       ('integer 0)
       ('single-float 0s0)
       ('double-float 0d0)
       ('boolean nil)
       ('cons
        (destructuring-bind (car cdr) args
          `(load-time-value (cons ,(lisp-type-default-value car) ,(lisp-type-default-value cdr)))))
       ('base-string
        (make-array
         #1=(let ((dimension (car (ensure-list (lastcar args)))))
              (etypecase dimension
                ((or (eql *) null) 0)
                (non-negative-integer dimension)))
         :element-type 'base-char))
       ('string
        (make-array #1# :element-type 'character))
       ('vector
        (destructuring-bind (element-type (length)) args
          (make-array (case length (* 0) (t length)) :element-type element-type)))
       ('structure-object
        `(load-time-value (allocate-instance ,(find-class type))))))))

(defun type-default-value (type)
  (handler-case (lisp-type-default-value (lisp-type type))
    (error () 'type-default-value)))

(define-condition unknown-type-default-value (error) ())

(defmacro unknown-type-default-value ()
  (error 'unknown-type-default-value))

(define-symbol-macro type-default-value (unknown-type-default-value))

(defun slot-default-value (&optional (slot (first *slots*)) (default nil defaultp))
  (assert (cdr slot))
  (let ((value (cadr slot)))
    (case value
      (type-default-value (if defaultp default (type-default-value (slot-type slot))))
      (t value))))
