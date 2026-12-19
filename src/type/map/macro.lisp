(in-package #:binstruct)

(defmacro defbinenum (name-and-options &body fields)
  (destructuring-bind (name &optional (base-type '(unsigned-byte 32)) &rest options &aux (*package* (symbol-package name)))
      (ensure-list name-and-options)
    (declare (ignore options))
    (let ((pack (symbolicate name '- 'integer))
          (unpack (symbolicate 'integer '- name))
          (fields (loop :for field :in fields
                        :for (name value) := (ensure-list field)
                        :for integer := (or value 0) :then (or value (1+ integer))
                        :collect (list name integer))))
      (with-gensyms (parser value)
        `(progn
           (deftype ,name ()
             '(member . ,(mapcar #'first fields)))
           (declaim (ftype (function (,name) (values integer)) ,pack))
           (defun ,pack (,value)
             (ecase ,value . ,(loop :for (name value) :in fields
                                    :collect `(,name ',value))))
           (declaim (ftype (function (integer) (values ,name)) ,unpack))
           (defun ,unpack (,value)
             (ecase ,value . ,(loop :for (name value) :in fields
                                    :collect `(,value ',name))))
           (defparser ,name (&optional (,parser ,base-type))
             (for ((,value ,parser))
               (,unpack ,value)))
           ,(let ((type `(list 'map ,parser '#',unpack '#',pack))
                  (reader-type-expander (symbolicate '#:type-of- (parsonic::parser-name-symbol name)))
                  (writer-type-expander (symbolicate '#:type-of- (emitter-name-symbol name))))
              `(eval-when (:compile-toplevel :load-toplevel :execute)
                 (defun ,reader-type-expander (&optional (,parser ',base-type))

                   (expand-reader-type ,type))
                 (defun ,writer-type-expander (&optional (,parser ',base-type))
                   (expand-writer-type ,type))
                 (setf (get ',name 'expand-reader-type-expr) #',reader-type-expander
                       (get ',name 'expand-writer-type-expr) #',writer-type-expander
                       (get ',name 'lisp-type-expr) (constantly ',name)))))))))
