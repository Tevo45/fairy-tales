;;;;

(defpackage :fairy-tales/parsing
  (:export #:form-designator
           #:read-form
           #:defreader #:defform

           #:unsigned #:signed
           #:uleb128 #:sleb128
           #:string #:data

           #:enum
           #:defenum

           #:magic #:magic-number-mismatch

           #:collect #:hash-from

           #:align #:aligned

           #:parsing)
  (:use :cl :alexandria :serapeum)
  (:import-from :fairy-tales/stream #:native-endianess #:word-size)
  (:import-from :in-nomine #:define-namespace)
  (:import-from :trivial-indent #:define-indentation))

(in-package :fairy-tales/parsing)



(deftype form-designator ()
  `(or symbol list))

(defgeneric read-form-from-stream (form stream &rest args))

(defun read-form (stream form)
  (destructuring-bind (form &rest args) (ensure-list form)
    (apply #'read-form-from-stream form stream args)))

(defmacro defreader (form-and-arguments (stream) &body body)
  (destructuring-bind (form &rest args) (ensure-list form-and-arguments)
    (with-gensyms (form-param args-param)
      `(defmethod read-form-from-stream ((,form-param (eql ',form)) ,stream &rest ,args-param)
         (destructuring-bind ,args ,args-param
           ,@body)))))

(defmacro defform (form-and-arguments &body underlying-form)
  (with-gensyms (stream)
    `(defreader ,form-and-arguments (,stream)
       (read-form ,stream (progn ,@underlying-form)))))



(defgeneric normalize-length (stream size)
  (:method (stream (size integer))
    size)
  (:method ((stream word-size) (size (eql :native)))
    (word-size stream)))



(defreader (unsigned bytes &optional endianess) (stream)
  (let ((u 0) (bytes (normalize-length stream bytes)))
    (labels ((parse (n)
               (setf (ldb (byte 8 (* 8 n)) u) (read-byte stream))))
      (if (= bytes 1)
          (parse 0)
          (ecase (or endianess (native-endianess stream))
            (:big (loop for n from (1- bytes) downto 0 do (parse n)))
            (:little (loop for n from 0 below bytes do (parse n)))))
      u)))

(defun unsigned->signed (u bytes &optional (sign (1- (* bytes 8))))
  (if (logbitp sign u)
      (- 0 u 1)
      u))

(defreader (signed bytes &optional endianess) (stream)
  (unsigned->signed (read-form stream `(unsigned ,bytes ,endianess)) bytes))

(defreader uleb128 (stream)
  (loop with u = 0
        for byte = (read-byte stream) and n from 0
        do (setf (ldb (byte 8 (* 8 n)) u) byte)
        while (logbitp 7 u)
        finally (return u)))

(defreader sleb128 (stream)
  (let* ((u (read-form stream 'uleb128))
         (bytes (ceiling (log u 256))))
    (unsigned->signed u bytes (- (* bytes 8) 2))))

(defreader (string &key (external-format :utf-8)) (stream)
  ;; FIXME we shouldn't create a flexi-stream, but rather just assume that STREAM is appropriate as
  ;; an argument to READ-CHAR
  (let ((stream (~>> (flex:make-external-format external-format)
                     (flex:make-flexi-stream stream :external-format))))
    (with-output-to-string (s)
      (loop until (zerop (flex:peek-byte stream nil nil 0)) do
        (write-char (read-char stream) s))
      (read-byte stream nil 0 ))))

(defreader (data count) (stream)
  (lret ((data (make-array count :element-type 'octet)))
    (loop for n from 0 repeat count do
      (setf (aref data n) (read-byte stream)))))



(define-namespace enum)

(defclass enum ()
  ((form :type form-designator
         :initarg :form :initform `(unsigned 4)
         :reader underlying-form)
   (name   :type (or symbol null) :initarg :name   :initform nil)
   (values :type list             :initarg :values :initform (required-argument :values))
   (parent :type (or enum null)   :initarg :parent :initform nil)))

(defstruct unrecognized
  (value))

(defmethod print-object ((enum enum) stream)
  (with-slots (name values parent) enum
    (print-unreadable-object (enum stream :type t)
      (format stream "~a (~a value~:p~@[, parent: ~a~])"
              name (length values) parent))))

(defmacro defenum (name-and-options (&optional parent) &body entries)
  (destructuring-bind (name &key (form '(unsigned 4)) (type name) (start 0))
      (ensure-list name-and-options)
    `(progn
       (deftype ,type ()
         `(or unrecognized (member ,@',(mapcar (compose #'car #'ensure-list) entries))))
       (setf (symbol-enum ',name)
             (make-instance
              'enum :name ',name :form ',form :parent ',parent
              :values '(,@(let ((next start) seen)
                            (collecting
                              (dolist (entry entries)
                                (destructuring-bind (entry &optional (value (incf next)))
                                    (ensure-list entry)
                                  (collect (cons (the symbol entry) value))
                                  (if (member value entries)
                                      (warn "Duplicated value in enum ~a: ~a" name value)
                                      (push value seen))))))))))))

(defmethod enum-key ((enum enum) value &optional permissive)
  (with-slots (values parent) enum
    (let ((entry (rassoc value values)))
      (cond (entry (car entry))
            (parent (enum-key parent value permissive))
            (permissive (make-unrecognized :value value))
            (t (error "Unrecognized value for enum ~a: ~a" enum value))))))

(defgeneric enum-value (enum key)
  (:method (enum (key unrecognized))
    (unrecognized-value key))
  (:method ((enum enum) (key symbol))
    (with-slots (values) enum
      (assocdr key values))))

(defgeneric as-enum (name)
  (:method ((enum enum)) enum)
  (:method ((name symbol)) (symbol-enum name)))

(defreader (enum name &key form (permissive t)) (stream)
  (let* ((enum (as-enum name))
         (form (or form (underlying-form enum))))
    (enum-key enum (read-form stream form) permissive)))



(define-condition magic-number-mismatch (error)
  ((expected :initarg :expected)
   (got      :initarg :got))
  (:report (lambda (self stream)
             (with-slots (expected got) self
               (format stream "Magic number mismatch: expected ~a but got ~a" expected got)))))

(defun assert-magic (expected got)
  (unless (eql got expected)
    (error 'magic-number-mismatch :expected expected :got got)))

(defgeneric magic (stream magic)
  (:method (stream (magic vector))
    (loop for datum across magic do
      (magic stream datum)))
  (:method (stream (magic character))
    (assert-magic magic (read-char stream)))
  (:method (stream (magic integer))
    (assert-magic magic (read-byte stream))))

(defreader (magic magic) (stream)
  (magic stream magic)
  magic) ; magic!



(defreader (collect count form) (stream)
  (lret ((data (make-array count)))
    (loop for i from 0 repeat count do
      (setf (aref data i) (read-form stream form)))))

(defreader (hash-from collection &key (key (required-argument :key)) (test #'eql)) (stream)
  (let ((data (read-form stream collection)))
    (lret ((entries (make-hash-table :test test :size (length data))))
      (map nil (lambda (entry &aux (key (funcall key entry)))
                 (symbol-macrolet ((place (gethash key entries)))
                   (unless (nth-value 1 place)
                     (warn "Duplicate key in HASH-FROM: ~a" key))
                   (setf place entry)))
           data))))

(define-indentation hash-from (4 &body))



(defun align (stream alignment)
  (~> (file-position stream)
      (ceiling alignment)
      (* alignment)
      (file-position stream _)))

(defreader (aligned form &optional (n (word-size stream))) (stream)
  (align stream (normalize-length stream n))
  (read-form stream form))



(defmacro parsing ((stream) &body bindings-and-forms)
  (once-only (stream)
    `(progn
       ,@(collecting
           (dolist (entry bindings-and-forms)
             (destructuring-bind (binding form) entry
               (collect `(setf ,binding (read-form ,stream ,form)))))))))
