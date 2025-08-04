;;;;

(defpackage :fairy-tales/stream
  (:documentation "Stream utilities.")
  (:export #:annotate

           #:endianess
           #:native-endianess

           #:word-size)
  (:use :cl :alexandria :serapeum)
  (:import-from :dynamic-mixins #:ensure-mixin #:%mix)
  (:import-from :flexi-streams))

(in-package :fairy-tales/stream)



(defgeneric ensure-mixable (stream)
  (:method ((stream standard-object)) stream)
  (:method (stream)
    ;; We should likely define our own wrapper instead, but I'm lazy and this will do just as well.
    (flex:make-flexi-stream stream :element-type (stream-element-type stream))))

(defun annotate (instance mixins &rest initargs &key &allow-other-keys)
  "Annotate stream INSTANCE with MIXIN."
  (let ((instance (ensure-mixable instance)))
    (~>> (ensure-list mixins)
         (apply #'%mix instance)
         (ensure-mixin)
         (apply #'change-class instance _ initargs))))



(defclass endianess ()
  ((endianess :initarg :endianess :initform (required-argument :endianess)
              :type (member :little :big)
              :reader native-endianess))
  (:documentation "Mixin storing the native endianess for a stream."))

(defclass word-size ()
  ((word-size :initarg :word-size :initform (required-argument :word-size)
              :type (integer 1 *)
              :reader word-size)))
