;;;;

(defpackage :fairy-tales/ffi
  (:documentation "FFI utilities.")
  (:export #:pointer
           #:ptr+ #:ptr-

           #:free
           #:call-with-foreign-object #:with-foreign-object

           #:region
           #:validp
           #:region-base #:region-size #:region-end
           #:index-out-of-bounds #:elem #:narrow

           #:region-stream
           #:stream-region #:call-with-stream-from-region #:with-stream-from-region)
  (:use :cl :alexandria :serapeum)
  (:import-from :cffi #:mem-ref #:pointer-address #:make-pointer #:inc-pointer)
  (:import-from :trivial-gray-streams
                #:fundamental-binary-input-stream
                #:stream-file-position #:stream-element-type #:stream-read-byte))

(in-package :fairy-tales/ffi)


;;; Pointer type definition and utilities

(deftype pointer ()
  "A pointer, in the native representation for the underlying Lisp implementation."
  `(satisfies cffi:pointerp)) ; FIXME

(-> ptr+ (pointer integer) pointer)
(defun ptr+ (pointer offset)
  "Return a new pointer that is OFFSET bytes away from POINTER."
  (inc-pointer pointer offset))

(-> ptr- (pointer (or pointer integer)) pointer)
(defun ptr- (pointer pointer-or-offset)
  "When given two pointers, return the difference, in bytes, between the addresses of both. When given a pointer and an integer, return the equivalent to (PTR+ POINTER (- POINTER-OR-OFFSET))."
  (etypecase pointer-or-offset
    (integer (ptr+ pointer (- pointer-or-offset)))
    (pointer (- (pointer-address pointer)
                (pointer-address pointer-or-offset)))))



(defgeneric free (object)
  (:documentation "Free any foreign resources associated with OBJECT.")
  (:method-combination progn))

(defun call-with-foreign-object (object thunk)
  (unwind-protect (funcall thunk object)
    (free object)))

(defmacro with-foreign-object ((binding object) &body body)
  (with-thunk (body binding)
    `(call-with-foreign-object ,object ,body)))



(defclass region ()
  ((base :reader region-base :initarg :base :initform (required-argument :base) :type pointer)
   (size :reader region-size :initarg :size :initform (required-argument :size) :type (integer 0 *)))
  (:documentation "A bounded region of memory."))

(defmethod print-object ((region region) stream)
  (print-unreadable-object (region stream :type t)
    (if (validp region)
        (format stream "~a bytes, [#x~x, #x~x)"
                (region-size region)
                (pointer-address (region-base region))
                (pointer-address (region-end region)))
        (format stream "invalid"))))

(defmethod validp ((region region))
  (slot-boundp region 'base))

(defmethod region-end ((region region))
  "Returns the pointer to the first byte immediately after REGION."
  (ptr+ (region-base region) (region-size region)))

(define-condition index-out-of-bounds (error)
  ((index  :initarg :index)
   (region :initarg :region))
  (:report (lambda (self stream)
             (with-slots (index region) self
               (format stream "Index ~a outside of bounds for region ~a." index region)))))

(defmethod validate-bounds ((region region) (index integer))
  "Ensure INDEX is within the bounds of REGION, raising INDEX-OUT-OF-BOUNDS if not."
  (unless (< index (region-size region))
    (error 'index-out-of-bounds :index index :region region))
  index)

(defmethod elem ((region region) (index integer))
  "Returns the pointer to the element INDEX bytes away from the start of REGION."
  (ptr+ (region-base region) (validate-bounds region index)))

(defmethod narrow ((region region) &key (start 0) (end 0 endp) (count 0 countp))
  "Returns a new region corresponding to the area beggining at index START and ending either after COUNT bytes or at the index END, whichever is provided."
  (when (and endp countp)
    (error "Only one of :COUNT or :END must be provided to NARROW."))
  (unless (or endp countp)
    (error "One of :COUNT or :END must be provided to NARROW."))
  (when endp
    (setf count (- start end))
    (assert (plusp count) nil
            "Provided :END (~a) is smaller or equal provided :START (~a)"
            end start))
  (make-instance 'region
                 :base (ptr+ (region-base region) (validate-bounds region start))
                 :size (validate-bounds region count)))

(defmethod free progn ((region region))
  (slot-makunbound region 'base))



(defclass region-stream (fundamental-binary-input-stream)
  ((region :initarg :region :initform (required-argument :region) :type region :reader stream-region)
   (position :initform 0 :accessor stream-file-position))
  (:documentation "A binary stream that sources it's data from a memory region."))

(defmethod print-object ((self region-stream) stream)
  (print-unreadable-object (self stream :type t :identity t)
    (if (open-stream-p self)
        (format stream "for ~a" (stream-region self))
        (format stream "closed"))))

(defmethod stream-element-type ((stream region-stream))
  `(unsigned-byte 8))

(defmethod stream-read-byte ((stream region-stream))
  (prog1 (~> (stream-region stream)
             (elem (stream-file-position stream))
             (mem-ref :unsigned-char))
    (incf (stream-file-position stream))))

(defun call-with-stream-from-region (region thunk)
  (with-open-stream (stream (make-instance 'region-stream :region region))
    (funcall thunk stream)))

(defmacro with-stream-from-region ((stream region) &body body)
  (with-thunk (body stream)
    `(call-with-stream-from-region ,region ,body)))
