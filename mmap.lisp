;;;;

(defpackage :fairy-tales/mmap
  (:documentation "Thin abstraction layer over UNIX's mmap(2).")
  (:export #:mapping #:map-file)
  (:use :cl :serapeum)
  (:import-from :cffi #:null-pointer)
  (:import-from :fairy-tales/ffi #:region #:region-base #:region-size #:free)
  (:import-from :osicat)
  (:import-from :trivial-indent #:define-indentation))

(in-package :fairy-tales/mmap)



(deftype flag ()
  `(or integer keyword list))

(define-indentation map-flags (4 &body))

(defun map-flags (datum &rest flags &key &allow-other-keys)
  (local
    (defun lookup (flag)
      (or (getf flags flag) (error "Unknown flag ~a" datum)))

    (etypecase-of flag datum
      (integer datum)
      (keyword (lookup datum))
      (list (let ((value 0))
              (loop for elem in datum do
                (callf #'logior value (lookup elem)))
              value)))))



(defclass mapping (region)
  ())

(-> map-file ((or pathname string)) mapping)
(defun map-file (pathname &key size (offset 0) (protection :read) (flags :private))
  (let ((fd (nix:open pathname nix:o-rdonly)))
    (unwind-protect
         (let* ((size (or size (nix:lseek fd 0 nix:seek-end)))
                (base (nix:mmap
                       (null-pointer) size
                       (map-flags protection
                         :exec  nix:prot-exec
                         :read  nix:prot-read
                         :write nix:prot-write
                         :none  nix:prot-none)
                       (map-flags flags
                         :shared    nix:map-shared
                         :private   nix:map-private
                         :anonymous nix:map-anonymous
                         :fixed     nix:map-fixed)
                       fd offset)))
           (make-instance 'mapping :base base :size size))
      (nix:close fd))))

(defmethod free progn ((mapping mapping))
  (nix:munmap (region-base mapping) (region-size mapping)))
