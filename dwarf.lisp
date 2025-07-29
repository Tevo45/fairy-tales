;;;;

(defpackage :fairy-tales/dwarf
  (:use :cl :alexandria :serapeum)
  (:import-from :elf)
  (:import-from :flexi-streams))

(in-package :fairy-tales/dwarf)



(defvar *endianess*)

(defgeneric native-endianess (subject)
  (:method ((elf elf:elf))
    (native-endianess (elf:header elf)))
  (:method ((elf elf:elf-header))
    (ecase (elf::data-encoding elf)
      (1 :little)
      (2 :big))))

(defun call-with-native-endianess (subject thunk)
  (let ((*endianess* (native-endianess subject)))
    (funcall thunk)))

(defmacro with-native-endianess ((subject) &body body)
  (with-thunk (body)
    `(call-with-native-endianess ,subject ,body)))

(defvar *source*)

(defmethod call-with-stream-for-section ((elf elf:elf) section thunk)
  (let ((data (elf:data
               (or (elf:named-section elf section)
                   (error "~a: no such section: ~a" elf section)))))
    (with-open-stream (stream (flex:make-in-memory-input-stream data))
      (funcall thunk stream))))

(defmacro with-stream-for-section ((stream section &optional (source '*source*)) &body body)
  (with-thunk (body stream)
    `(call-with-stream-for-section ,source ,section ,body)))



(defun read-unsigned (stream bytes &optional (endianess *endianess*))
  (let ((u 0))
    (labels ((parse (n)
               (setf (ldb (byte 8 (* 8 n)) u) (read-byte stream))))
      (ecase endianess
        (:big (loop for n from (1- bytes) downto 0 do (parse n)))
        (:little (loop for n from 0 below bytes do (parse n))))
      u)))

(defun unsigned->signed (u bytes &optional (sign (1- (* bytes 8))))
  (if (logbitp sign u)
      (- 0 u 1)
      u))

(defun read-signed (stream bytes)
  (let ((u (read-unsigned bytes stream)))
    (unsigned->signed u bytes)))

(defun read-uleb128 (stream)
  (loop with u = 0
        for byte = (read-byte stream) and n from 0
        do (setf (ldb (byte 8 (* 8 n)) u) byte)
        while (logbitp 7 u)
        finally (return u)))

(defun read-sleb128 (stream)
  (let* ((u (read-uleb128 stream))
         (bytes (ceiling (log u 256))))
    (unsigned->signed u bytes (- (* bytes 8) 2))))

(defun read-string (stream)
  "Read a NULL-terminated UTF-8 string"
  (let ((stream (flex:make-flexi-stream stream :external-format (flex:make-external-format :utf-8))))
    (with-output-to-string (s)
      (loop until (zerop (flex:peek-byte stream nil nil 0)) do
        (write-char (read-char stream) s))
      (read-byte stream nil 0 ))))

(defun read-data (stream count)
  (lret ((data (make-array count :element-type 'octet)))
    (loop for n from 0 repeat count do
      (setf (aref data n) (read-byte stream)))))



(defclass enum ()
  ((size   :type (or (eql :leb128) (integer 1 *))
           :initarg :size :initform 4
           :reader enum-size)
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

(defmacro defenum (name-and-options &optional parent &body entries)
  (destructuring-bind (name &key (size 4)) (ensure-list name-and-options)
    `(progn
       (deftype ,name ()
         `(or unrecognized (member ,@',(mapcar (compose #'car #'ensure-list) entries))))
       (defparameter ,name
         (make-instance
          'enum
          :name ',name
          :size ',size
          :parent ,parent
          :values
          '(,@(let ((next 0) seen)
                (collecting
                  (dolist (entry entries)
                    (destructuring-bind (entry &optional (value next))
                        (ensure-list entry)
                      (collect (cons (the symbol entry) (the integer value)))
                      (if (member value entries)
                          (warn "Duplicated value in enum ~a: ~d (#x~x)" name value value)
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

(defmethod read-enum (stream (enum enum) &key (size (enum-size enum)) (permissive t))
  (enum-key enum
            (etypecase size
              ((integer 1 *) (read-unsigned stream size))
              ((eql :leb128) (read-uleb128 stream)))
            permissive))



(defenum (*unit-type* :size 1) ()
  (:compile       #x01)
  (:type          #x02)
  (:partial       #x03)
  (:skeleton      #x04)
  (:split-compile #x05)
  (:split-type    #x06)
  (:lo-user       #x80)
  (:hi-user       #xff))

(defclass compilation-unit ()
  ((bitness       :type (member 32 64) :reader unit-bitness)
   (length        :type (integer 0 *))
   (end           :type (integer 0 *))
   (version       :type (integer 1 *))
   (type          :type *unit-type*)
   (address-size  :type (integer 1 *) :reader address-size)
   (abbrev-offset :type (integer 0 *))
   (abbreviations :type hash-table :initform (make-hash-table :test #'eql))
   (entries       :type list)
   (unit-entry    :type debug-information-entry :reader unit-entry)))

(defmethod native-size ((unit compilation-unit))
  (/ (unit-bitness unit) 8))

(defun parse-unit-header (stream unit)
  (with-slots (bitness length end version type address-size abbrev-offset) unit
    (setf bitness 32
          length (read-unsigned stream 4))
    (when (= length #xFFFFFFFF)
      (setf bitness 64
            length (read-unsigned stream 8)))
    (setf end (+ length (file-position stream)))

    (setf version (read-unsigned stream 2))
    (unless (= version 5)
      (warn "Potentially-unsupported DWARF version ~a, thread carefully." version))

    (setf type (read-enum stream *unit-type*))
    (assert (member type '(:compile :partial)) nil
            "Unsupported unit type: ~a. ~
             Only DW_UT_compile and DW_UT_partial compilation units are supported ~
             (for now)."
            type)

    (setf address-size (read-unsigned stream 1))

    (setf abbrev-offset (read-unsigned stream (native-size unit)))))

(defenum (*tag* :size :leb128) ()
  (:end 0)

  (:array-type               #x01)
  (:class-type               #x02)
  (:entry-point              #x03)
  (:enumeration-type         #x04)
  (:imported-declaration     #x08)
  (:label                    #x0a)
  (:lexical-block            #x0b)
  (:member                   #x0d)
  (:pointer-type             #x0f)
  (:reference-type           #x10)
  (:compile-unit             #x11)
  (:string-type              #x12)
  (:structure-type           #x13)
  (:subroutine-type          #x15)
  (:typedef                  #x16)
  (:union-type               #x17)
  (:unspecified-parameters   #x18)
  (:variant                  #x19)
  (:common-block             #x1a)
  (:common-inclusion         #x1b)
  (:inheritance              #x1c)
  (:inlined-subroutine       #x1d)
  (:module                   #x1e)
  (:ptr-to-member-type       #x1f)
  (:set-type                 #x20)
  (:subrange-type            #x21)
  (:with-stmt                #x22)
  (:access-declaration       #x23)
  (:base-type                #x24)
  (:catch-block              #x25)
  (:const-type               #x26)
  (:constant                 #x27)
  (:enumerator               #x28)
  (:file-type                #x29)
  (:friend                   #x2a)
  (:namelist                 #x2b)
  (:namelist-item            #x2c)
  (:packed-type              #x2d)
  (:subprogram               #x2e)
  (:template-type-parameter  #x2f)
  (:template-value-parameter #x30)
  (:thrown-type              #x31)
  (:try-block                #x32)
  (:variant-part             #x33)
  (:variable                 #x34)
  (:volatile-type            #x35)
  (:dwarf-procedure          #x36)
  (:restrict-type            #x37)
  (:interface-type           #x38)
  (:namespace                #x39)
  (:imported-module          #x3a)
  (:unspecified-type         #x3b)
  (:partial-unit             #x3c)
  (:imported-unit            #x3d)
  (:condition                #x3f)
  (:shared-type              #x40)
  (:type-unit                #x41)
  (:rvalue-reference-type    #x42)
  (:template-alias           #x43)
  (:coarray-type             #x44)
  (:generic-subrange         #x45)
  (:dynamic-type             #x46)
  (:atomic-type              #x47)
  (:call-site                #x48)
  (:call-site-parameter      #x49)
  (:skeleton-unit            #x4a)
  (:immutable-type           #x4b)

  (:lo-user #x4080)
  (:hi-user #xffff))

(defparameter *unit-tags* '(:compile-unit :partial-unit :imported-unit :type-unit :skeleton-unit))

(defenum (*attribute* :size :leb128) ()
  (:end 0)

  (:sibling                 #x01)
  (:location                #x02)
  (:name                    #x03)
  (:ordering                #x09)
  (:byte-size               #x0b)
  (:bit-size                #x0d)
  (:stmt-list               #x10)
  (:low-pc                  #x11)
  (:high-pc                 #x12)
  (:language                #x13)
  (:discr                   #x15)
  (:discr-value             #x16)
  (:visibility              #x17)
  (:import                  #x18)
  (:string-length           #x19)
  (:common-reference        #x1a)
  (:comp-dir                #x1b)
  (:const-value             #x1c)
  (:containing-type         #x1d)
  (:default-value           #x1e)
  (:inline                  #x20)
  (:is-optional             #x21)
  (:lower-bound             #x22)
  (:producer                #x25)
  (:prototyped              #x27)
  (:return-addr             #x2a)
  (:start-scope             #x2c)
  (:bit-stride              #x2e)
  (:upper-bound             #x2f)
  (:abstract-origin         #x31)
  (:accessibility           #x32)
  (:address-class           #x33)
  (:artificial              #x34)
  (:base-types              #x35)
  (:calling-convention      #x36)
  (:count                   #x37)
  (:data-member-location    #x38)
  (:decl-column             #x39)
  (:decl-file               #x3a)
  (:decl-line               #x3b)
  (:declaration             #x3c)
  (:discr-list              #x3d)
  (:encoding                #x3e)
  (:external                #x3f)
  (:frame-base              #x40)
  (:friend                  #x41)
  (:identifier-case         #x42)
  (:namelist-item           #x44)
  (:priority                #x45)
  (:segment                 #x46)
  (:specification           #x47)
  (:static-link             #x48)
  (:type                    #x49)
  (:use-location            #x4a)
  (:variable-parameter      #x4b)
  (:virtuality              #x4c)
  (:vtable-elem-location    #x4d)
  (:allocated               #x4e)
  (:associated              #x4f)
  (:data-location           #x50)
  (:byte-stride             #x51)
  (:entry-pc                #x52)
  (:use-utf8                #x53)
  (:extension               #x54)
  (:ranges                  #x55)
  (:trampoline              #x56)
  (:call-column             #x57)
  (:call-file               #x58)
  (:call-line               #x59)
  (:description             #x5a)
  (:binary-scale            #x5b)
  (:decimal-scale           #x5c)
  (:small                   #x5d)
  (:decimal-sign            #x5e)
  (:digit-count             #x5f)
  (:picture-string          #x60)
  (:mutable                 #x61)
  (:threads-scaled          #x62)
  (:explicit                #x63)
  (:object-pointer          #x64)
  (:endianity               #x65)
  (:elemental               #x66)
  (:pure                    #x67)
  (:recursive               #x68)
  (:signature               #x69)
  (:main-subprogram         #x6a)
  (:data-bit-offset         #x6b)
  (:const-expr              #x6c)
  (:enum-class              #x6d)
  (:linkage-name            #x6e)
  (:string-length-bit-size  #x6f)
  (:string-length-byte-size #x70)
  (:rank                    #x71)
  (:str-offsets-base        #x72)
  (:addr-base               #x73)
  (:rnglists-base           #x74)
  (:dwo-name                #x76)
  (:reference               #x77)
  (:rvalue-reference        #x78)
  (:macros                  #x79)
  (:call-all-calls          #x7a)
  (:call-all-source-calls   #x7b)
  (:call-all-tail-calls     #x7c)
  (:call-return-pc          #x7d)
  (:call-value              #x7e)
  (:call-origin             #x7f)
  (:call-parameter          #x80)
  (:call-pc                 #x81)
  (:call-tail-call          #x82)
  (:call-target             #x83)
  (:call-target-clobbered   #x84)
  (:call-data-location      #x85)
  (:call-data-value         #x86)
  (:noreturn                #x87)
  (:alignment               #x88)
  (:export-symbols          #x89)
  (:deleted                 #x8a)
  (:defaulted               #x8b)
  (:loclists-base           #x8c)

  (:lo-user #x2000)
  (:hi-user #x3fff))

(defenum (*form* :size :leb128) ()
  (:addr           #x01)
  (:block2         #x03)
  (:block4         #x04)
  (:data2          #x05)
  (:data4          #x06)
  (:data8          #x07)
  (:string         #x08)
  (:block          #x09)
  (:block1         #x0a)
  (:data1          #x0b)
  (:flag           #x0c)
  (:sdata          #x0d)
  (:strp           #x0e)
  (:udata          #x0f)
  (:ref-addr       #x10)
  (:ref1           #x11)
  (:ref2           #x12)
  (:ref4           #x13)
  (:ref8           #x14)
  (:ref-udata      #x15)
  (:indirect       #x16)
  (:sec-offset     #x17)
  (:exprloc        #x18)
  (:flag-present   #x19)
  (:strx           #x1a)
  (:addrx          #x1b)
  (:ref-sup4       #x1c)
  (:strp-sup       #x1d)
  (:data16         #x1e)
  (:line-strp      #x1f)
  (:ref-sig8       #x20)
  (:implicit-const #x21)
  (:loclistx       #x22)
  (:rnglistx       #x23)
  (:ref-sup8       #x24)
  (:strx1          #x25)
  (:strx2          #x26)
  (:strx3          #x27)
  (:strx4          #x28)
  (:addrx1         #x29)
  (:addrx2         #x2a)
  (:addrx3         #x2b)
  (:addrx4         #x2c))

(defun string-from-offset (offset)
  (with-stream-for-section (debug-str ".debug_str")
    (file-position debug-str offset)
    (read-string debug-str)))

(defun string-from-indirect-offset (offset unit)
  (string-from-offset
   (with-stream-for-section (str-offsets ".debug_str_offsets")
     (let ((offset (+ (* offset (native-size unit))
                      (ecase (unit-bitness unit) ; FIXME what if the bitness for debug_str_offsets
                        (32 4)                   ; is not the same as the unit's?
                        (64 12)) ; unit_length
                      2          ; version
                      2)))       ; padding
       (file-position str-offsets offset)
       (read-unsigned str-offsets (native-size unit))))))

(defun addr-from-offset (offset unit)
  (declare (ignore offset unit))
  )

(defun internal-entry-reference (offset)
  (declare (ignore offset))
  ;; TODO
  )

(defun read-expression (stream length)
  ;; TODO
  (read-data stream length))

(defun read-form (stream form unit)
  (ecase form
    ((:data1 :data2 :data4 :data8 :data16)
     (read-data stream (ecase form
                         (:data1  1)
                         (:data2  2)
                         (:data4  4)
                         (:data8  8)
                         (:data16 16))))

    (:sdata (read-sleb128 stream))
    (:udata (read-uleb128 stream))

    (:exprloc (read-expression stream (read-uleb128 stream)))

    (:flag (not (zerop (read-unsigned stream 1))))
    (:flag-present t)

    (:sec-offset (read-unsigned stream (native-size unit)))

    (:string (read-string stream))
    ;; TODO :strp, :line-strp, :strp-sup
    (:strp (string-from-offset (read-unsigned stream (native-size unit))))
    ((:strx :strx1 :strx2 :strx3 :strx4)
     (string-from-indirect-offset
      (ecase form
        (:strx  (read-uleb128 stream))
        (:strx1 (read-unsigned stream 1))
        (:strx2 (read-unsigned stream 2))
        (:strx3 (read-unsigned stream 3))
        (:strx4 (read-unsigned stream 4)))
      unit))

    ;; TODO those are relative to the DW_AT_attr_base of the current compilation unit
    ((:addrx :addrx1 :addrx2 :addrx3 :addrx4)
     (addr-from-offset
      (ecase form
        (:addrx  (read-uleb128 stream))
        (:addrx1 (read-unsigned stream 1))
        (:addrx2 (read-unsigned stream 2))
        (:addrx3 (read-unsigned stream 3))
        (:addrx4 (read-unsigned stream 4)))
      unit))

    ((:ref-udata :ref1 :ref2 :ref4 :ref8)
     (internal-entry-reference
      (ecase form
        (:ref-udata (read-uleb128 stream))
        (:ref1 (read-unsigned stream 1))
        (:ref2 (read-unsigned stream 2))
        (:ref4 (read-unsigned stream 4))
        (:ref8 (read-unsigned stream 8)))))))

(defenum (*bool* :size 1) ()
  (nil 0)
  (t   1))

(defclass abbreviation ()
  ((code          :type integer :reader code)
   (tag           :type *tag*   :reader tag)
   (has-children? :type boolean :reader has-children-p)
   (attributes    :type list    :reader attributes :initform nil)))

(defmethod print-object ((abbrev abbreviation) stream)
  (with-slots (code tag attributes) abbrev
    (print-unreadable-object (abbrev stream :type t)
      (format stream "{#x~x} ~a (~a attribute~:p)" code tag (length attributes)))))

(defclass attribute ()
  ((name :type *attribute* :reader name)
   (form :type *form*      :reader form)))

(defclass implicit-const (attribute)
  ((value :reader value :initarg :value)))

(defmethod print-object ((attr attribute) stream)
  (with-slots (name form) attr
    (print-unreadable-object (attr stream :type t)
      (format stream "~a: ~a" name form))))

(defgeneric read-attribute-value (stream attr unit)
  (:method (stream (attr attribute) unit)
    ;; TODO coerce to appropriate class
    (read-form stream (form attr) unit))
  (:method (stream (attr implicit-const) unit)
    ;; ditto.
    (value attr)))

(defun read-attribute (stream)
  (lret ((attr (make-instance 'attribute)))
    (with-slots (name form) attr
      (setf name (read-enum stream *attribute*)
            form (read-enum stream *form*))
      (when (eql name :end)
        (return-from read-attribute))
      (when (eql name :implicit-const)
        (change-class attr 'implicit-const :value (read-sleb128 stream))))))

(defun read-abbreviation (stream)
  (lret ((abbrev (make-instance 'abbreviation)))
    (with-slots (code tag has-children? attributes) abbrev
      (setf code (read-uleb128 stream))
      (when (eql code 0)
        (return-from read-abbreviation))

      (setf tag (read-enum stream *tag*)
            has-children? (read-enum stream *bool*)
            attributes (loop for attr = (read-attribute stream)
                             while attr
                             collect attr)))))

(defun parse-abbrev-section (stream unit)
  (with-slots (abbrev-offset abbreviations) unit
    (file-position stream abbrev-offset)
    (loop for abbrev = (read-abbreviation stream) while abbrev do
      (setf (gethash (code abbrev) abbreviations) abbrev))))

(defclass debug-information-entry ()
  ((abbreviation :type abbreviation
                 :initarg :abbreviation
                 :reader abbreviation) ; lol
   (attributes   :type hash-table :initform (make-hash-table :test #'equalp))))

(defun read-entry (stream abbrev unit)
  (lret ((entry (make-instance 'debug-information-entry :abbreviation abbrev)))
    (with-slots (attributes) entry
      (loop for attr in (attributes abbrev) do
        (setf (gethash (name attr) attributes) (read-attribute-value stream attr unit))))))

(defun parse-entries (stream unit)
  (with-slots (end abbreviations entries unit-entry) unit
    (setf entries (loop while (< (file-position stream) end)
                        for code = (read-uleb128 stream)
                        unless (zerop code)
                          collect (read-entry stream (gethash code abbreviations) unit))
          unit-entry (car entries))
    (let ((tag (~> unit-entry abbreviation tag)))
      (assert (member tag *unit-tags*) nil
              "Malformed compilation unit ~a: first entry was expected to contain information related to this compilation unit, but it instead has tag ~a"
              unit tag))))

(defun read-compilation-unit (debug-info)
  (lret ((unit (make-instance 'compilation-unit)))
    (parse-unit-header debug-info unit)
    (with-stream-for-section (debug-abbrev ".debug_abbrev")
      (parse-abbrev-section debug-abbrev unit))
    (parse-entries debug-info unit)))

#+nil
(progn
  (defvar *elf* (elf:read-elf "libsandbox.so"))
  (let ((*source* *elf*))
    (with-native-endianess (*source*)
      (with-stream-for-section (s ".debug_info")
        (read-compilation-unit s)))))
