(in-package #:schema-protocol-proto)

;;; Scalars and custom types.
;;; Scalar facts: Lisp type spec, buffer-protocol element type, wire encoding.
;;; Custom types (well-known google.protobuf.*, or yours) are a registry,
;;; like yaml-protocol's REGISTER-YAML-TAG: a slot of that type gets
;;; :LISP-TYPE as its shape, and a codec (protobuf backend) calls
;;; :DECODE / :ENCODE to turn the message value into a Lisp value and back.

(defparameter +scalars+
  ;; proto name   lisp type spec                                  buffer  encoding
  '(("double"   float                                           :f64 :fixed64)
    ("float"    float                                           :f32 :fixed32)
    ("int32"    (integer -2147483648 2147483647)                :i32 :varint)
    ("int64"    (integer -9223372036854775808 9223372036854775807) :i64 :varint)
    ("uint32"   (integer 0 4294967295)                          :u32 :varint)
    ("uint64"   (integer 0 18446744073709551615)                :u64 :varint)
    ("sint32"   (integer -2147483648 2147483647)                :i32 :zigzag)
    ("sint64"   (integer -9223372036854775808 9223372036854775807) :i64 :zigzag)
    ("fixed32"  (integer 0 4294967295)                          :u32 :fixed32)
    ("fixed64"  (integer 0 18446744073709551615)                :u64 :fixed64)
    ("sfixed32" (integer -2147483648 2147483647)                :i32 :fixed32)
    ("sfixed64" (integer -9223372036854775808 9223372036854775807) :i64 :fixed64)
    ("bool"     boolean                                         nil  :varint)
    ("string"   string                                          nil  :bytes)
    ("bytes"    (vector (integer 0 255))                        :u8  :bytes)))

(defun scalar-info (name)
  "NAME (\"sint32\") → (name lisp-type buffer-type encoding), or NIL."
  (assoc name +scalars+ :test #'string=))

(defstruct (proto-type (:constructor %make-proto-type))
  name lisp-type file decode encode)

(defvar *proto-types* (make-hash-table :test #'equal)
  "Full proto name (no leading dot) → PROTO-TYPE.")

(defun register-proto-type (name &key (lisp-type t) file decode encode)
  "Map message type NAME (\"google.protobuf.Timestamp\") to a Lisp shape.
LISP-TYPE is the slot type spec. FILE is its .proto import path, written by
EMIT-SCHEMA. DECODE (message-value) → Lisp value, ENCODE the reverse; both
are for the protobuf codec, this backend only keeps them."
  (setf (gethash (string-left-trim "." name) *proto-types*)
        (%make-proto-type :name name :lisp-type lisp-type :file file
                          :decode decode :encode encode)))

(defun find-proto-type (name)
  (values (gethash (string-left-trim "." name) *proto-types*)))

(defun unregister-proto-type (name)
  (remhash (string-left-trim "." name) *proto-types*))

;;; Well-known types: shapes only. Codecs come from the protobuf side.
(loop for (name type file)
        in '(("google.protobuf.Timestamp" t "timestamp")
             ("google.protobuf.Duration" t "duration")
             ("google.protobuf.Any" t "any")
             ("google.protobuf.Empty" t "empty")
             ("google.protobuf.FieldMask" (vector string) "field_mask")
             ("google.protobuf.Struct" hash-table "struct")
             ("google.protobuf.Value" t "struct")
             ("google.protobuf.ListValue" (vector t) "struct")
             ("google.protobuf.DoubleValue" (or null float) "wrappers")
             ("google.protobuf.FloatValue" (or null float) "wrappers")
             ("google.protobuf.Int64Value" (or null integer) "wrappers")
             ("google.protobuf.UInt64Value" (or null integer) "wrappers")
             ("google.protobuf.Int32Value" (or null integer) "wrappers")
             ("google.protobuf.UInt32Value" (or null integer) "wrappers")
             ("google.protobuf.BoolValue" (or null boolean) "wrappers")
             ("google.protobuf.StringValue" (or null string) "wrappers")
             ("google.protobuf.BytesValue" (or null (vector (integer 0 255))) "wrappers"))
      do (register-proto-type name :lisp-type type
                                   :file (format nil "google/protobuf/~a.proto" file)))
