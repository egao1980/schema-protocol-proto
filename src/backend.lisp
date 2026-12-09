(in-package #:schema-protocol-proto)

;;; .proto (proto2 / proto3) ⇄ schema classes. Field facts protobuf needs
;;; beside the shape go in slot annotations under :proto
;;; (:number :type :encoding :packed :oneof …); numeric types use the
;;; buffer-protocol names (:i32 :u64 :f64 …). Parser and emitter: next.

(defclass proto-backend (schema-protocol:schema-format-backend) ()
  (:documentation "schema-protocol format backend for .proto documents."))

(defvar *proto-backend* (make-instance 'proto-backend))

(schema-protocol:register-schema-format :proto *proto-backend*)
