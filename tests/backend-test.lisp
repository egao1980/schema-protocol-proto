(in-package #:schema-protocol-proto/tests)

(deftest registered
  (ok (eq *proto-backend* (schema-protocol:find-schema-backend :proto))))
