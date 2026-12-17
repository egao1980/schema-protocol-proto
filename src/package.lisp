(defpackage #:schema-protocol-proto
  (:use #:cl)
  (:nicknames #:stack-schema-proto)
  (:export #:proto-backend
           #:*proto-backend*
           #:*proto-package*
           #:proto-schema-error
           #:proto-error-line
           #:proto-error-column
           #:proto-error-file
           #:tokenize
           #:parse-proto
           #:compile-proto
           #:emit-proto
           #:register-proto-type
           #:find-proto-type
           #:unregister-proto-type
           #:proto-type
           #:proto-type-name
           #:proto-type-lisp-type
           #:proto-type-file
           #:proto-type-decode
           #:proto-type-encode
           #:scalar-info
           #:proto-enum-info
           #:find-proto-class
           #:find-proto-file
           #:proto-lisp-name
           #:proto-json-name
           #:proto-message
           #:proto-limit-error
           #:proto-limit-error-limit
           #:proto-limit-error-value
           #:*proto-max-depth*
           #:proto-default-value))

(defpackage #:schema-protocol-proto.messages
  (:use)
  (:documentation "Default home of classes, slots and accessors made from .proto files."))
