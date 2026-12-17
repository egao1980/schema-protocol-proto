(in-package #:schema-protocol-proto)

(defclass proto-backend (schema-protocol:schema-format-backend) ()
  (:documentation "schema-protocol format backend for .proto documents."))

(defvar *proto-backend* (make-instance 'proto-backend))

(defun proto-enum-info (symbol)
  "Proto facts of enum SYMBOL: (:full-name :name :values ((\"RED\" 1 opts) …) …)."
  (values (gethash symbol *proto-enums*)))

(defun find-proto-class (full-name)
  "Schema class (or enum symbol) parsed for proto FULL-NAME (\"geo.v1.Point\")."
  (values (gethash (string-left-trim "." full-name) *proto-classes*)))

(defmethod schema-protocol:backend-parse-schema ((backend proto-backend) source
                                                 &key import-paths package message
                                                   (max-depth *proto-max-depth*)
                                                 &allow-other-keys)
  "SOURCE: .proto text, or a pathname (its directory joins IMPORT-PATHS).
Imports are relative names under IMPORT-PATHS only. MAX-DEPTH: see PARSE-PROTO."
  (declare (ignore backend))
  (let ((package (if package (find-package package) *proto-package*)))
    (etypecase source
      (pathname
       (compile-proto (uiop:read-file-string source)
                      :name (file-namestring source)
                      :import-paths (append import-paths
                                            (list (uiop:pathname-directory-pathname source)))
                      :package package :message message :max-depth max-depth))
      (string
       (compile-proto source :import-paths import-paths :package package :message message
                             :max-depth max-depth)))))

(defmethod schema-protocol:backend-emit-schema ((backend proto-backend) schema
                                                &rest keys &key &allow-other-keys)
  (declare (ignore backend))
  (apply #'emit-proto schema keys))

(schema-protocol:register-schema-format :proto *proto-backend*)
