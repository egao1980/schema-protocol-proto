(defsystem "schema-protocol-proto"
  :version "0.5.1"
  :description "Protocol Buffers .proto parse/emit for schema-protocol"
  :author "Nikolai Matiushev"
  :license "MIT"
  :depends-on ((:version "schema-protocol" "0.3.1") "closer-mop" "float-features" "uiop")
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "lexer")
               (:file "parser")
               (:file "types")
               (:file "compile")
               (:file "emit")
               (:file "backend"))
  :in-order-to ((test-op (test-op "schema-protocol-proto/tests"))))

(defsystem "schema-protocol-proto/tests"
  :depends-on ("schema-protocol-proto" (:version "rove" "0.15.1")
               (:version "rove-fixtures" "0.1.2"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test")
               (:file "hardening-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
