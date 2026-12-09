(defsystem "schema-protocol-proto"
  :version "0.1.0"
  :description "Protocol Buffers .proto parse/emit for schema-protocol"
  :author "egao1980"
  :license "MIT"
  :depends-on ((:version "schema-protocol" "0.3.0"))
  :serial t
  :pathname "src"
  :components ((:file "package")
               (:file "backend"))
  :in-order-to ((test-op (test-op "schema-protocol-proto/tests"))))

(defsystem "schema-protocol-proto/tests"
  :depends-on ("schema-protocol-proto" "rove")
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "backend-test"))
  :perform (test-op (o c)
             (unless (symbol-call :rove :run c)
               (error "tests failed for ~A" (component-name c)))))
