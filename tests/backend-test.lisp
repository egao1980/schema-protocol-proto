(in-package #:schema-protocol-proto/tests)

(defparameter *fixtures*
  (asdf:system-relative-pathname "schema-protocol-proto" "tests/fixtures/"))

(defun %fixture (name) (merge-pathnames name *fixtures*))
(defun %imp () (list (merge-pathnames "imp/" *fixtures*)))
(defun %sym (name) (intern name *proto-package*))

(defun %parse (name &rest keys)
  (apply #'schema-protocol:parse-schema (%fixture name) :format :proto :import-paths (%imp) keys))

(defun %slot (class name)
  (find name (closer-mop:class-slots (schema-protocol:finalize-schema class))
        :key (lambda (s) (schema-protocol:slot-annotation s :proto :name))
        :test #'equal))

(defun %facts (class name) (schema-protocol:slot-annotation (%slot class name) :proto))

(defun %shape (class)
  "Comparable summary: full name and per-field facts."
  (list (schema-protocol:schema-annotation class :proto :full-name)
        (mapcar (lambda (s)
                  (let ((f (schema-protocol:slot-annotation s :proto)))
                    (list (getf f :name) (getf f :number) (getf f :label)
                          (or (getf f :scalar) (getf f :message) (getf f :enum)
                              (getf f :well-known) (getf f :map))
                          (getf f :oneof) (getf f :packed))))
                (closer-mop:class-slots (schema-protocol:finalize-schema class)))))

(deftest registered
  (ok (eq *proto-backend* (schema-protocol::%schema-backend-for :proto))))

(deftest lexer
  (ok (equal '((:ident "a.b") (:symbol #\=) (:int 26) (:int 8) (:symbol #\-) (:float 1.5d0)
               (:string "x\"y") (:float :inf) (:eof nil))
             (mapcar (lambda (tok) (list (first tok) (second tok)))
                     (tokenize (format nil "a.b = 0x1A 010 /* c */ // d~%-1.5 \"x\\\"y\" inf"))))
      "hex, octal, comments, escapes")
  (ok (equal (string (code-char 1)) (second (first (tokenize "'\\x01'"))))))

(deftest proto3-fields
  (let ((place (%parse "geo.proto" :message "Place")))
    (ok (equal "geo.v1.Place" (schema-protocol:schema-annotation place :proto :full-name)))
    (ok (equal '(9 (12 . 14) "old_name") (schema-protocol:schema-annotation place :proto :reserved)))
    (ok (equal "com.example.geo"
               (cdr (assoc "java_package" (schema-protocol:schema-annotation place :proto :file-options)
                           :test #'string=))))
    (let ((d (%facts place "deltas")))
      (ok (equal '(:repeated "sint32" :i32 :zigzag t)
                 (list (getf d :label) (getf d :scalar) (getf d :type) (getf d :encoding) (getf d :packed)))
          "proto3 repeated scalars are packed, buffer-protocol type names"))
    (ok (null (getf (%facts place "weights") :packed)) "[packed = false]")
    (ok (getf (%facts place "palette") :packed) "repeated enums pack too")
    (ok (equal "geo.v1.Color" (getf (%facts place "color") :enum)))
    (ok (equal "geo.v1.Place.LatLng" (getf (%facts place "where") :message)) "nested scope wins")
    (ok (equal '(:key "string" :value "geo.v1.Place.LatLng") (getf (%facts place "aliases") :map)))
    (ok (equal '("kind" "kind") (list (getf (%facts place "city") :oneof)
                                      (getf (%facts place "region_id") :oneof))))
    (ok (equal "google.protobuf.Timestamp" (getf (%facts place "seen") :well-known)))
    (ok (equal "common.Tag" (getf (%facts place "tag") :message)) "import resolved")
    (ok (eq :optional (getf (%facts place "rank") :label)))
    (ok (eq :u32 (getf (%facts (find-proto-class "geo.v1.Place.LatLng") "lat_e7") :type)))
    (testing "shape for schema-protocol"
      (let* ((h (make-hash-table :test #'equal))
             (p (progn (setf (gethash "name" h) "Oslo" (gethash "color" h) "COLOR_RED")
                       (schema-protocol:parse place h))))
        (ok (equal "Oslo" (slot-value p (%sym "NAME"))))
        (ok (eq :color-red (slot-value p (%sym "COLOR"))))))))

(deftest enums
  (%parse "geo.proto")
  (let* ((sym (find-proto-class "geo.v1.Color"))
         (info (proto-enum-info sym)))
    (ok (equal '(("COLOR_UNSPECIFIED" 0 nil) ("COLOR_RED" 1 nil) ("COLOR_CRIMSON" 1 nil) ("COLOR_NEG" -2 nil))
               (getf info :values)))
    (ok (eql 1 (schema-protocol:enum-number sym :color-crimson)))))

(deftest proto2
  (let ((order (%parse "legacy.proto")))
    (ok (eq :required (getf (%facts order "id") :label)))
    (ok (null (getf (%facts order "codes") :packed)) "proto2 repeated: not packed")
    (ok (getf (%facts order "packed_codes") :packed))
    (let ((o (make-instance order :id 1)))
      (ok (equal (format nil "n/a~c\"x\"" #\Tab) (slot-value o (%sym "NOTE"))) "default")
      (ok (eql 1.5d0 (slot-value o (%sym "PRICE"))))
      (ok (eq :status-open (slot-value o (%sym "STATUS")))))
    (ok (getf (%facts order "extra") :group))
    (ok (equal "legacy.Order.Extra" (getf (%facts order "extra") :message)))))

(deftest errors
  (let ((c (handler-case (schema-protocol:parse-schema (format nil "syntax = \"proto3\";~%message A {~%  int32 x = ;~%}")
                                                       :format :proto)
             (proto-schema-error (e) e))))
    (ok (typep c 'proto-schema-error))
    (ok (eql 3 (proto-error-line c))))
  (ok (signals (schema-protocol:parse-schema "syntax=\"proto3\"; message A { Nope x = 1; }" :format :proto)
               'proto-schema-error))
  (ok (signals (schema-protocol:parse-schema "import \"missing.proto\"; message A {}" :format :proto)
               'proto-schema-error)))

(deftest custom-types
  (unwind-protect
       (progn
         (register-proto-type "acme.Money" :lisp-type 'rational :file "acme/money.proto")
         (let ((c (schema-protocol:parse-schema "syntax = \"proto3\"; message Bill { acme.Money total = 1; }"
                                                :format :proto)))
           (ok (equal "acme.Money" (getf (%facts c "total") :well-known)))
           (ok (eq 'rational (closer-mop:slot-definition-type (%slot c "total"))))
           (ok (search "import \"acme/money.proto\";" (emit-proto c)))))
    (unregister-proto-type "acme.Money")))

(defun %protoc-ok-p (text file)
  "protoc accepts TEXT as FILE, or :SKIP when protoc is not installed."
  (let ((protoc (ignore-errors
                 (string-trim '(#\Newline) (uiop:run-program '("sh" "-c" "command -v protoc") :output :string)))))
    (if (or (null protoc) (string= protoc ""))
        :skip
        (let ((dir (uiop:ensure-directory-pathname
                    (format nil "~aspp-~36r/" (namestring (uiop:temporary-directory))
                            (random (expt 36 6) (make-random-state t))))))
          (ensure-directories-exist dir)
          (with-open-file (s (merge-pathnames file dir) :direction :output :if-exists :supersede)
            (write-string text s))
          (multiple-value-bind (out err code)
              (uiop:run-program (list protoc (format nil "-I~a" (namestring dir))
                                      (format nil "-I~a" (namestring (first (%imp))))
                                      "-o/dev/null" (namestring (merge-pathnames file dir)))
                                :ignore-error-status t :error-output :string)
            (declare (ignore out))
            (or (zerop code) (progn (format t "~&protoc: ~a~%" err) nil)))))))

(deftest round-trip
  (dolist (file '("geo.proto" "legacy.proto"))
    (multiple-value-bind (main all) (%parse file)
      (declare (ignore main))
      (let* ((own (remove-if (lambda (c)
                               (or (symbolp c)
                                   (equal "common.Tag" (schema-protocol:schema-annotation c :proto :full-name))))
                             all))
             (text (emit-proto own))
             (before (mapcar #'%shape own)))
        (multiple-value-bind (m2 all2)
            (schema-protocol:parse-schema text :format :proto :import-paths (%imp))
          (declare (ignore m2))
          (ok (equal before (mapcar #'%shape (remove-if (lambda (c)
                                                          (or (symbolp c)
                                                              (equal "common.Tag" (schema-protocol:schema-annotation c :proto :full-name))))
                                                        all2)))
              (format nil "~a: emit → parse keeps fields" file))
          (ok (equal text (emit-proto own)) "stable"))
        (let ((r (%protoc-ok-p text file)))
          (if (eq r :skip)
              (skip "protoc not installed")
              (ok r (format nil "protoc accepts emitted ~a" file))))))))
