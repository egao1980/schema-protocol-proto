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
  (dolist (file '("geo.proto" "legacy.proto" "scope.proto"))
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

;;; protoc gold: tests/fixtures/*.golden.sexp come from protoc's own
;;; descriptors (tools/golden.py), so CI checks against protoc without it.

(defun %golden (file)
  (with-open-file (s (%fixture (format nil "~a.golden.sexp" (pathname-name file))))
    (let ((*read-eval* nil) (*package* (find-package '#:schema-protocol-proto/tests)))
      (read s))))

(defun %field-row (f)
  (let ((label (getf f :label)))
    (list (getf f :name) (getf f :number)
          (and label (string-downcase (symbol-name label)))
          (cond ((getf f :map) "map")
                ((getf f :group) "group")
                ((or (getf f :message) (getf f :well-known)) "message")
                ((getf f :enum) "enum")
                (t (getf f :scalar)))
          (cond ((getf f :map) (list (getf (getf f :map) :key) (getf (getf f :map) :value)))
                (t (or (getf f :message) (getf f :well-known) (getf f :enum))))
          (getf f :oneof)
          (and (getf f :packed) t))))

(defun %ours (all file)
  "Golden-shaped facts for the classes and enums in ALL that came from FILE."
  (flet ((by-name (rows) (sort (copy-list rows) #'string< :key #'first)))
    (list :messages
          (by-name
           (loop for c in all
                 unless (or (symbolp c)
                            (not (equal file (schema-protocol:schema-annotation c :proto :file))))
                   collect (list (schema-protocol:schema-annotation c :proto :full-name)
                                 (loop for s in (closer-mop:class-slots (schema-protocol:finalize-schema c))
                                       for f = (schema-protocol:slot-annotation s :proto)
                                       when f collect (%field-row f)))))
          :enums
          (by-name
           (loop for e in all
                 when (and (symbolp e) (equal file (getf (proto-enum-info e) :file)))
                   collect (let ((info (proto-enum-info e)))
                             (list (getf info :full-name)
                                   (mapcar (lambda (v) (list (first v) (second v))) (getf info :values))))))
          :extensions
          (by-name
           (loop for ext in (append (getf (find-proto-file file) :extends)
                                    (loop for c in all
                                          when (and (not (symbolp c))
                                                    (equal file (schema-protocol:schema-annotation c :proto :file)))
                                            append (schema-protocol:schema-annotation c :proto :extends)))
                 append (loop for f in (getf ext :fields)
                              collect (destructuring-bind (name number label kind ref &rest more) (%field-row f)
                                        (declare (ignore name more))
                                        (list (getf f :full-name) number label kind ref (getf ext :extendee))))))
          :services
          (loop for svc in (getf (find-proto-file file) :services)
                collect (list (getf svc :full-name)
                              (loop for m in (getf svc :methods)
                                    collect (list (getf m :name) (getf m :input) (getf m :output)
                                                  (getf m :input-stream) (getf m :output-stream))))))))

(defun %gold-sorted (gold)
  (list :messages (sort (copy-list (getf gold :messages)) #'string< :key #'first)
        :enums (sort (copy-list (getf gold :enums)) #'string< :key #'first)
        :extensions (sort (copy-list (getf gold :extensions)) #'string< :key #'first)
        :services (getf gold :services)))

(deftest matches-protoc
  (dolist (file '("geo.proto" "legacy.proto" "scope.proto" "options.proto"))
    (let ((gold (%gold-sorted (%golden file))))
      (multiple-value-bind (main all) (%parse file)
        (declare (ignore main))
        (ok (equal gold (%ours all file)) (format nil "~a: parse = protoc" file))
        (let ((text (emit-proto file)))
          (let ((r (%protoc-ok-p text file)))
            (if (eq r :skip)
                (skip "protoc not installed")
                (ok r (format nil "protoc accepts the emitted file ~a" file))))
          (multiple-value-bind (m2 all2)
              (schema-protocol:parse-schema text :format :proto :import-paths (%imp))
            (declare (ignore m2))
            (ok (equal gold (%ours all2 "<string>")) (format nil "~a: emit → parse = protoc" file))))))))

(deftest scoping-errors
  (testing "a compound name commits to the first scope that has its head (protoc)"
    (ok (signals (schema-protocol:parse-schema
                  "syntax = \"proto3\"; message A { message B {} }
                   message C { message A {} A.B f = 1; }" :format :proto)
                 'proto-schema-error)))
  (ok (signals (schema-protocol:parse-schema
                "syntax = \"proto3\"; message M { reserved 1, \"x\"; }" :format :proto)
               'proto-schema-error)
      "numbers and names in one reserved statement"))

(deftest aggregate-options
  (let* ((c (%parse "options.proto" :message "Guarded"))
         (rule (cdr (assoc "(rule)" (getf (%facts c "name") :options) :test #'string=))))
    (ok (equal '(:message ("expr" . "len > 0") ("codes" :list 1 -2)
                 ("nested" :message ("expr" . "x")) ("level" :ident "LEVEL_HIGH"))
               rule))
    (ok (equal '(("(rule).expr" . "n >= 0") ("deprecated" . :true)) (getf (%facts c "n") :options)))
    (ok (equal '(("(tag)" . "g\"q")) (schema-protocol:schema-annotation c :proto :options)))
    (ok (equal '(:ident "CODE_SIZE")
               (cdr (assoc "optimize_for" (schema-protocol:schema-annotation c :proto :file-options)
                           :test #'string=))))
    (let ((text (emit-proto c)))
      (ok (search "[(rule) = { expr: \"len > 0\" codes: [1, -2] nested { expr: \"x\" } level: LEVEL_HIGH }]" text))
      (ok (search "option optimize_for = CODE_SIZE;" text))
      (ok (equal rule (cdr (assoc "(rule)" (getf (%facts (schema-protocol:parse-schema text :format :proto :message "Guarded") "name") :options)
                                  :test #'string=)))
          "aggregate survives emit → parse"))))

(deftest float-special-defaults
  (%parse "legacy.proto")
  (let ((o (make-instance (find-proto-class "legacy.Limits"))))
    (ok (float-features:float-infinity-p (slot-value o (%sym "HI"))))
    (ok (plusp (slot-value o (%sym "HI"))))
    (ok (minusp (slot-value o (%sym "LO"))))
    (ok (float-features:float-nan-p (slot-value o (%sym "UNKNOWN"))))
    (ok (search "[default = -inf]" (emit-proto (find-proto-class "legacy.Limits"))))))

(deftest extension-ranges
  (let ((order (%parse "legacy.proto" :message "Order")))
    (ok (equal '((((100 . :max)) nil))
               (schema-protocol:schema-annotation order :proto :extension-ranges)))))

(deftest file-types-and-names
  (%parse "geo.proto")
  (ok (equal '((:enum . "geo.v1.Color") (:message . "geo.v1.Place") (:message . "geo.v1.Place.LatLng"))
             (getf (find-proto-file "geo.proto") :types)))
  (ok (equal "GEO.V1.HTTP-SERVER" (proto-lisp-name "geo.v1.HTTPServer")))
  (ok (equal "LAT-LNG-VALUE" (proto-lisp-name "latLng_value")))
  (ok (equal "latE7" (proto-json-name "lat_e7")))
  (ok (equal "regionId" (proto-json-name "region_id"))))

(defun %oneof-table (&rest kvs)
  (let ((h (make-hash-table :test #'equal)))
    (loop for (k v) on kvs by #'cddr do (setf (gethash k h) v))
    h))

(defun %oneof-issues (class &rest kvs)
  "Issues PARSE signals for the table KVS, or :OK when it parses."
  (handler-case (progn (schema-protocol:parse class (apply #'%oneof-table kvs)) :ok)
    (schema-protocol:schema-validation-error (e)
      (schema-protocol:schema-validation-error-issues e))))

(deftest oneof-at-most-one
  (dolist (syntax '("proto3" "proto2"))
    (let* ((full (format nil "oneofs.~a.Pay" syntax))
           (class (schema-protocol:parse-schema
                   (format nil "syntax = ~s; package oneofs.~a;
message Pay { oneof pay { string card = 1; string voucher = 2; int32 points = 3; }
              optional string note = 4; }" syntax syntax)
                   :format :proto :message "Pay")))
      (ok (eq class (find-proto-class full)))
      (ok (typep (make-instance class) 'proto-message))
      (ok (eq :ok (%oneof-issues class)) (format nil "~a: no member" syntax))
      (ok (eq :ok (%oneof-issues class "card" "t" "note" "n")) (format nil "~a: one member" syntax))
      (let ((issues (%oneof-issues class "card" "t" "voucher" "v")))
        (ok (and (listp issues) (= 1 (length issues))) (format nil "~a: two members" syntax))
        (when (listp issues)
          (ok (equal '("voucher") (schema-protocol:schema-issue-path (first issues))))
          (ok (search "oneof pay" (schema-protocol:schema-issue-message (first issues))))
          (ok (search "card" (schema-protocol:schema-issue-message (first issues))))))
      (let ((issues (%oneof-issues class "card" "t" "voucher" "v" "points" 3)))
        (ok (equal '(("voucher") ("points"))
                   (and (listp issues) (mapcar #'schema-protocol:schema-issue-path issues)))
            (format nil "~a: each extra member is an issue" syntax)))
      (let ((o (make-instance class)))
        (setf (slot-value o (%sym "CARD")) "t" (slot-value o (%sym "POINTS")) 1)
        (ok (signals (schema-protocol:validate class o) 'schema-protocol:schema-validation-error)
            (format nil "~a: validate checks instances too" syntax))))))

(defun %hash-keys (table)
  (sort (loop for k being the hash-keys of table collect k) #'string<))

(deftest oneof-presence-not-value
  ;; #9: a member counts as set when present, even false / 0 / its default.
  (let ((p3 (schema-protocol:parse-schema
             "syntax = \"proto3\"; package oneofs.presence3;
message Opt { oneof pick { bool flag = 1; int32 other = 2; string label = 3; } }"
             :format :proto :message "Opt"))
        (p2 (schema-protocol:parse-schema
             "syntax = \"proto2\"; package oneofs.presence2;
message Opt { oneof pick { int32 level = 1 [default = 7]; string label = 2; } }"
             :format :proto :message "Opt")))
    (ok (listp (%oneof-issues p3 "flag" nil "other" 1)) "false + other member: error")
    (ok (eq :ok (%oneof-issues p3 "flag" nil)) "false alone: ok")
    (ok (eq :ok (%oneof-issues p3 "other" 0)) "0 alone: ok")
    (let ((issues (%oneof-issues p3 "other" 0 "label" "")))
      (ok (and (listp issues) (= 1 (length issues))) "proto3 zero values: both members set"))
    (ok (listp (%oneof-issues p3 "other" 0 "flag" t)) "proto3 int 0 + another: error")
    (ok (listp (%oneof-issues p2 "level" 7 "label" "x")) "proto2 default value + another: error")
    (ok (eq :ok (%oneof-issues p2 "level" 7)) "proto2 default value alone: ok")
    (let ((o (schema-protocol:parse p3 (%oneof-table "flag" nil))))
      (ok (equal '("flag") (%hash-keys (schema-protocol:dump o)))
          "dump keeps the false member, drops absent ones"))
    (ok (signals (schema-protocol:validate p3 (make-instance p3 :flag nil :other 1))
          'schema-protocol:schema-validation-error)
        "make-instance :flag nil counts as set")
    (ok (not (slot-boundp (make-instance p2) (intern "LEVEL" (symbol-package (class-name p2)))))
        "proto2 oneof member with [default] starts unbound")))
