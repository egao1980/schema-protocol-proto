(in-package #:schema-protocol-proto/tests)

;;; Review 2026-12-17 (cl-stack#892): imports stay under the import paths
;;; (#12), a failed compile changes nothing (#13), nesting depth is bounded
;;; (#14), the lexer does not use the Lisp reader and interns nothing.

(defun %proto (text &rest keys)
  (apply #'schema-protocol:parse-schema text :format :proto keys))

(defun %seconds (fn)
  (let ((start (get-internal-real-time)))
    (funcall fn)
    (/ (- (get-internal-real-time) start) internal-time-units-per-second)))

(defun %call-with-tree (fn)
  "FN on a fresh directory holding protos/ (import root) and outside/."
  (let ((root (uiop:ensure-directory-pathname
               (merge-pathnames (format nil "sp-proto-~36r/" (random (expt 36 8)))
                                (uiop:temporary-directory)))))
    (unwind-protect
         (flet ((put (rel text)
                  (let ((p (merge-pathnames rel root)))
                    (ensure-directories-exist p)
                    (with-open-file (s p :direction :output :if-exists :supersede)
                      (write-string text s))
                    p)))
           (put "outside/other.proto" "syntax = \"proto3\"; message Outside { int32 a = 1; }")
           (put "outside/secret.txt" "root:x:0:0")
           (put "protos/sub/ok.proto" "syntax = \"proto3\"; package hard.imp; message Ok { int32 a = 1; }")
           (funcall fn root #'put))
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(deftest import-paths-stay-under-the-import-root
  (%call-with-tree
   (lambda (root put)
     (flet ((main (import)
              (funcall put "protos/main.proto"
                       (format nil "syntax = \"proto3\"; import ~s; message Main { int32 x = 1; }"
                               import))))
       (testing "a plain relative import still works"
         (ok (typep (schema-protocol:parse-schema (main "sub/ok.proto") :format :proto)
                    'class)))
       (testing "absolute, .., ~, wild, empty part, device and backslash: refused, no file read"
         (dolist (import (list "../outside/other.proto"
                               "sub/../../outside/other.proto"
                               (namestring (merge-pathnames "outside/other.proto" root))
                               (namestring (merge-pathnames "outside/secret.txt" root))
                               "*.proto" "sub/*.proto" "sub/ok.prot?" "sub/[o]k.proto"
                               "~/other.proto" "./sub/ok.proto" "sub//ok.proto" "sub/"
                               "C:sub/ok.proto" "sub\\ok.proto" ""))
           (let ((c (handler-case (progn (schema-protocol:parse-schema (main import) :format :proto)
                                         :parsed)
                      (error (e) e))))
             (ok (typep c 'proto-schema-error) import)
             (ok (not (search "root:x" (princ-to-string c))) import))))))))

(defun %field-names (class)
  "Proto field names of CLASS's slots."
  (remove nil (mapcar (lambda (s) (schema-protocol:slot-annotation s :proto :name))
                      (schema-protocol:schema-slots (schema-protocol:finalize-schema class)))))

(deftest failed-compile-changes-nothing
  (let ((keep "syntax = \"proto3\"; package hard.atomic; message Keep { int32 a = 1; string b = 2; }"))
    (%proto keep)
    (let ((class (find-proto-class "hard.atomic.Keep"))
          (file-before (find-proto-file "<string>")))
      (ok (equal '("a" "b") (%field-names class)))
      (testing "unknown type in an earlier message"
        (ok (signals (%proto "syntax = \"proto3\"; package hard.atomic;
                              message Bad { NoSuchType x = 1; }
                              message Keep { int32 a = 1; string b = 2; }")
                     'proto-schema-error))
        (ok (eq class (find-proto-class "hard.atomic.Keep")))
        (ok (equal '("a" "b") (%field-names class)))
        (ok (null (find-proto-class "hard.atomic.Bad")))
        (ok (null (find-class (intern "HARD.ATOMIC.BAD" *proto-package*) nil)))
        (ok (eq file-before (find-proto-file "<string>"))))
      (testing "a message that is not there"
        (ok (signals (%proto keep :message "Nope") 'proto-schema-error))
        (ok (equal '("a" "b") (%field-names class)))))))

(defun %nested-messages (n &optional (close t))
  (with-output-to-string (s)
    (dotimes (i n) (write-string "message A{" s))
    (when close (dotimes (i n) (write-string "}" s)))))

(defun %nested-aggregate (n)
  (with-output-to-string (s)
    (write-string "option (x) = " s)
    (dotimes (i n) (write-string "{a " s))
    (dotimes (i n) (write-string "}" s))
    (write-string ";" s)))

(deftest nesting-depth-is-bounded
  (testing "hostile input: the parser's own error, at once"
    (dolist (text (list (%nested-messages 20000 nil)
                        (%nested-messages 20000)
                        (%nested-aggregate 20000)))
      (let (c)
        (ok (< (%seconds (lambda ()
                           (setf c (handler-case (parse-proto text) (error (e) e)))))
               2))
        (ok (typep c 'proto-limit-error))
        (ok (typep c 'proto-schema-error))
        (ok (eq :max-depth (proto-limit-error-limit c)))
        (ok (eql *proto-max-depth* (proto-limit-error-value c))))))
  (testing "the default allows 100 levels"
    (ok (eql 100 *proto-max-depth*))
    (ok (listp (parse-proto (%nested-messages 100))))
    (ok (signals (parse-proto (%nested-messages 101)) 'proto-limit-error)))
  (testing "the keyword, the special and NIL"
    (ok (signals (parse-proto (%nested-messages 3) :max-depth 2) 'proto-limit-error))
    (ok (listp (parse-proto (%nested-messages 3) :max-depth 3)))
    (ok (listp (parse-proto (%nested-messages 150) :max-depth nil)))
    (let ((*proto-max-depth* 2))
      (ok (signals (parse-proto (%nested-messages 3)) 'proto-limit-error))
      (ok (signals (%proto (%nested-messages 3)) 'proto-limit-error)))
    (ok (signals (%proto (%nested-messages 3) :max-depth 2) 'proto-limit-error)))
  (testing "use-value: the value in place of the block, parsing goes on after it"
    (let ((file (handler-bind ((proto-limit-error (lambda (c) (use-value nil c))))
                  (parse-proto "message A { message B { message C { int32 z = 1; } } int32 y = 2; }"
                               :max-depth 2))))
      (let* ((a (first (getf file :messages)))
             (b (first (getf a :messages))))
        (ok (equal "B" (getf b :name)))
        (ok (null (getf b :messages)))
        (ok (equal '("y") (mapcar (lambda (f) (getf f :name)) (getf a :fields))))))))

(deftest field-number-scope
  ;; The same boundaries and collisions were checked with protoc 37.
  (flet ((message (fields)
           (parse-proto (format nil "syntax = \"proto3\"; message M { ~a }" fields))))
    (dolist (number '(-1 0 19000 19999 536870912))
      (ok (signals (message (format nil "int32 a = ~d;" number)) 'proto-schema-error)))
    (dolist (number '(1 18999 20000 536870911))
      (ok (message (format nil "int32 a = ~d;" number))))
    (dolist (field '("int32 b = 1;"
                     "map<string, int32> b = 1;"
                     "oneof c { int32 b = 1; }"))
      (ok (signals (message (concatenate 'string "int32 a = 1; " field))
                   'proto-schema-error)))
    (ok (message "int32 a = 1; message N { int32 b = 1; }")))
  (ok (signals (parse-proto "extend M { optional int32 bad = 0; }")
               'proto-schema-error)))

(deftest unicode-escape-range
  (ok (string= "A" (second (first (tokenize "\"\\U00000041\"")))))
  (dolist (literal '("\"\\U00110000\"" "\"\\UFFFFFFFF\""))
    (ok (signals (tokenize literal) 'proto-schema-error))))

(deftest lexer-does-not-read-or-intern
  (testing "*read-base* does not change float literals"
    (let ((*read-base* 16))
      (ok (eql 100000d0 (second (first (tokenize "1e5")))))
      (ok (eql 1.5d0 (second (first (tokenize "1.5")))))))
  (testing "floats: exact, overflow is an error, underflow is zero"
    (ok (eql 0.1d0 (second (first (tokenize "0.1")))))
    (ok (eql 1.7976931348623157d308 (second (first (tokenize "1.7976931348623157e308")))))
    (ok (eql 5d-324 (second (first (tokenize "4.9406564584124654e-324")))))
    (ok (eql 0d0 (second (first (tokenize "1e-999999999")))))
    (ok (signals (tokenize "1e999999999") 'proto-schema-error))
    (ok (signals (tokenize "1e400") 'proto-schema-error))
    (ok (< (%seconds (lambda ()
                       (handler-case
                           (tokenize (concatenate 'string "1" (make-string 50000 :initial-element #\0)
                                                  ".5e-3"))
                         (proto-schema-error () nil))))
           2)))
  (testing "identifiers from the input are not interned"
    (parse-proto "syntax = \"proto2\"; message M { optional int32 zzNeverInterned_q7 = 1 [zzOptQ7 = zzIdentQ7]; }")
    (dolist (name '("ZZNEVERINTERNED_Q7" "zzNeverInterned_q7" "ZZOPTQ7" "ZZIDENTQ7" "zzIdentQ7"))
      (ok (null (find-symbol name :keyword)) name)
      (ok (null (find-symbol name *proto-package*)) name))))

(defun %ref-fixture (name)
  "A frozen reference list from tests/fixtures/ref/ (see its generators)."
  (with-open-file (in (%fixture (concatenate 'string "ref/" name)))
    (with-standard-io-syntax
        (let ((*read-eval* nil)) (read in)))))

(deftest float-literals-match-java
  ;; ref/floats.sexp: java.lang.Double.parseDouble (ref/GenFloats.java)
  (let* ((vectors (%ref-fixture "floats.sexp"))
         (agree (loop for (literal . expected) in vectors
                      for token = (handler-case (first (tokenize literal))
                                    (proto-schema-error () :error))
                      for ours = (if (eq token :error)
                                     :error
                                     (ldb (byte 64 0)
                                          (float-features:double-float-bits (second token))))
                      count (eql ours expected))))
    (ok (= agree (length vectors))
        (format nil "~d of ~d float literals agree with Java" agree (length vectors)))))

(deftest imports-match-protoc
  ;; ref/imports.sexp: protoc accepts or refuses each import (ref/gen-imports.sh)
  (%call-with-tree
   (lambda (root put)
     (let* ((vectors (%ref-fixture "imports.sexp"))
            (abs (string-right-trim "/" (namestring root)))
            (agree
              (loop for (import . expected) in vectors
                    for real = (if (eql 0 (search "ABS" import))
                                   (concatenate 'string abs (subseq import 3))
                                   import)
                    for ours = (progn
                                 (funcall put "protos/main.proto"
                                          (format nil "syntax = \"proto3\"; import ~s; message Main { int32 x = 1; }"
                                                  real))
                                 (handler-case
                                     (progn (schema-protocol:parse-schema
                                             (merge-pathnames "protos/main.proto" root) :format :proto)
                                       :accept)
                                   (proto-schema-error () :refuse)))
                    count (eq ours expected))))
       (ok (= agree (length vectors))
           (format nil "~d of ~d imports agree with protoc" agree (length vectors)))))))

(deftest default-values-are-public
  ;; protobuf-backend-cl-protobufs builds its defaults with this (no internals)
  (ok (eq t (proto-default-value :true '(:scalar "bool"))))
  (ok (null (proto-default-value :false '(:scalar "bool"))))
  (ok (eq :green (proto-default-value '(:ident "GREEN") '(:enum "x.Color"))))
  (ok (eq :green (proto-default-value "GREEN" '(:enum "x.Color"))))
  (ok (equalp #(97 98) (proto-default-value "ab" '(:scalar "bytes"))))
  (ok (eql 2d0 (proto-default-value 2 '(:scalar "double"))))
  (ok (float-features:float-infinity-p (proto-default-value :-inf '(:scalar "double"))))
  (ok (eql 7 (proto-default-value 7 '(:scalar "int32"))))
  (%parse "legacy.proto")
  (let ((slot (%slot (find-proto-class "legacy.Limits") "hi")))
    (ok (eql (funcall (closer-mop:slot-definition-initfunction slot))
             (proto-default-value (cdr (assoc "default" (getf (schema-protocol:slot-annotation slot :proto) :options)
                                              :test #'string=))
                                  (schema-protocol:slot-annotation slot :proto))))))

(deftest no-internals-of-other-systems
  ;; Public interface only: no PKG::NAME for a package of another system.
  (let ((own (list (find-package '#:schema-protocol-proto)
                   (find-package '#:schema-protocol-proto.messages)
                   (find-package '#:schema-protocol-proto/tests)))
        (hits '()))
    (dolist (file (append (directory (asdf:system-relative-pathname "schema-protocol-proto" "src/*.lisp"))
                          (directory (asdf:system-relative-pathname "schema-protocol-proto" "tests/*.lisp"))))
      (with-open-file (in file)
        (loop for line = (read-line in nil) while line
              for code = (subseq line 0 (or (position #\; line) (length line)))
              do (loop for pos = (search "::" code) then (search "::" code :start2 (+ pos 2))
                       while pos
                       do (let* ((start (or (position-if-not
                                             (lambda (c) (or (alphanumericp c) (find c "-./%*+")))
                                             code :end pos :from-end t)
                                            -1))
                                 (name (subseq code (1+ start) pos))
                                 (package (and (plusp (length name)) (find-package (string-upcase name)))))
                            (when (and package (not (member package own)))
                              (push (format nil "~a: ~a" (file-namestring file) (string-trim " " line))
                                    hits)))))))
    (ok (null hits) (format nil "~{~a~^; ~}" hits))))
