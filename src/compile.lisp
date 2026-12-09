(in-package #:schema-protocol-proto)

;;; Parsed file plists → schema classes and enums.
;;; Class name: the full proto name in Lisp case ("geo.v1.LatLng" →
;;; GEO.V1.LAT-LNG) in PACKAGE. Facts protobuf needs go in :proto annotations:
;;;   slot:  (:name "lat_lng" :number 2 :label :repeated :scalar "sint32"
;;;           :type :i32 :encoding :zigzag :packed t :oneof "kind"
;;;           :message "geo.v1.Point" | :enum "geo.v1.Color" | :well-known "google.protobuf.Timestamp"
;;;           :map (:key "string" :value "geo.v1.Point") :group t :options alist)
;;;   class: (:full-name "geo.v1.LatLng" :name "LatLng" :parent nil|"geo.v1.Outer"
;;;           :package "geo.v1" :syntax "proto3" :edition nil :file "geo.proto"
;;;           :oneofs ("kind") :reserved (…) :options alist)
;;; Enums: schema-protocol enums (members :RED …) plus *PROTO-ENUMS* for
;;; the proto facts (schema enums carry no annotations).

(defvar *proto-enums* (make-hash-table :test #'eq)
  "Enum symbol → (:full-name :name :parent :package :values ((\"RED\" 1 opts) …) :reserved :options).")

(defvar *proto-files* (make-hash-table :test #'equal)
  "File name → (:name :package :syntax :edition :imports :options :messages :enums
:types :extends :services) for every parsed file. Messages / enums are the
top-level full names; :TYPES is every message and enum, nested ones included,
as ((:message . full-name) (:enum . full-name) …) in declaration order.")

(defvar *proto-classes* (make-hash-table :test #'equal)
  "Full proto name → schema class or enum symbol, for every parsed type.")

(defclass proto-message ()
  ()
  (:documentation "Mixin on every class made from a .proto. A plain class (not a
schema-class), so schema emitters walking schema superclasses don't see it."))

(defun %oneof-member-set-p (object slot)
  "A member is set when its slot is bound, whatever the value (false, 0, \"\"
and its [default] count). Oneof member slots have no initform, so an absent
member stays unbound; unset one with SLOT-MAKUNBOUND."
  (slot-boundp object (closer-mop:slot-definition-name slot)))

(defmethod schema-protocol:validate-object :after ((object proto-message))
  "Protobuf oneof rule: at most one member of each oneof is set. Each extra
member is an issue at its own field path, naming the oneof."
  (let* ((class (class-of object))
         (slots (schema-protocol:schema-slots class)))
    (dolist (oneof (schema-protocol:schema-annotation class :proto :oneofs))
      (let ((set (loop for slot in slots
                       when (and (equal oneof (schema-protocol:slot-annotation slot :proto :oneof))
                                 (%oneof-member-set-p object slot))
                         collect (cons (schema-protocol:slot-wire-key slot class)
                                       (slot-value object (closer-mop:slot-definition-name slot))))))
        (loop for (key . value) in (rest set)
              do (schema-protocol:schema-issue
                  (list key)
                  (format nil "oneof ~a allows one member: ~a is already set" oneof (car (first set)))
                  :value value))))))

(defun %lisp-case (name)
  "\"latLng_value\" → \"LAT-LNG-VALUE\"; \"HTTPServer\" → \"HTTP-SERVER\"."
  (with-output-to-string (s)
    (loop for i from 0 below (length name)
          for c = (char name i)
          for prev = (and (> i 0) (char name (1- i)))
          for next = (and (< (1+ i) (length name)) (char name (1+ i)))
          do (cond
               ((char= c #\_) (write-char #\- s))
               ((and (upper-case-p c) prev (char/= prev #\_)
                     (or (lower-case-p prev) (digit-char-p prev)
                         (and (upper-case-p prev) next (lower-case-p next))))
                (write-char #\- s) (write-char c s))
               (t (write-char (char-upcase c) s))))))

(defun %type-symbol (full-name package)
  (intern (format nil "~{~a~^.~}" (mapcar #'%lisp-case (%split-dots full-name))) package))

(defun %split-dots (name)
  (loop with start = 0
        for pos = (position #\. name :start start)
        collect (subseq name start pos)
        while pos do (setf start (1+ pos))))

(defun %join (prefix name)
  (if (or (null prefix) (string= prefix "")) name (format nil "~a.~a" prefix name)))

;;; Scope walk -------------------------------------------------------------

(defun %walk (file fn)
  "Call FN with (kind full-name node parent-full-name) for each message / enum."
  (let ((package (getf file :package)))
    (labels ((msg (node parent)
               (let ((full (%join (or parent package) (getf node :name))))
                 (funcall fn :message full node parent)
                 (dolist (e (getf node :enums))
                   (funcall fn :enum (%join full (getf e :name)) e full))
                 (dolist (m (getf node :messages)) (msg m full)))))
      (dolist (e (getf file :enums))
        (funcall fn :enum (%join package (getf e :name)) e nil))
      (dolist (m (getf file :messages)) (msg m nil)))))

(defun %resolve (ref scope types)
  "Type REF seen in SCOPE (a message full name) → (kind . full-name), as
protoc's DescriptorBuilder::LookupSymbol does it: look the first component
of REF up in SCOPE, then each enclosing scope. A compound REF commits to the
first scope where that component is a message, enum or package (no fallback
further out); a simple one skips matches that are not types."
  (if (char= (char ref 0) #\.)
      (let* ((name (subseq ref 1)) (hit (gethash name types)))
        (and (member hit '(:message :enum :custom)) (cons hit name)))
      (let* ((dot (position #\. ref))
             (head (if dot (subseq ref 0 dot) ref))
             (parts (and scope (%split-dots scope))))
        (loop
          (let* ((prefix (format nil "~{~a~^.~}" parts))
                 (hit (gethash (%join prefix head) types)))
            (cond
              ((null hit))
              ((not dot)
               (when (member hit '(:message :enum :custom))
                 (return (cons hit (%join prefix head)))))
              ((member hit '(:message :enum :package))
               (let* ((full (%join prefix ref))
                      (found (gethash full types)))
                 (return (and (member found '(:message :enum :custom)) (cons found full)))))))
          (when (null parts) (return nil))
          (setf parts (butlast parts))))))

;;; Imports ----------------------------------------------------------------

(defun %find-import (path import-paths)
  (loop for dir in import-paths
        for candidate = (merge-pathnames path (uiop:ensure-directory-pathname dir))
        when (probe-file candidate) return candidate))

(defun %load-files (text name import-paths)
  "Parse TEXT and its imports, depth first. → list of (name . file-plist), main last."
  (let ((seen (make-hash-table :test #'equal)) (out '()))
    (labels ((visit (text name)
               (setf (gethash name seen) t)
               (let ((file (let ((*proto-file* name)) (parse-proto text))))
                 (dolist (imp (getf file :imports))
                   (let ((path (car imp)))
                     (unless (gethash path seen)
                       (let ((found (%find-import path import-paths)))
                         (cond
                           (found (visit (uiop:read-file-string found) path))
                           ((eq (cdr imp) :weak))
                           ((and (> (length path) 16) (string= "google/protobuf/" path :end2 16)))
                           (t (let ((*proto-file* name))
                                (%proto-error nil nil "import ~s not found in ~s" path import-paths))))))))
                 (push (cons name file) out))))
      (visit text name))
    (nreverse out)))

;;; Compile ----------------------------------------------------------------

(defun compile-proto (text &key (name "<string>") import-paths (package *proto-package*) message)
  "TEXT (.proto source) → the schema class of MESSAGE (a simple or full name;
default the first top-level message of the main file), and as second value
the list of every class and enum symbol defined (imports included)."
  (let* ((files (%load-files text name import-paths))
         (types (make-hash-table :test #'equal))
         (defined '()))
    ;; pass 1: names, shells, enums. Packages and registered custom types
    ;; join the lookup table so names resolve as protoc resolves them.
    (flet ((add-packages (name)
             (let ((parts (%split-dots name)))
               (loop for i from 1 to (length parts)
                     for pkg = (format nil "~{~a~^.~}" (subseq parts 0 i))
                     do (unless (gethash pkg types) (setf (gethash pkg types) :package))))))
      (maphash (lambda (name pt)
                 (declare (ignore pt))
                 (let ((dot (position #\. name :from-end t)))
                   (when dot (add-packages (subseq name 0 dot))))
                 (setf (gethash name types) :custom))
               *proto-types*)
      (dolist (entry files)
        (let ((pkg (getf (cdr entry) :package)))
          (when pkg (add-packages pkg)))))
    (dolist (entry files)
      (%walk (cdr entry)
             (lambda (kind full node parent)
               (declare (ignore node parent))
               (when (member (gethash full types) '(:message :enum))
                 (%proto-error nil nil "~a defined twice" full))
               (setf (gethash full types) kind))))
    (dolist (entry files)
      (let ((file (cdr entry)))
        (%walk file
               (lambda (kind full node parent)
                 (let ((sym (%type-symbol full package)))
                   (ecase kind
                     (:enum (%define-enum sym full node parent file (car entry)))
                     (:message
                      (closer-mop:ensure-class
                       sym :metaclass (find-class 'schema-protocol:schema-class)
                           :direct-superclasses (list (find-class 'schema-protocol:schema-object) (find-class 'proto-message))
                           :direct-slots '())))
                   (setf (gethash full *proto-classes*) (if (eq kind :enum) sym (find-class sym)))
                   (push (if (eq kind :enum) sym (find-class sym)) defined))))))
    ;; pass 2: slots
    (dolist (entry files)
      (let ((file (cdr entry)) (*proto-file* (car entry)))
        (%walk file
               (lambda (kind full node parent)
                 (when (eq kind :message)
                   (%define-message (%type-symbol full package) full node parent file
                                    (car entry) types package))))
        (let ((pkg (getf file :package)))
          (setf (gethash (car entry) *proto-files*)
                (list :name (car entry) :package pkg :syntax (getf file :syntax)
                      :edition (getf file :edition) :imports (getf file :imports)
                      :options (getf file :options)
                      :messages (mapcar (lambda (m) (%join pkg (getf m :name))) (getf file :messages))
                      :enums (mapcar (lambda (e) (%join pkg (getf e :name))) (getf file :enums))
                      :types (let ((all '()))
                               (%walk file (lambda (kind full node parent)
                                             (declare (ignore node parent))
                                             (push (cons kind full) all)))
                               (nreverse all))
                      :extends (%resolve-extends (getf file :extends) pkg file types package)
                      :services (mapcar (lambda (svc) (%resolve-service svc pkg types))
                                        (getf file :services)))))))
    (let* ((main (cdr (car (last files))))
           (pick (cond
                   (message
                    (or (gethash message *proto-classes*)
                        (gethash (%join (getf main :package) message) *proto-classes*)
                        (%proto-error nil nil "no message ~s" message)))
                   ((getf main :messages)
                    (gethash (%join (getf main :package) (getf (first (getf main :messages)) :name))
                             *proto-classes*)))))
      (values pick (nreverse defined)))))

(defun %define-enum (sym full node parent file file-name)
  (schema-protocol:register-enum
   sym (mapcar (lambda (v) (list (intern (%lisp-case (first v)) :keyword) (second v)
                                    :aliases (list (first v))))
               (getf node :values)))
  (setf (gethash sym *proto-enums*)
        (list :full-name full :name (getf node :name) :parent parent
              :package (getf file :package) :file file-name :values (getf node :values)
              :reserved (getf node :reserved) :options (getf node :options))))

(defun %option (options name)
  (cdr (assoc name options :test #'string=)))

(defun %packed-p (field scalar file)
  "Repeated numeric fields: packed by default from proto3 / editions on."
  (let ((opt (%option (getf field :options) "packed")))
    (and (eq (getf field :label) :repeated)
         scalar
         (not (member (first scalar) '("string" "bytes") :test #'string=))
         (case opt
           (:true t)
           (:false nil)
           (t (not (equal (getf file :syntax) "proto2")))))))

(defun %field-type (ref scope types package)
  "REF → (values lisp-type annotation-plist)."
  (let ((scalar (scalar-info ref)))
    (if scalar
        (destructuring-bind (name lisp buffer encoding) scalar
          (values lisp (append (list :scalar name)
                               (when buffer (list :type buffer))
                               (list :encoding encoding))))
        (let ((hit (%resolve ref scope types)))
          (cond
            ((eq (car hit) :message)
             (values (%type-symbol (cdr hit) package)
                     (list :message (cdr hit) :encoding :bytes)))
            ((eq (car hit) :enum)
             (values (%type-symbol (cdr hit) package)
                     (list :enum (cdr hit) :type :i32 :encoding :varint)))
            ((eq (car hit) :custom)
             (values (proto-type-lisp-type (find-proto-type (cdr hit)))
                     (list :well-known (cdr hit) :encoding :bytes)))
            (t (%proto-error nil nil "unknown type ~s in ~a" ref scope)))))))

(defun %define-message (sym full node parent file file-name types package)
  (let ((slots
          (loop for field in (getf node :fields)
                collect (%field-slot field full file types package))))
    (closer-mop:ensure-class
     sym :metaclass (find-class 'schema-protocol:schema-class)
         :direct-superclasses (list (find-class 'schema-protocol:schema-object) (find-class 'proto-message))
         :direct-slots slots
         :extra :ignore
         :annotations
         (list :proto (list :full-name full :name (getf node :name) :parent parent
                            :package (getf file :package) :syntax (getf file :syntax)
                            :edition (getf file :edition) :file file-name
                            :file-options (getf file :options)
                            :extends (%resolve-extends (getf node :extends) full file types package)
                            :oneofs (getf node :oneofs) :reserved (getf node :reserved)
                            :extension-ranges (getf node :extension-ranges)
                            :options (getf node :options))))))

(defun %field-slot (field scope file types package)
  (let* ((name (getf field :name))
         (sym (intern (%lisp-case name) package))
         (label (getf field :label))
         (map (getf field :map))
         (lisp-type nil)
         (facts nil))
    (cond
      (map
       (multiple-value-bind (vtype vfacts) (%field-type (cdr map) scope types package)
         (declare (ignore vtype))
         (setf lisp-type 'hash-table
               facts (list :map (list :key (car map)
                                      :value (or (getf vfacts :message) (getf vfacts :enum)
                                                 (getf vfacts :well-known) (getf vfacts :scalar)))
                           :encoding :bytes))))
      (t
       (multiple-value-bind (type more) (%field-type (getf field :type) scope types package)
         (setf lisp-type (if (eq label :repeated) `(vector ,type) type)
               facts more))))
    (let ((packed (%packed-p field (and (getf facts :scalar)
                                        (scalar-info (getf facts :scalar)))
                             file))
          (default (%option (getf field :options) "default"))
          (required (eq label :required)))
      (when (and (eq label :repeated) (getf facts :enum) (not map))
        (setf packed (case (%option (getf field :options) "packed")
                       (:true t) (:false nil)
                       (t (not (equal (getf file :syntax) "proto2"))))))
      (append
       (list :name sym
             :type lisp-type
             :initargs (list (intern (symbol-name sym) :keyword))
             :readers (list sym)
             :writers (list `(setf ,sym))
             :key name
             :required required
             :optional (not required)
             :annotations
             (list :proto (append (list :name name :number (getf field :number) :label label)
                                  facts
                                  (when packed (list :packed t))
                                  (when (getf field :oneof) (list :oneof (getf field :oneof)))
                                  (when (getf field :group) (list :group t))
                                  (when (getf field :options) (list :options (getf field :options))))))
       ;; Oneof members get no initform: unbound = absent (see %ONEOF-MEMBER-SET-P).
       ;; Their [default] stays in the :options annotation.
       (when (and default (not (getf field :oneof)))
         (list :initform (%default-value default facts)
               :initfunction (let ((v (%default-value default facts))) (lambda () v))))))))

(defun %default-value (default facts)
  (cond
    ((eq default :true) t)
    ((eq default :false) nil)
    ((getf facts :enum) (intern (%lisp-case (if (consp default) (second default) default)) :keyword))
    ((and (equal (getf facts :scalar) "bytes") (stringp default))
     (map '(vector (integer 0 255)) #'char-code default))
    ((and (member (getf facts :scalar) '("float" "double") :test #'equal) (integerp default))
     (coerce default 'double-float))
    ((eq default :inf) float-features:double-float-positive-infinity)
    ((eq default :-inf) float-features:double-float-negative-infinity)
    ((eq default :nan) float-features:double-float-nan)
    (t default)))


;;; Extensions and services ----------------------------------------------

(defun %resolve-or-keep (ref scope types)
  "Full name of REF from SCOPE; a name nothing defines (an extendee in an
unread import such as google/protobuf/descriptor.proto) stays as written."
  (let ((hit (%resolve ref scope types)))
    (if hit (cdr hit) (string-left-trim "." ref))))

(defun %resolve-extends (extends scope file types package)
  "Parsed extend blocks → ((:extendee full :scope SCOPE :fields (facts …)) …).
Field facts are as in slot annotations, plus :full-name."
  (loop for ext in extends
        collect (list :extendee (%resolve-or-keep (getf ext :extendee) scope types)
                      :scope scope
                      :fields
                      (loop for field in (getf ext :fields)
                            collect (multiple-value-bind (lisp facts)
                                        (%field-type (getf field :type) scope types package)
                                      (declare (ignore lisp))
                                      (append (list :name (getf field :name)
                                                    :full-name (%join scope (getf field :name))
                                                    :number (getf field :number)
                                                    :label (getf field :label))
                                              facts
                                              (when (%packed-p field (and (getf facts :scalar)
                                                                          (scalar-info (getf facts :scalar)))
                                                               file)
                                                (list :packed t))
                                              (when (getf field :options)
                                                (list :options (getf field :options)))))))))

(defun %resolve-service (svc scope types)
  (list :name (getf svc :name) :full-name (%join scope (getf svc :name))
        :options (getf svc :options)
        :methods (loop for m in (getf svc :methods)
                       collect (flet ((ref (name)
                                        (let ((hit (%resolve name scope types)))
                                          (unless (member (car hit) '(:message :custom))
                                            (%proto-error nil nil "rpc ~a: ~s is not a message"
                                                          (getf m :name) name))
                                          (cdr hit))))
                                 (list :name (getf m :name)
                                       :input (ref (getf m :input)) :input-stream (getf m :input-stream)
                                       :output (ref (getf m :output)) :output-stream (getf m :output-stream)
                                       :options (getf m :options))))))

(defun proto-lisp-name (name)
  "Proto NAME (\"latLng_value\", \"geo.v1.HTTPServer\") in Lisp case, the
way this backend names classes, slots and enum values: \"LAT-LNG-VALUE\",
\"GEO.V1.HTTP-SERVER\"."
  (format nil "~{~a~^.~}" (mapcar #'%lisp-case (%split-dots name))))

(defun proto-json-name (field-name)
  "protoc's default json_name for FIELD-NAME: underscores dropped, the letter
after each one upcased (\"lat_e7\" → \"latE7\")."
  (with-output-to-string (s)
    (let ((up nil))
      (loop for c across field-name
            do (cond ((char= c #\_) (setf up t))
                     (up (write-char (char-upcase c) s) (setf up nil))
                     (t (write-char c s)))))))
