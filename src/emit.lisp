(in-package #:schema-protocol-proto)

;;; Schema classes → .proto text.
;;; Classes from COMPILE-PROTO carry :proto annotations and come back as
;;; written (aggregate option values excepted). Plain DEFSCHEMA classes get
;;; numbers by slot order and scalars from their types.

(defun %emit-class-facts (class)
  (or (schema-protocol:schema-annotation class :proto)
      (let ((name (string-capitalize (substitute #\Space #\- (symbol-name (class-name class))))))
        (list :full-name (remove #\Space name) :name (remove #\Space name)))))

(defun %derived-field (slot index)
  "Facts for a slot without :proto annotations."
  (let* ((type (closer-mop:slot-definition-type slot))
         (repeated (and (consp type) (member (first type) '(vector list))))
         (elt (if repeated (second type) type)))
    (append
     (list :name (substitute #\_ #\- (string-downcase (symbol-name (closer-mop:slot-definition-name slot))))
           :number (1+ index)
           :label (when repeated :repeated))
     (cond
       ((member elt '(string)) (list :scalar "string"))
       ((member elt '(boolean)) (list :scalar "bool"))
       ((member elt '(float double-float real number)) (list :scalar "double"))
       ((and (consp elt) (eq (first elt) 'integer))
        (let ((lo (second elt)) (hi (third elt)))
          (list :scalar
                (cond ((and (integerp lo) (>= lo 0) (integerp hi) (< hi (expt 2 32))) "uint32")
                      ((and (integerp lo) (>= lo 0) (integerp hi) (< hi (expt 2 64))) "uint64")
                      ((and (integerp lo) (>= lo (- (expt 2 31))) (integerp hi) (< hi (expt 2 31))) "int32")
                      (t "int64")))))
       ((member elt '(integer)) (list :scalar "int64"))
       ((and (symbolp elt) (gethash elt *proto-enums*))
        (list :enum (getf (gethash elt *proto-enums*) :full-name)))
       ((and (symbolp elt) (find-class elt nil)
             (typep (find-class elt) 'schema-protocol:schema-class))
        (list :message (getf (%emit-class-facts (find-class elt)) :full-name)))
       (t (error 'proto-schema-error
                 :message (format nil "no proto type for slot ~s of type ~s"
                                  (closer-mop:slot-definition-name slot) type)))))))

(defun %fields (class)
  (let ((slots (closer-mop:class-slots (schema-protocol:finalize-schema class))))
    (loop for slot in slots
          for i from 0
          when (schema-protocol:slot-wire-p slot)
            collect (or (schema-protocol:slot-annotation slot :proto)
                        (%derived-field slot i)))))

(defun %ind (n) (make-string n :initial-element #\Space))

(defun %relative (full package)
  "Type name as written from inside PACKAGE."
  (let ((prefix (and package (format nil "~a." package))))
    (if (and prefix (> (length full) (length prefix)) (string= prefix full :end2 (length prefix)))
        (subseq full (length prefix))
        (if package (format nil ".~a" full) full))))

(defun %const-text (v)
  (cond
    ((eq v :true) "true")
    ((eq v :false) "false")
    ((eq v :inf) "inf")
    ((eq v :-inf) "-inf")
    ((eq v :nan) "nan")
    ((integerp v) (format nil "~d" v))
    ((floatp v) (let ((*read-default-float-format* 'double-float)) (prin1-to-string v)))
    ((stringp v)
     (with-output-to-string (s)
       (write-char #\" s)
       (loop for c across v
             do (case c
                  (#\" (write-string "\\\"" s))
                  (#\\ (write-string "\\\\" s))
                  (#\Newline (write-string "\\n" s))
                  (t (if (or (< (char-code c) 32) (= (char-code c) 127))
                         (format s "\\~3,'0o" (char-code c))
                         (write-char c s)))))
       (write-char #\" s)))
    (t (princ-to-string v))))

(defun %ident-option-p (name v)
  "Enum-valued options (optimize_for = SPEED) are written bare."
  (declare (ignore name))
  (and (stringp v) (plusp (length v)) (every (lambda (c) (or (alphanumericp c) (char= c #\_))) v)
       (alpha-char-p (char v 0)) (every (lambda (c) (or (upper-case-p c) (digit-char-p c) (char= c #\_))) v)))

(defun %option-text (opt quote-strings)
  (let ((name (car opt)) (v (cdr opt)))
    (format nil "~a = ~a" name
            (if (and quote-strings (%ident-option-p name v)) v
                (if (and (not quote-strings) (stringp v)) v (%const-text v))))))

(defun %options-written (options)
  (remove :aggregate options :key #'cdr))

(defun %field-options-text (options)
  (let ((opts (%options-written options)))
    (if opts
        (format nil " [~{~a~^, ~}]" (mapcar (lambda (o) (%option-text o t)) opts))
        "")))

(defun %ranges-text (ranges)
  (format nil "~{~a~^, ~}"
          (mapcar (lambda (r)
                    (cond ((stringp r) (%const-text r))
                          ((consp r) (format nil "~d to ~a" (car r) (if (eq (cdr r) :max) "max" (cdr r))))
                          (t (format nil "~d" r))))
                  ranges)))

(defun %emit-reserved (ranges out indent)
  "Numbers and names go in separate statements (protoc wants that)."
  (let ((names (remove-if-not #'stringp ranges))
        (numbers (remove-if #'stringp ranges)))
    (when numbers (format out "~areserved ~a;~%" (%ind indent) (%ranges-text numbers)))
    (when names (format out "~areserved ~a;~%" (%ind indent) (%ranges-text names)))))

(defun %field-type-text (f package)
  (cond
    ((getf f :map)
     (let ((m (getf f :map)))
       (format nil "map<~a, ~a>" (getf m :key)
               (let ((v (getf m :value)))
                 (if (scalar-info v) v (%relative v package))))))
    ((getf f :scalar))
    ((getf f :message) (%relative (getf f :message) package))
    ((getf f :enum) (%relative (getf f :enum) package))
    ((getf f :well-known) (format nil ".~a" (getf f :well-known)))))

(defun %emit-field (f syntax package out indent)
  (let ((label (getf f :label)))
    (format out "~a~@[~(~a~) ~]~a ~a = ~d~a;~%"
            (%ind indent)
            (cond ((getf f :map) nil)
                  ((eq label :optional) (when (or (equal syntax "proto2") (equal syntax "proto3")) label))
                  ((eq label :required) label)
                  ((eq label :repeated) label)
                  ((and (null label) (equal syntax "proto2") (not (getf f :oneof))) "optional"))
            (%field-type-text f package)
            (getf f :name) (getf f :number)
            (%field-options-text (getf f :options)))))

(defun %emit-enum (sym package out indent)
  (declare (ignore package))
  (let ((e (gethash sym *proto-enums*)))
    (format out "~aenum ~a {~%" (%ind indent) (getf e :name))
    (dolist (o (%options-written (getf e :options)))
      (format out "~aoption ~a;~%" (%ind (+ indent 2)) (%option-text o t)))
    (%emit-reserved (getf e :reserved) out (+ indent 2))
    (dolist (v (getf e :values))
      (format out "~a~a = ~d~a;~%" (%ind (+ indent 2)) (first v) (second v)
              (%field-options-text (third v))))
    (format out "~a}~%" (%ind indent))))

(defun %emit-message (class kids package out indent)
  (let* ((facts (%emit-class-facts class))
         (full (getf facts :full-name))
         (syntax (getf facts :syntax))
         (fields (%fields class))
         (groups (remove-if-not (lambda (f) (getf f :group)) fields)))
    (format out "~amessage ~a {~%" (%ind indent) (getf facts :name))
    (dolist (o (%options-written (getf facts :options)))
      (format out "~aoption ~a;~%" (%ind (+ indent 2)) (%option-text o t)))
    (%emit-reserved (getf facts :reserved) out (+ indent 2))
    (dolist (kid (gethash full kids))
      (if (symbolp kid)
          (%emit-enum kid package out (+ indent 2))
          (unless (find (getf (%emit-class-facts kid) :full-name) groups
                        :key (lambda (g) (getf g :message)) :test #'equal)
            (%emit-message kid kids package out (+ indent 2)))))
    (let ((done-oneofs '()))
      (dolist (f fields)
        (let ((oneof (getf f :oneof)))
          (cond
            ((getf f :group)
             (let ((kid (find (getf f :message) (gethash full kids)
                              :key (lambda (k) (and (not (symbolp k)) (getf (%emit-class-facts k) :full-name)))
                              :test #'equal)))
               (format out "~a~@[~(~a~) ~]group ~a = ~d~a {~%" (%ind (+ indent 2))
                       (or (getf f :label) (unless oneof :optional))
                       (getf (%emit-class-facts kid) :name) (getf f :number)
                       (%field-options-text (getf f :options)))
               (%emit-message-body kid kids package out (+ indent 2))
               (format out "~a}~%" (%ind (+ indent 2)))))
            ((null oneof) (%emit-field f syntax package out (+ indent 2)))
            ((member oneof done-oneofs :test #'string=))
            (t
             (push oneof done-oneofs)
             (format out "~aoneof ~a {~%" (%ind (+ indent 2)) oneof)
             (dolist (g fields)
               (when (equal (getf g :oneof) oneof)
                 (%emit-field (list* :label nil g) syntax package out (+ indent 4))))
             (format out "~a}~%" (%ind (+ indent 2))))))))
    (format out "~a}~%" (%ind indent))))

(defun %emit-message-body (class kids package out indent)
  "Group bodies: the message without its header line."
  (let ((text (with-output-to-string (s) (%emit-message class kids package s indent))))
    (let ((first-nl (position #\Newline text))
          (last-line (position #\Newline text :end (1- (length text)) :from-end t)))
      (write-string text out :start (1+ first-nl) :end (1+ last-line)))))

(defun %parent-of (thing)
  (if (symbolp thing)
      (getf (gethash thing *proto-enums*) :parent)
      (getf (schema-protocol:schema-annotation thing :proto) :parent)))

(defun %collect (roots)
  "ROOTS and every message / enum they nest or refer to (transitively)."
  (let ((seen '()))
    (labels ((visit (x)
               (unless (member x seen)
                 (push x seen)
                 (unless (symbolp x)
                   (let ((full (getf (%emit-class-facts x) :full-name)))
                     (maphash (lambda (name thing)
                                (when (and (not (equal name full))
                                           (equal (%parent-of thing) full))
                                  (visit thing)))
                              *proto-classes*)
                     (dolist (f (%fields x))
                       (let* ((ref (or (getf f :message) (getf f :enum)
                                       (getf (getf f :map) :value)))
                              (thing (and ref (gethash ref *proto-classes*))))
                         (when thing (visit thing)))))))))
      (mapc #'visit roots))
    (nreverse seen)))

(defun %thing-file (x)
  (if (symbolp x)
      nil
      (schema-protocol:schema-annotation x :proto :file)))

(defun emit-proto (schema &key (syntax nil syntax-p) package)
  "SCHEMA (a schema class, its name, an enum symbol, or a list of them) →
.proto text with every type they nest or use."
  (let* ((roots (mapcar (lambda (x)
                          (cond ((and (symbolp x) (gethash x *proto-enums*)) x)
                                ((symbolp x) (find-class x))
                                (t x)))
                        (if (listp schema) schema (list schema))))
         (root-files (remove nil (mapcar #'%thing-file roots)))
         (imports '())
         (all (remove-if (lambda (x)
                           (let ((f (%thing-file x)))
                             (when (and f root-files (not (member f root-files :test #'string=)))
                               (pushnew f imports :test #'string=)
                               t)))
                         (%collect roots)))
         (first-class (find-if-not #'symbolp all))
         (facts (and first-class (%emit-class-facts first-class)))
         (package (or package (getf facts :package)
                      (and (symbolp (first all)) (getf (gethash (first all) *proto-enums*) :package))))
         (syntax (if syntax-p syntax (or (getf facts :syntax) "proto3")))
         (kids (make-hash-table :test #'equal)))
    (dolist (x all)
      (let ((parent (if (symbolp x)
                        (getf (gethash x *proto-enums*) :parent)
                        (getf (%emit-class-facts x) :parent))))
        (push x (gethash parent kids)))
      (unless (symbolp x)
        (dolist (f (%fields x))
          (let ((wk (or (getf f :well-known)
                        (let ((v (getf (getf f :map) :value))) (and v (find-proto-type v) v)))))
            (when wk
              (let ((file (proto-type-file (find-proto-type wk))))
                (when file (pushnew file imports :test #'string=))))))))
    (maphash (lambda (k v) (setf (gethash k kids) (nreverse v))) kids)
    (with-output-to-string (out)
      (if (getf facts :edition)
          (format out "edition = ~s;~%" (getf facts :edition))
          (format out "syntax = ~s;~%" syntax))
      (when package (format out "~%package ~a;~%" package))
      (let ((fopts (%options-written (getf facts :file-options))))
        (when fopts
          (terpri out)
          (dolist (o fopts) (format out "option ~a;~%" (%option-text o t)))))
      (when imports
        (terpri out)
        (dolist (i (sort imports #'string<)) (format out "import ~s;~%" i)))
      (dolist (x (gethash nil kids))
        (terpri out)
        (if (symbolp x)
            (%emit-enum x package out 0)
            (%emit-message x kids package out 0))))))
