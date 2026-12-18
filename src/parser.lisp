(in-package #:schema-protocol-proto)

;;; Tokens → a plist tree (proto2, proto3, editions syntax line).
;;;  file:    (:syntax "proto3" :edition nil :package "a.b" :imports (("x.proto" . nil|:public|:weak))
;;;            :options alist :messages (msg …) :enums (enum …))
;;;  message: (:name "M" :fields (field …) :messages (…) :enums (…) :oneofs ("o" …)
;;;            :reserved (range-or-name …) :options alist)
;;;  field:   (:name "f" :type "int32" | "pkg.T" :number 1 :label :optional|:required|:repeated|nil
;;;            :options alist :oneof "o" :map ("string" . "V") :group t)
;;;  enum:    (:name "E" :values (("A" 0 alist) …) :reserved (…) :options alist)
;;; Option names are strings ("packed", "(my.ext).x"); values are integers,
;;; floats, strings, :true / :false, identifiers as strings, or :aggregate.
;;; Services and extend blocks are skipped.

(defvar *tokens*)

(defvar *max-depth* nil "The MAX-DEPTH of the PARSE-PROTO call.")

(defvar *depth* 0 "Messages, groups and aggregates open around the current token.")

(defun %tok () (first *tokens*))
(defun %kind () (first (%tok)))
(defun %val () (second (%tok)))
(defun %advance () (pop *tokens*))

(defun %fail (fmt &rest args)
  (destructuring-bind (kind value line col) (%tok)
    (declare (ignore kind value))
    (apply #'%proto-error line col fmt args)))

(defun %sym-p (char) (and (eq (%kind) :symbol) (eql (%val) char)))
(defun %word-p (word) (and (eq (%kind) :ident) (string= (%val) word)))

(defun %expect-sym (char)
  (unless (%sym-p char) (%fail "expected ~s, got ~a" (string char) (%describe)))
  (%advance))

(defun %describe ()
  (case (%kind)
    (:eof "end of file")
    (:symbol (format nil "~s" (string (%val))))
    (t (format nil "~(~a~) ~s" (%kind) (%val)))))

(defun %ident ()
  (unless (eq (%kind) :ident) (%fail "expected a name, got ~a" (%describe)))
  (second (%advance)))

(defun %label ()
  "optional / required / repeated → the keyword (nothing interned)."
  (let ((word (%ident)))
    (cond ((string= word "optional") :optional)
          ((string= word "required") :required)
          ((string= word "repeated") :repeated)
          (t (%fail "expected a field label, got ~s" word)))))

(defun %string-lit ()
  "One string, or adjacent strings joined."
  (unless (eq (%kind) :string) (%fail "expected a string, got ~a" (%describe)))
  (with-output-to-string (s)
    (loop while (eq (%kind) :string) do (write-string (second (%advance)) s))))

(defun %int-lit ()
  (let ((sign 1))
    (cond ((%sym-p #\-) (%advance) (setf sign -1))
          ((%sym-p #\+) (%advance)))
    (unless (eq (%kind) :int) (%fail "expected an integer, got ~a" (%describe)))
    (* sign (second (%advance)))))

(defun %constant ()
  "Option value: integer, double-float, :inf / :-inf / :nan, string,
:true / :false, (:ident \"NAME\") for enum-style names, or a text-format
aggregate (:message (\"field\" . value) …)."
  (cond
    ((eq (%kind) :string) (%string-lit))
    ((%sym-p #\{) (%aggregate #\{ #\}))
    ((or (%sym-p #\-) (%sym-p #\+) (member (%kind) '(:int :float)))
     (%signed-number))
    ((eq (%kind) :ident)
     (let ((id (%ident)))
       (cond ((string= id "true") :true)
             ((string= id "false") :false)
             (t (list :ident id)))))
    (t (%fail "expected a constant, got ~a" (%describe)))))

(defun %signed-number ()
  (let ((sign 1))
    (cond ((%sym-p #\-) (%advance) (setf sign -1))
          ((%sym-p #\+) (%advance)))
    (case (%kind)
      (:int (* sign (second (%advance))))
      (:float (let ((v (second (%advance))))
                (case v
                  (:inf (if (= sign 1) :inf :-inf))
                  (:nan :nan)
                  (t (* sign v)))))
      (t (%fail "expected a number, got ~a" (%describe))))))

;;; Text-format aggregates (option values in braces):
;;;   { a: 1 b: "x" c { d: 2 } [ext.name]: 3 list: [1, 2] e: ENUM }
;;; → (:message ("a" . 1) ("b" . "x") ("c" :message ("d" . 2))
;;;             ("[ext.name]" . 3) ("list" :list 1 2) ("e" :ident "ENUM"))
;;; A repeated field written twice stays two entries, in order.

(defun %aggregate (open close)
  (%nested open close (lambda () (%aggregate-block open close))))

(defun %aggregate-block (open close)
  (%expect-sym open)
  (let ((fields '()))
    (loop until (%sym-p close)
          do (when (eq (%kind) :eof) (%fail "unterminated aggregate"))
             (let ((name (%aggregate-field-name)))
               (let ((colon (when (%sym-p #\:) (%advance) t)))
                 (push (cons name (%aggregate-value colon)) fields)))
             (when (or (%sym-p #\,) (%sym-p #\;)) (%advance)))
    (%advance)
    (cons :message (nreverse fields))))

(defun %aggregate-field-name ()
  (cond
    ((%sym-p #\[)
     (%advance)
     (prog1 (with-output-to-string (s)
              (write-char #\[ s)
              ;; extension name, or Any type URL: host/full.Name
              (loop (cond ((%sym-p #\]) (return))
                          ((eq (%kind) :eof) (%fail "unterminated [name]"))
                          ((eq (%kind) :ident) (write-string (%ident) s))
                          ((eq (%kind) :symbol) (write-char (second (%advance)) s))
                          (t (%fail "bad [name] part ~a" (%describe)))))
              (write-char #\] s))
       (%advance)))
    (t (%ident))))

(defun %aggregate-value (colon)
  (cond
    ((%sym-p #\{) (%aggregate #\{ #\}))
    ((%sym-p #\<) (%aggregate #\< #\>))
    ((not colon) (%fail "expected \":\" before a scalar value, got ~a" (%describe)))
    ((%sym-p #\[)
     (%advance)
     (let ((items '()))
       (loop until (%sym-p #\])
             do (push (if (or (%sym-p #\{) (%sym-p #\<)) (%aggregate-value nil) (%aggregate-value t))
                      items)
                (cond ((%sym-p #\,) (%advance))
                      ((not (%sym-p #\])) (%fail "expected \",\" or \"]\", got ~a" (%describe)))))
       (%advance)
       (cons :list (nreverse items))))
    ((eq (%kind) :string) (%string-lit))
    ((or (%sym-p #\-) (%sym-p #\+) (member (%kind) '(:int :float)))
     (if (and (%sym-p #\-) (eq (first (second *tokens*)) :ident))
         (progn (%advance) (list :ident (concatenate 'string "-" (%ident))))
         (%signed-number)))
    ((eq (%kind) :ident)
     (let ((id (%ident)))
       (cond ((member id '("true" "True" "t") :test #'string=) :true)
             ((member id '("false" "False" "f") :test #'string=) :false)
             (t (list :ident id)))))
    (t (%fail "expected a value, got ~a" (%describe)))))

(defun %skip-balanced (open close)
  (%expect-sym open)
  (let ((depth 1))
    (loop until (zerop depth)
          do (cond ((eq (%kind) :eof) (%fail "unbalanced ~s" (string open)))
                   ((%sym-p open) (incf depth))
                   ((%sym-p close) (decf depth)))
             (%advance))))

(defun %nested (open close thunk)
  "THUNK one nesting level deeper. Past *MAX-DEPTH* signal PROTO-LIMIT-ERROR
at the OPEN token, with a USE-VALUE restart that skips the block up to its
matching CLOSE and returns the value in its place."
  (let ((depth (1+ *depth*)))
    (if (and *max-depth* (> depth *max-depth*))
        (restart-case
            (destructuring-bind (kind value line col) (%tok)
              (declare (ignore kind value))
              (error 'proto-limit-error
                     :line line :column col :file *proto-file*
                     :limit :max-depth :value *max-depth*
                     :message (format nil "nesting deeper than max-depth ~d" *max-depth*)))
          (use-value (value)
            :report "Skip the block over the limit and use a value in its place."
            :interactive (lambda ()
                           (format *query-io* "Value (read with CL:READ): ")
                           (force-output *query-io*)
                           (list (read *query-io*)))
            (%skip-balanced open close)
            value))
        (let ((*depth* depth))
          (funcall thunk)))))

(defun %option-name ()
  (with-output-to-string (s)
    (loop
      (cond ((%sym-p #\()
             (%advance)
             (format s "(~a)" (%ident))
             (%expect-sym #\)))
            (t (write-string (%ident) s)))
      ;; "(ext).field" arrives as ")" then an ident starting with "."
      (cond ((and (eq (%kind) :ident) (char= (char (%val) 0) #\.))
             (write-string (%ident) s)
             (return))
            ((%sym-p #\.) (%advance) (write-char #\. s))
            (t (return))))))

(defun %option-statement ()
  "After `option`: name = constant ; → (name . value)."
  (let ((name (%option-name)))
    (%expect-sym #\=)
    (prog1 (cons name (%constant))
      (%expect-sym #\;))))

(defun %field-options ()
  "[ name = constant , … ] → alist, or NIL with no brackets."
  (when (%sym-p #\[)
    (%advance)
    (loop collect (let ((name (%option-name)))
                    (%expect-sym #\=)
                    (cons name (%constant)))
          while (%sym-p #\,) do (%advance)
          finally (%expect-sym #\]))))

(defun %ranges ()
  "reserved / extensions body: number ranges, or names (quoted, or editions
identifiers). One statement holds one kind, as protoc requires."
  (let ((names (or (eq (%kind) :string)
                   (and (eq (%kind) :ident) (not (%word-p "max"))))))
    (loop collect (if names
                      (cond ((eq (%kind) :string) (%string-lit))
                            ((eq (%kind) :ident) (%ident))
                            (t (%fail "expected a field name, got ~a (numbers and names go in separate statements)"
                                      (%describe))))
                      (if (or (eq (%kind) :string) (eq (%kind) :ident))
                          (%fail "expected a field number, got ~a (numbers and names go in separate statements)"
                                 (%describe))
                          (let ((lo (%int-lit)))
                            (if (%word-p "to")
                                (progn (%advance)
                                  (cons lo (if (%word-p "max") (progn (%advance) :max) (%int-lit))))
                                lo))))
          while (%sym-p #\,) do (%advance))))

(defun %field-number (numbers)
  "Read and reserve a field number in this message or extension block."
  (let* ((token (%tok))
         (number (%int-lit)))
    (flet ((invalid (reason)
             (%proto-error (third token) (fourth token) "~a field number ~d" reason number)))
      (unless (<= 1 number 536870911) (invalid "out-of-range"))
      (when (<= 19000 number 19999) (invalid "reserved"))
      (when (gethash number numbers) (invalid "duplicate")))
    (setf (gethash number numbers) t)
    number))

(defun %field (numbers label &key oneof)
  "TYPE NAME = NUMBER [opts] ; — or a proto2 group. → (values field nested-message)."
  (let ((type (%ident)))
    (if (string= type "group")
        (let ((gname (%ident)))
          (%expect-sym #\=)
          (let* ((number (%field-number numbers))
                 (options (%field-options))
                 (body (%message-body gname)))
            (values (list :name (string-downcase gname) :type gname :number number
                          :label label :options options :oneof oneof :group t)
                    body)))
        (let ((name (%ident)))
          (%expect-sym #\=)
          (let* ((number (%field-number numbers))
                 (options (%field-options)))
            (%expect-sym #\;)
            (values (list :name name :type type :number number :label label
                          :options options :oneof oneof)
                    nil))))))

(defun %map-field (numbers)
  "After `map`: < K , V > NAME = NUMBER [opts] ;"
  (%expect-sym #\<)
  (let ((key (%ident)))
    (%expect-sym #\,)
    (let ((value (%ident)))
      (%expect-sym #\>)
      (let ((name (%ident)))
        (%expect-sym #\=)
        (let* ((number (%field-number numbers)) (options (%field-options)))
          (%expect-sym #\;)
          (list :name name :type "map" :number number :label :repeated
                :options options :map (cons key value)))))))

(defun %enum-body (name)
  (%expect-sym #\{)
  (let ((values '()) (options '()) (reserved '()))
    (loop until (%sym-p #\})
          do (cond
               ((eq (%kind) :eof) (%fail "unterminated enum ~a" name))
               ((%sym-p #\;) (%advance))
               ((%word-p "option") (%advance) (push (%option-statement) options))
               ((%word-p "reserved") (%advance)
                (setf reserved (append reserved (%ranges))) (%expect-sym #\;))
               (t (let ((vname (%ident)))
                    (%expect-sym #\=)
                    (let* ((number (%int-lit)) (vopts (%field-options)))
                      (%expect-sym #\;)
                      (push (list vname number vopts) values))))))
    (%advance)
    (list :name name :values (nreverse values) :reserved reserved :options (nreverse options))))

(defun %message-body (name)
  "{ … } of message NAME, one level deeper (see %NESTED). NIL when a
USE-VALUE restart dropped it."
  (%nested #\{ #\} (lambda () (%message-block name))))

(defun %message-block (name)
  (%expect-sym #\{)
  (let ((numbers (make-hash-table))
        (fields '()) (messages '()) (enums '()) (oneofs '()) (reserved '()) (options '())
        (extends '()) (extension-ranges '()))
    (flet ((add-field (field nested)
             (push field fields)
             (when nested (push nested messages))))
      (loop until (%sym-p #\})
            do (cond
                 ((eq (%kind) :eof) (%fail "unterminated message ~a" name))
                 ((%sym-p #\;) (%advance))
                 ((%word-p "option") (%advance) (push (%option-statement) options))
                 ((%word-p "message") (%advance)
                  (let ((m (%message-body (%ident)))) (when m (push m messages))))
                 ((%word-p "enum") (%advance)
                  (let ((n (%ident))) (push (%enum-body n) enums)))
                 ((%word-p "reserved") (%advance)
                  (setf reserved (append reserved (%ranges))) (%expect-sym #\;))
                 ((%word-p "extensions") (%advance)
                  (let* ((ranges (%ranges)) (opts (%field-options)))
                    (push (list ranges opts) extension-ranges))
                  (%expect-sym #\;))
                 ((%word-p "extend") (%advance) (push (%extend-body) extends))
                 ((%word-p "oneof") (%advance)
                  (let ((oname (%ident)))
                    (push oname oneofs)
                    (%expect-sym #\{)
                    (loop until (%sym-p #\})
                          do (cond ((%sym-p #\;) (%advance))
                                   ((%word-p "option") (%advance) (%option-statement))
                                   ((eq (%kind) :eof) (%fail "unterminated oneof ~a" oname))
                                   (t (multiple-value-call #'add-field
                                                           (%field numbers nil :oneof oname)))))
                    (%advance)))
                 ((and (%word-p "map") (eq (first (second *tokens*)) :symbol)
                       (eql (second (second *tokens*)) #\<))
                  (%advance) (push (%map-field numbers) fields))
                 ((or (%word-p "optional") (%word-p "required") (%word-p "repeated"))
                  (let ((label (%label)))
                    (multiple-value-call #'add-field (%field numbers label))))
                 (t (multiple-value-call #'add-field (%field numbers nil))))))
    (%advance)
    (list :name name :fields (nreverse fields) :messages (nreverse messages)
          :enums (nreverse enums) :oneofs (nreverse oneofs) :reserved reserved
          :options (nreverse options) :extends (nreverse extends)
          :extension-ranges (nreverse extension-ranges))))

(defun %extend-body ()
  "After `extend`: TYPE { fields } → (:extendee \"TYPE\" :fields (field …))."
  (let ((extendee (%ident)) (numbers (make-hash-table)) (fields '()))
    (%expect-sym #\{)
    (loop until (%sym-p #\})
          do (cond
               ((eq (%kind) :eof) (%fail "unterminated extend ~a" extendee))
               ((%sym-p #\;) (%advance))
               (t (let ((label (when (or (%word-p "optional") (%word-p "required") (%word-p "repeated"))
                                 (%label))))
                    (when (%word-p "group")
                      (%fail "group extensions are not supported"))
                    (push (%field numbers label) fields)))))
    (%advance)
    (list :extendee extendee :fields (nreverse fields))))

(defun %rpc-type ()
  "( [stream] Type ) → (values type stream-p)."
  (%expect-sym #\()
  (let ((stream (when (and (%word-p "stream") (eq (first (second *tokens*)) :ident))
                  (%advance) t)))
    (multiple-value-prog1 (values (%ident) stream)
      (%expect-sym #\)))))

(defun %service-body ()
  "After `service`: NAME { option …; rpc … } →
(:name :options :methods ((:name :input :input-stream :output :output-stream :options) …))."
  (let ((name (%ident)) (options '()) (methods '()))
    (%expect-sym #\{)
    (loop until (%sym-p #\})
          do (cond
               ((eq (%kind) :eof) (%fail "unterminated service ~a" name))
               ((%sym-p #\;) (%advance))
               ((%word-p "option") (%advance) (push (%option-statement) options))
               ((%word-p "rpc") (%advance)
                (let ((mname (%ident)))
                  (multiple-value-bind (input in-stream) (%rpc-type)
                    (unless (%word-p "returns") (%fail "expected returns, got ~a" (%describe)))
                    (%advance)
                    (multiple-value-bind (output out-stream) (%rpc-type)
                      (let ((mopts '()))
                        (cond ((%sym-p #\;) (%advance))
                              ((%sym-p #\{)
                               (%advance)
                               (loop until (%sym-p #\})
                                     do (cond ((%sym-p #\;) (%advance))
                                              ((%word-p "option") (%advance) (push (%option-statement) mopts))
                                              (t (%fail "expected option, got ~a" (%describe)))))
                               (%advance))
                              (t (%fail "expected \";\" or \"{\", got ~a" (%describe))))
                        (push (list :name mname :input input :input-stream in-stream
                                    :output output :output-stream out-stream
                                    :options (nreverse mopts))
                              methods))))))
               (t (%fail "unexpected ~a in service ~a" (%describe) name))))
    (%advance)
    (list :name name :options (nreverse options) :methods (nreverse methods))))

(defun parse-proto (text &key (max-depth *proto-max-depth*))
  "TEXT (a .proto document) → the file plist (see above). Messages, groups
and option aggregates nested deeper than MAX-DEPTH (default
*PROTO-MAX-DEPTH*, 100; NIL: no limit) signal PROTO-LIMIT-ERROR. Nothing
is read with the Lisp reader and nothing from TEXT is interned."
  (let ((*tokens* (progn (check-type max-depth (or null (integer 0))) (tokenize text)))
        (*max-depth* max-depth)
        (*depth* 0)
        (syntax nil) (edition nil) (package nil) (imports '()) (options '())
        (messages '()) (enums '()) (extends '()) (services '()))
    (when (%word-p "syntax")
      (%advance) (%expect-sym #\=) (setf syntax (%string-lit)) (%expect-sym #\;)
      (unless (member syntax '("proto2" "proto3") :test #'string=)
        (%fail "unknown syntax ~s" syntax)))
    (when (and (not syntax) (%word-p "edition"))
      (%advance) (%expect-sym #\=) (setf edition (%string-lit)) (%expect-sym #\;))
    (loop until (eq (%kind) :eof)
          do (cond
               ((%sym-p #\;) (%advance))
               ((%word-p "import") (%advance)
                (let ((kind (cond ((%word-p "public") (%advance) :public)
                                  ((%word-p "weak") (%advance) :weak))))
                  (push (cons (%string-lit) kind) imports)
                  (%expect-sym #\;)))
               ((%word-p "package") (%advance)
                (when package (%fail "second package statement"))
                (setf package (%ident)) (%expect-sym #\;))
               ((%word-p "option") (%advance) (push (%option-statement) options))
               ((%word-p "message") (%advance)
                (let ((m (%message-body (%ident)))) (when m (push m messages))))
               ((%word-p "enum") (%advance)
                (let ((n (%ident))) (push (%enum-body n) enums)))
               ((%word-p "extend") (%advance) (push (%extend-body) extends))
               ((%word-p "service") (%advance) (push (%service-body) services))
               (t (%fail "unexpected ~a at top level" (%describe)))))
    (list :syntax (or syntax (if edition nil "proto2")) :edition edition :package package
          :imports (nreverse imports) :options (nreverse options)
          :messages (nreverse messages) :enums (nreverse enums)
          :extends (nreverse extends) :services (nreverse services))))
