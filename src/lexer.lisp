(in-package #:schema-protocol-proto)

;;; Tokens of the .proto language (protobuf.dev/reference/protobuf/proto3-spec,
;;; proto2-spec). A token is (kind value line column):
;;;   :ident  "foo.bar"   (dotted names come as one token; a leading "." too)
;;;   :int    integer     (decimal, 0x hex, 0 octal; sign is the parser's)
;;;   :float  double-float, or :inf / :nan
;;;   :string string      (escapes decoded; octets above 127 kept as chars)
;;;   :symbol character   ({ } [ ] ( ) < > = ; , : - +)
;;;   :eof    nil

(define-condition proto-schema-error (schema-protocol:schema-error)
  ((line :initarg :line :initform nil :reader proto-error-line)
   (column :initarg :column :initform nil :reader proto-error-column)
   (file :initarg :file :initform nil :reader proto-error-file))
  (:report (lambda (c s)
             (format s "~@[~a:~]~@[~d:~]~@[~d: ~]~a"
                     (proto-error-file c) (proto-error-line c) (proto-error-column c)
                     (schema-protocol:schema-error-message c))))
  (:documentation "A .proto document that does not parse or resolve."))

(define-condition proto-limit-error (proto-schema-error)
  ((limit :initarg :limit :reader proto-limit-error-limit :initform nil
          :documentation "Which limit: :MAX-DEPTH.")
   (value :initarg :value :reader proto-limit-error-value :initform nil
          :documentation "The limit in force."))
  (:documentation "A .proto document over a limit (see *PROTO-MAX-DEPTH*). A
PROTO-SCHEMA-ERROR. Signalled with a USE-VALUE restart: the value stands in
for the block over the limit (NIL drops a nested message) and parsing goes
on after it."))

(defvar *proto-max-depth* 100
  "Deepest nesting of messages, groups and option aggregates PARSE-PROTO
accepts, or NIL for no limit. Past it PARSE-PROTO signals PROTO-LIMIT-ERROR.
The default, 100, is protobuf's own recursion limit (TextFormat, CodedInputStream).")

(defvar *proto-package* (find-package '#:schema-protocol-proto.messages)
  "Package for symbols made from .proto names.")

(defvar *proto-file* nil "Name of the file being read, for error reports.")

(defun %proto-error (line column fmt &rest args)
  (error 'proto-schema-error :line line :column column :file *proto-file*
                             :message (apply #'format nil fmt args)))

(defun tokenize (text)
  "TEXT (a .proto document) → list of tokens."
  (let ((pos 0) (line 1) (col 1) (n (length text)) (out '()))
    (labels ((peek (&optional (k 0))
               (let ((i (+ pos k))) (and (< i n) (char text i))))
             (next ()
               (let ((c (char text pos)))
                 (incf pos)
                 (if (char= c #\Newline) (setf line (1+ line) col 1) (incf col))
                 c))
             (emit (kind value l c) (push (list kind value l c) out))
             (ident-start-p (c) (and c (or (alpha-char-p c) (char= c #\_))))
             (ident-char-p (c) (and c (or (alphanumericp c) (char= c #\_))))
             (skip-space ()
               (loop
                 (let ((c (peek)))
                   (cond ((null c) (return))
                         ((member c '(#\Space #\Tab #\Newline #\Return #\Page)) (next))
                         ((and (char= c #\/) (eql (peek 1) #\/))
                          (loop while (and (peek) (char/= (peek) #\Newline)) do (next)))
                         ((and (char= c #\/) (eql (peek 1) #\*))
                          (let ((l line) (cl col))
                            (next) (next)
                            (loop
                              (cond ((null (peek)) (%proto-error l cl "unterminated /* comment"))
                                    ((and (char= (peek) #\*) (eql (peek 1) #\/))
                                     (next) (next) (return))
                                    (t (next))))))
                         (t (return))))))
             (read-ident ()
               (with-output-to-string (s)
                 (loop
                   (loop while (ident-char-p (peek)) do (write-char (next) s))
                   (if (and (eql (peek) #\.) (ident-start-p (peek 1)))
                       (write-char (next) s)
                       (return)))))
             (read-number (l c)
               (let ((start pos))
                 (cond
                   ((and (eql (peek) #\0) (member (peek 1) '(#\x #\X)))
                    (next) (next)
                    (let ((s pos))
                      (loop while (and (peek) (digit-char-p (peek) 16)) do (next))
                      (when (= s pos) (%proto-error l c "bad hex literal"))
                      (emit :int (parse-integer text :start s :end pos :radix 16) l c)))
                   (t
                    (loop while (and (peek) (digit-char-p (peek))) do (next))
                    (let ((float nil))
                      (when (eql (peek) #\.)
                        (setf float t) (next)
                        (loop while (and (peek) (digit-char-p (peek))) do (next)))
                      (when (member (peek) '(#\e #\E))
                        (setf float t) (next)
                        (when (member (peek) '(#\+ #\-)) (next))
                        (unless (and (peek) (digit-char-p (peek)))
                          (%proto-error l c "bad float exponent"))
                        (loop while (and (peek) (digit-char-p (peek))) do (next)))
                      (when (ident-start-p (peek))
                        (%proto-error l c "bad number literal"))
                      (let ((digits (subseq text start pos)))
                        (cond
                          (float (emit :float (%parse-float digits l c) l c))
                          ((and (> (length digits) 1) (char= (char digits 0) #\0))
                           (unless (every (lambda (ch) (digit-char-p ch 8)) digits)
                             (%proto-error l c "bad octal literal ~a" digits))
                           (emit :int (parse-integer digits :radix 8) l c))
                          (t (emit :int (parse-integer digits) l c)))))))))
             (read-string (l c)
               (let ((quote (next)))
                 (with-output-to-string (s)
                   (loop
                     (let ((ch (peek)))
                       (cond
                         ((or (null ch) (char= ch #\Newline))
                          (%proto-error l c "unterminated string"))
                         ((char= ch quote) (next) (return))
                         ((char= ch #\\) (next) (write-string (read-escape l c) s))
                         (t (write-char (next) s))))))))
             (read-escape (l c)
               (let ((e (and (peek) (next))))
                 (case e
                   (#\n (string #\Newline)) (#\t (string #\Tab)) (#\r (string #\Return))
                   (#\a (string (code-char 7))) (#\b (string (code-char 8)))
                   (#\f (string (code-char 12))) (#\v (string (code-char 11)))
                   ((#\\ #\' #\" #\?) (string e))
                   ((#\x #\X)
                    (let ((s pos))
                      (loop repeat 2 while (and (peek) (digit-char-p (peek) 16)) do (next))
                      (when (= s pos) (%proto-error l c "bad \\x escape"))
                      (string (code-char (parse-integer text :start s :end pos :radix 16)))))
                   ((#\u #\U)
                    (let ((s pos) (k (if (char= e #\u) 4 8)))
                      (loop repeat k while (and (peek) (digit-char-p (peek) 16)) do (next))
                      (unless (= (- pos s) k) (%proto-error l c "bad \\~a escape" e))
                      (let ((code (parse-integer text :start s :end pos :radix 16)))
                        (string (or (and (<= code #x10ffff) (< code char-code-limit)
                                         (code-char code))
                                    (%proto-error l c "invalid Unicode escape U+~x" code))))))
                   (t
                    (if (and e (digit-char-p e 8))
                        (let ((v (digit-char-p e 8)))
                          (loop repeat 2 while (and (peek) (digit-char-p (peek) 8))
                                do (setf v (+ (* v 8) (digit-char-p (next) 8))))
                          (string (code-char v)))
                        (%proto-error l c "bad escape \\~a" e)))))))
      (loop
        (skip-space)
        (let ((c (peek)) (l line) (cl col))
          (cond
            ((null c) (emit :eof nil l cl) (return))
            ((ident-start-p c)
             (let ((id (read-ident)))
               (cond ((string= id "inf") (emit :float :inf l cl))
                     ((string= id "nan") (emit :float :nan l cl))
                     (t (emit :ident id l cl)))))
            ((and (char= c #\.) (ident-start-p (peek 1)))
             (next) (emit :ident (concatenate 'string "." (read-ident)) l cl))
            ((or (digit-char-p c) (and (char= c #\.) (peek 1) (digit-char-p (peek 1))))
             (read-number l cl))
            ((member c '(#\" #\')) (emit :string (read-string l cl) l cl))
            ((find c "{}[]()<>=;,:-+/.") (emit :symbol (next) l cl))
            (t (%proto-error l cl "unexpected character ~s" c)))))
      (nreverse out))))

(defun %parse-float (digits line column)
  "DIGITS (a float literal the lexer accepted: [int][.frac][e[+-]exp]) →
the nearest double-float, computed from the exact decimal value; no Lisp
reader. Past the double range: PROTO-SCHEMA-ERROR; below it: 0d0."
  (let* ((epos (position-if (lambda (c) (char-equal c #\e)) digits))
         (mantissa (subseq digits 0 (or epos (length digits))))
         (dot (position #\. mantissa))
         (frac (if dot (subseq mantissa (1+ dot)) ""))
         (all (concatenate 'string (subseq mantissa 0 (or dot (length mantissa))) frac))
         (exp (if epos (parse-integer digits :start (1+ epos)) 0))
         (first (position #\0 all :test-not #'char=)))
    (if (null first)
        0d0
        ;; value = SIG * 10^SCALE, SIG without leading or trailing zeros
        (let* ((last (position #\0 all :test-not #'char= :from-end t))
               (sig (subseq all first (1+ last)))
               (scale (+ exp (- (length frac)) (- (length all) (1+ last))))
               (lead (+ scale (length sig) -1)))
          (cond
            ((> lead 308) (%proto-error line column "float out of range ~a" digits))
            ((< lead -400) 0d0)
            (t
             ;; 800 digits decide the rounding; a nonzero tail only as a sticky 1
             (when (> (length sig) 800)
               (let ((tail-nonzero (find #\0 sig :start 800 :test-not #'char=)))
                 (incf scale (- (length sig) 800 (if tail-nonzero 1 0)))
                 (setf sig (if tail-nonzero
                               (concatenate 'string (subseq sig 0 800) "1")
                               (subseq sig 0 800)))))
             (let ((v (handler-case
                          (float-features:with-float-traps-masked (:underflow :inexact)
                            (coerce (* (parse-integer sig) (expt 10 scale)) 'double-float))
                        (arithmetic-error () nil))))
               (if (or (null v) (float-features:float-infinity-p v))
                   (%proto-error line column "float out of range ~a" digits)
                   v))))))))
