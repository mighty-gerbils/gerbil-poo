(export #t)

(import
  :std/assert
  :std/format
  (only-in :gerbil/runtime/gambit macro-writeenv-style)
  (only-in :std/error ignore-errors check-argument)
  (only-in :std/encoding/json/writer write-json-object)
  (only-in :std/io BufferedWriter)
  :std/iter
  :clan/repr
  :std/list/walist
  :std/encoding/json
  :clan/base
  :clan/hash
  :clan/io
  :clan/json
  ./object
  ./mop)

(begin-foreign (include "~~lib/_gambit#.scm"))

;;; Byte I/O

(def (object-read-byte in)
  (if (input-port? in) (read-u8 in)
    (let (byte (.call in .object-read-byte))
      (unless (or (eof-object? byte) (and (exact-integer? byte) (<= 0 byte 255)))
        (error "Invalid .object-read-byte result" byte))
      byte)))

(def (object-write-byte out byte)
  (check-argument (and (exact-integer? byte) (<= 0 byte 255)) "byte" byte)
  (if (output-port? out) (write-u8 byte out)
    (let (result (.call out .object-write-byte byte))
      (unless (eq? result (void)) (error "Invalid .object-write-byte result" result))))
  (void))

;; Return the number of bytes copied, including zero at EOF.
(def (read-bytes-into in bs offset: (offset 0) length: (length (- (u8vector-length bs) offset)))
  (check-argument (and (exact-integer? offset) (exact-integer? length)
                       (<= 0 offset (+ offset length) (u8vector-length bs)))
                  "valid byte range" [offset length])
  (cond
   ((zero? length) 0)
   ((input-port? in) (read-subu8vector bs offset (+ offset length) in))
   ((.has? in .read-bytes-into)
    (let (n (.call in .read-bytes-into bs offset: offset length: length))
      (unless (and (exact-integer? n) (<= 0 n length))
        (error "Invalid .read-bytes-into count" n length))
      n))
   (else
    (let loop ((n 0))
      (if (= n length) n
        (let (byte (object-read-byte in))
          (if (eof-object? byte) n
            (begin (u8vector-set! bs (+ offset n) byte) (loop (1+ n))))))))))

(def (object-read-bytes in length)
  (check-argument (and (exact-integer? length) (>= length 0)) "nonnegative exact integer" length)
  (if (.has? in .object-read-bytes)
    (let (bs (.call in .object-read-bytes length))
      (unless (and (u8vector? bs) (= (u8vector-length bs) length))
        (error "Invalid .object-read-bytes result" bs length))
      bs)
    (let (bs (make-u8vector length))
      (let loop ((offset 0))
        (unless (= offset length)
          (let (n (read-bytes-into in bs offset: offset))
            (when (zero? n) (error "Unexpected end of byte stream" length offset))
            (loop (+ offset n)))))
      bs)))

(def (object-write-bytes out bs offset: (offset 0) length: (length (- (u8vector-length bs) offset)))
  (check-argument (and (exact-integer? offset) (exact-integer? length)
                       (<= 0 offset (+ offset length) (u8vector-length bs)))
                  "valid byte range" [offset length])
  (cond
   ((output-port? out) (write-subu8vector bs offset (+ offset length) out))
   ((.has? out .object-write-bytes)
    (let (result (.call out .object-write-bytes bs offset: offset length: length))
      (unless (eq? result (void)) (error "Invalid .object-write-bytes result" result))))
   (else (for ((i (in-range offset (+ offset length))))
           (object-write-byte out (u8vector-ref bs i)))))
  (void))

;;; Printing objects as per std/misc/repr

(defmethod (@method :pr object)
  (λ (self (port (current-output-port)) (options (current-representation-options)))
    (def (d . l) (for-each (cut display <> port) l))
    (cond
     ((and (object-%instance self) (not (object-%slot-funs self)))
      (d "#" (object->serial-number self) "#;{(inconsistent object)")
      (for-each (lambda (slot) (d " " slot)) (map car (append (object-slots self) (object-defaults self))))
      (d "}"))
     ((.has? self .type .print-representation) ((.@ self .type .print-representation) self port options))
     ((.has? self .type .sexp<-) (write ((.@ self .type .sexp<-) self) port))
     ((.has? self .type) (print-class-object self port options))
     ((.has? self print-representation) (.call self print-representation port options))
     ((.has? self sexp) (write (.@ self sexp) port))
     ;; TODO: have a better fallback
     (else
      (let ()
        (def first? #t)
        (def slots (.all-slots self))
        (def h (or (object-%instance self) (hash)))
        (d "#" (object->serial-number self) " #;{")
        (for-each (lambda (k)
                    (if first? (set! first? #f) (d " "))
                    (d (symbol->string k) ": ")
                    (if (and h (hash-key? h k))
                      (pr (hash-get h k) port options)
                      (d "…")))
                  slots))
      (d "}")))))

(def (print-class-object
      x (port (current-output-port)) (options (current-representation-options)))
  (def (d x) (display x port))
  (def (w x) (write x port))
  (d "#") (d (object->serial-number x)) (d "#;{")
  (try
   (for-each (λ-match ([k . v] (d " (") (w k) (d " ") (prn v) (d ")"))) (.alist x))
   (catch (e) (void)))
  (d "}"))

(.defgeneric (printable-slots x) from: type default: .all-slots slot: .printable-slots)

;;; JSON I/O

(defmethod (@method :write-json object)
  (lambda (self (writer : BufferedWriter) ctx)
    (if (.has? self .type .write-json)
      (let (text (call-with-output-string ""
                   (lambda (port) ((.@ self .type .write-json) self port))))
        (writer.write-string-utf8 text))
      (write-json-object writer ((method-ref self ':json) self) ctx))))
(defmethod (@method :json object)
  (lambda (self)
    (cond
     ;;((.has? self .type .write-json) self) ;; TODO: Uncomment after vyzo/gerbil#595 goes through
     ((.has? self .type .json<-) ((.@ self .type .json<-) self))
     ((.has? self sexp) (object->string (.@ self sexp)))
     (else (hash<-object self)))))

(def (json-string<- type x)
  (string<-json (json<- type x)))
(def (<-json-string type x)
  (<-json type (json<-string x)))

(define-type (methods.string<-json @ [] .json<- .<-json)
  .string<-: (compose string<-json .json<-)
  .<-string: (compose .<-json json<-string))

;;; (Un)Marshaling data to/from bytes
;; The output has to be self-delimited, so marshaling output can be concatenated given the types.
;; A trivial way to satisfy this constraint is for the output to have fixed length,
;; or for the length to be prepended. Another way is to have some terminator value (e.g. 0 in C strings).

(.defgeneric (marshal type x port) slot: .marshal)
(.defgeneric (unmarshal type port) slot: .unmarshal)

(defrule (marshal-product port (val type) ...)
  (begin (marshal type val port) ...))
(defrule (unmarshal-product port type ...)
  (left-to-right values (unmarshal type port) ...))


;;; Converting to/from bytes
;; Unlike with marshaling, these bytes do NOT have to be self-delimited in case length is variable.

;; The bytes<- and its corresponding .bytes<- methods return bytes (a byte vector)
;; that need not be self-delimiting, as contrasted to the marshal method that must output
;; a self-delimiting sequence of bytes. There is usually no difference for a fixed-size data types,
;; but there may be a difference for variable-size types, wherein bytes<- may omit size information
;; that marshal must include.
;; : Bytes <- 'a:Type 'a
(.defgeneric (bytes<- type x) slot: .bytes<-)

;; The <-bytes function and its .<-bytes methods take bytes as output by the bytes<- function,
;; and return an object of the given type that will be equal to the originally encoded object,
;; according to whichever equality predicate makes sense for the data type.
;; : 'a <- 'a:Type Bytes
(.defgeneric (<-bytes type b) slot: .<-bytes)

(define-type (methods.bytes<-marshal @ [] .marshal .unmarshal)
  .bytes<-: (u8vector<-<-marshal .marshal)
  .<-bytes: (<-u8vector<-unmarshal .unmarshal))

(define-type (methods.marshal<-bytes @ [] .<-bytes .bytes<- .Bytes)
  .marshal: (lambda (x port) (marshal .Bytes (.bytes<- x) port))
  .unmarshal: (lambda (port) (.<-bytes (unmarshal .Bytes port))))

(define-type (methods.marshal<-fixed-length-bytes @ [] .<-bytes .bytes<- .length-in-bytes)
  .marshal: (lambda (x port) (write-u8vector* (.bytes<- x) port))
  .unmarshal: (lambda (port) (.<-bytes (unmarshal-n-u8 .length-in-bytes port))))

;;; Converting to/from string

;; : String <- 'a:Type 'a
(.defgeneric (string<- type x) slot: .string<-)

;; : 'a <- 'a:Type String
(.defgeneric (<-string type b) slot: .<-string)


;;; Gambit printer hook for object. See https://git.cons.io/mighty-gerbils/gerbil/issues/589
;;; See also ##inverse-eval.
(defmethod (@method :wr object)
  (lambda (self we)
    (ignore-errors (instantiate-object! self))
    (def inconsistent? (not (object-%slot-funs self)))
    (defvalues (slots h)
      (if inconsistent?
        (values (map car (append (object-slots self) (object-defaults self))) (hash))
        (values (.all-slots self) (object-%instance self))))
    (def style (macro-writeenv-style we))
    (def mark? (eq? style 'mark))
    (def (s x) (unless mark? (##wr-str we x)))
    (def (w x) (##wr we x))
    (def (comma)
      (case style
        ((mark display) (void))
        ((write write-shared pretty-print) (s ","))))
    (def (sn)
      (s "#") (w (object->serial-number self)) (s " #;"))
    (def (wr-fields)
      (def first #t)
      (for-each (lambda (k)
                  (unless mark?
                    (if first
                      (begin
                        (set! first #f)
                        (s "{")
                        (when inconsistent?
                          (s "(inconsistent object) ")))
                      (s " "))
                    (w (string->keyword (symbol->string k)))
                    (s " "))
                  (if (and h (hash-key? h k))
                    (w (hash-get h k))
                    (s "…")))
                slots)
      (s "}"))
    (cond
     ((.has? self .type .write-object)
      ((.@ self .type .write-object) we self))
     ((.has? self .type .sexp<-)
      (comma) (w ((.@ self .type .sexp<-) self)))
     ;;((.has? self .type) (print-class-object self (macro-writeenv-port we) (current-representation-options)))
     ((.has? self write-object) (.call self write-object we))
     ((.has? self sexp) (comma) (w (.@ self sexp)))
     ((.has? self .sexp) (comma) (w (.@ self .sexp)))
     (else (sn) (wr-fields)))))

(defstruct TV (type value) ;; Typed Value
  transparent: #t)
(defmethod (@method :wr TV)
  (lambda (self writeenv)
    (def style (macro-writeenv-style writeenv))
    (def mark? (eq? style 'mark))
    (def (s x) (unless mark? (##wr-str writeenv x)))
    (def (w x) (##wr writeenv x))
    (with ((TV type value) self)
      (if (.has? type write-object)
        ;; write-object specializes :wr
        (let (f (cut (.@ type write-object) value writeenv))
          (case style
            ((mark) (w type) (f))
            ((display) (f))
            ((write write-shared pretty-print)
             (s ",(TV ") (w type) (s " ") (f) (s ")"))))
        (case style
          ((mark) (w type) (w value))
          ((display)
           (w type) (s ":")
           (cond
            ((.has? type .json<-) (s (json-string<- type value)))
            ((.has? type .string<-) (w (string<- type value)))
            ((.has? type .sexp<-) (s (object->string (sexp<- type value))))
            (else (s (object->string (sexp<- type value))))))
          ((write write-shared pretty-print)
           (cond
            ((.has? type .string<-) (s ",(TS ") (w type) (s " ") (w (string<- type value)) (s ")"))
            ((.has? type .sexp<-) (s ",(TV ") (w type) (s " ") (w (sexp<- type value)) (s ")"))
            ((.has? type .json<-) (s ",(TJ ") (w type) (s " ") (w (json-string<- type value)) (s ")"))
            (else (s "#") (w (object->serial-number self))
                  (s " #;(TV ") (w type) (s " ") (w value) (s ")")))))))))

(def (TS type string) (TV type (<-string type string)))
(def (TJ type json-string) (TV type (<-json-string type json-string)))

;; v0.19 no longer forwards Gambit's printer to the Gerbil :wr method.
;; Preserve the installed printer for every other type and participate in
;; both phases of write-shared so repeated references and cycles keep labels.
(let (previous ##wr)
  (##wr-set!
   (lambda (we x)
     (if (or (object? x) (TV? x))
       (let (write-fields (method-ref x ':wr))
         (if (eq? (macro-writeenv-style we) 'mark)
           (when (##wr-mark-begin we x)
             (write-fields x we)
             (##wr-mark-end we x))
           (when (##wr-stamp we x) (write-fields x we))))
       (previous we x)))))
