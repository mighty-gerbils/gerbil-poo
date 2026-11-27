(export io-test)
(import :std/test :clan/json ../brace ../io ../object ../type)

(def io-test
  (test-suite "clan/poo/io"
    (test-case "short reads preserve the destination outside the slice"
      (def bs (u8vector 9 9 9 9))
      (def in (open-input-u8vector #u8(1 2)))
      (check (read-bytes-into in bs offset: 1 length: 3) => 2)
      (check bs => #u8(9 1 2 9))
      (check (read-bytes-into in bs) => 0)
      (check-exception (object-read-bytes in 1) true)
      (check (object-read-bytes in 0) => #u8()))
    (test-case "object streams dispatch on the stream"
      (def port (open-input-u8vector #u8(6 7)))
      (def source {.object-read-byte: (lambda () (read-u8 port))})
      (def sink-port (open-output-u8vector))
      (def sink {.object-write-byte: (cut write-u8 <> sink-port)})
      (check (object-read-bytes source 2) => #u8(6 7))
      (object-write-bytes sink #u8(0 6 7 0) offset: 1 length: 2)
      (check (get-output-u8vector sink-port) => #u8(6 7)))
    (test-case "bulk methods receive the buffer and range"
      (def in {.read-bytes-into:
               (lambda (bs offset: start length: n)
                 (u8vector-set! bs start n) 1)})
      (check (object-read-bytes in 3) => #u8(3 2 1))
      (def calls [])
      (def out {.object-write-bytes:
                (lambda (bs offset: start length: n)
                  (set! calls (cons (subu8vector bs start (+ start n)) calls)))})
      (check (object-write-bytes out #u8(8 9 10) offset: 1 length: 1) => (void))
      (check calls => [#u8(9)])
      (def port (open-output-u8vector))
      (check (object-write-byte port 17) => (void))
      (check (get-output-u8vector port) => #u8(17)))
    (test-case "writing uses the prototype representation"
      (def p {sexp: 'example})
      (check (call-with-output-string "" (cut write p <>)) => ",example")
      (check (call-with-output-string "" (cut display p <>)) => "example")
      (check (call-with-output-string "" (cut write-shared (list p p) <>))
             => "(#0=,example #0#)"))
    (test-case "typed string reconstruction"
      (def t {.<-string: string-length})
      (def v (TS t "abc"))
      (check (TV-type v) => t)
      (check (TV-value v) => 3))
    (test-case "JSON dispatch consults the type's slots"
      (def t {.json<-: (lambda (x) (.@ x payload))})
      (check (string<-json {.type: t payload: 42}) => "42")
      (def raw {.write-json: (lambda (_ port) (display "false" port))})
      (check (string<-json {.type: raw}) => "false"))))
