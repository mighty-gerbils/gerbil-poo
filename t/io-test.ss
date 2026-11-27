(export io-test)
(import :std/test :clan/json ../brace ../io ../object ../type)

(def io-test
  (test-suite "clan/poo/io"
    (test-case "short reads preserve the destination outside the slice"
      (def bs (u8vector 9 9 9 9))
      (def in (open-input-u8vector #u8(1 2)))
      (check (read-bytes-into bs in offset: 1 length: 3) => 2)
      (check bs => #u8(9 1 2 9))
      (check (read-bytes-into bs in) => 0)
      (check-exception (object-read-bytes 1 in) true)
      (check (object-read-bytes 0 in) => #u8()))
    (test-case "object streams dispatch on the stream"
      (def port (open-input-u8vector #u8(6 7)))
      (def source {.object-read-byte: (lambda () (read-u8 port))})
      (def sink-port (open-output-u8vector))
      (def sink {.object-write-byte: (cut write-u8 <> sink-port)})
      (check (object-read-bytes 2 source) => #u8(6 7))
      (object-write-bytes #u8(0 6 7 0) sink offset: 1 length: 2)
      (check (get-output-u8vector sink-port) => #u8(6 7)))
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
