(export
  type-test)

(import :std/assert :std/test (only-in :std/struct/option Some)
        :clan/base (only-in ../io bytes<- <-bytes) ../object ../mop ../number ../type)

(defrule (check-rep parse unparse rep obj)
  (begin ;;let ((rep rep) (obj obj))
    (check-equal? (parse rep) obj)
    (check-equal? (unparse obj) rep)))

(def Bytes2 (BytesN 2))

(def type-test
  (test-suite "test suite for clan/poo/type"
    (test-case "optional descriptors preserve their distinct sentinels"
      (def nullable (OrVoid Bool))
      (def maybe (Maybe UInt))
      (def opt (Option Bool))
      (check-equal? (bytes<- nullable (void)) #u8(0))
      (check-equal? (bytes<- nullable #f) #u8(1 0))
      (check-equal? (<-bytes nullable #u8(0)) (void))
      (check-equal? (<-json nullable #f) #f)
      (check-equal? (json<- nullable (void)) (void))
      (check-equal? (bytes<- maybe #f) #u8(0))
      (check-equal? (<-bytes maybe #u8(0)) #f)
      (check-equal? (<-json maybe (json<- maybe 0)) 0)
      (check-equal? (element? opt (Some #f)) #t)
      (check-equal? (element? opt #t) #f)
      (check-equal? (sexp<- opt (Some #f)) '(Some #f))
      (check-equal? (json<- opt #f) [])
      (check-equal? (json<- opt (Some #f)) [#f])
      (check-equal? (<-json opt []) #f)
      (check-equal? (<-json opt [#f]) (Some #f))
      (check-exception (<-json opt [#f #t]) TypeError?)
      (check-equal? (bytes<- opt #f) #u8(0))
      (check-equal? (bytes<- opt (Some #f)) #u8(1 0))
      (check-equal? (<-bytes opt #u8(0)) #f)
      (check-equal? (<-bytes opt #u8(1 0)) (Some #f))
      (check-exception (<-bytes opt #u8(2)) true)
      (check-exception (<-bytes opt #u8()) true)
      (def nested (Option opt))
      (check-equal? (json<- nested (Some #f)) [[]])
      (check-equal? (<-json nested [[#f]]) (Some (Some #f)))
      (check-equal? (<-bytes nested #u8(1 0)) (Some #f)))
    (test-case "simple tests"
      (def MyRange (IntegerRange min: 100 max: 200))
      (map (λ-match ([type element] (assert! (element? type element))))
           [[MyRange 123]
            [MyRange 100]
            [MyRange 200]])
      (map (λ-match ([type element] (assert! (not (element? type element)))))
           [[MyRange 99]
            [MyRange 201]]))
    (test-case "BytesN test"
      (check-equal? (validate Bytes2 #u8(3 5)) #u8(3 5))
      (check-exception (validate Bytes2 'not-even-bytes) TypeError?)
      ;; too small
      (check-exception (validate Bytes2 #u8(3)) TypeError?)
      ;; too big
      (check-exception (validate Bytes2 #u8(3 5 8)) TypeError?)
      (check-rep (.@ Bytes2 .<-json) (.@ Bytes2 .json<-) "080d" #u8(8 13))
      (check-rep (.@ Bytes2 .<-bytes) (.@ Bytes2 .bytes<-) #u8(34 55) #u8(34 55)))
    (test-case "tuple test"
      (def UInt8 (UIntN 8))
      (def t (Tuple UInt8 UInt8 UInt8))
      (check-rep (.@ t .<-json) (.@ t .json<-) [5 8 13] #(5 8 13))
      (check-rep (.@ t .<-bytes) (.@ t .bytes<-) #u8(#x15 #x22 #x37) #(21 34 55)))
    (test-case "function tests"
      (def (f x y) (values 1 x y))
      (check-equal? (values->list ((validate (Fun Number String Symbol <- String Symbol) f) "a" 'b))
                    '(1 "a" b))
      (check-exception ((validate (Fun Any <- String) f) 2 3) true)
      (check-exception ((validate (Fun Any <- Any Any) f) 2 3) true)
      (check-exception ((validate (Fun String Number Number <- Any Any) f) 2 3) true))
    (test-case "Record test"
      (def Foo (Record x: [(UIntN 8)] y: [Bytes32]))
      (def r (object<-alist (list (cons 'x 5) (cons 'y (make-u8vector 32 0)))))
      (check (element? Foo r) => #t)
      (check (element? Foo (.cc r x: 256)) => #f)
      (check (element? Foo (object<-alist '((x . 5)))) => #f)
      (check (element? (Record) (object<-alist [])) => #t))))
