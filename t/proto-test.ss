(export proto-test)
(import :std/test ../proto)

(def proto-test
  (test-suite "clan/poo/proto"
    (test-case "open recursion sees the outermost override"
      (def (base _key) 0)
      (def (sub self super)
        (lambda (key) (if (eq? key 'twice) (* 2 (self 'value)) (super key))))
      (def (override _self super)
        (lambda (key) (if (eq? key 'value) 7 (super key))))
      (def instance (instantiate-proto (compose-proto* [override sub]) base))
      (check (instance 'twice) => 14)
      (check (instance 'absent) => 0)
      (check ((instantiate-proto (compose-proto* []) base) 'value) => 0))))
