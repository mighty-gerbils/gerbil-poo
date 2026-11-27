(export fun-test)
(import :std/test ../object ../fun)
(def fun-test
  (test-suite "clan/poo/fun"
    (test-case "the identity functor preserves values and morphisms"
      (check (.call Identity .ap #f) => #f)
      (check ((.call Identity .map 1+) 9) => 10)
      (check (.call Identity .bind 9 1+) => 10))))
