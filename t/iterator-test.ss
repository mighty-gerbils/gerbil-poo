(export iterator-test)
(import :std/test :std/iter ../object ../number ../trie)
(def iterator-test
  (test-suite "clan/poo/trie iterators"
    (test-case "ordered bindings and inclusive lower bound"
      (def table (SimpleTrie UInt UInt))
      (def t (.call table .<-list '((9 . 90) (1 . 10) (5 . 50))))
      (check (for/collect (kv (.call table .iter<- t 5)) kv) => '((5 . 50) (9 . 90)))
      (check (for/collect (kv (.call table .iter<- t 10)) kv) => []))
    (test-case "set iterators project keys"
      (def s (.call UIntTrieSet .<-list '(8 2 5)))
      (check (for/collect (k (.call UIntTrieSet .iter<- s from: 4)) k) => '(5 8)))))
