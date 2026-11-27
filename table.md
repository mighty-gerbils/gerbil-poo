# Persistent table and set protocols

The methods.table prototype derives operations for immutable tables from a concrete implementation. Set<-Table. represents a set by the keys of a table.

```scheme
(import :clan/poo/table)
```

## Table operations

```scheme
(.call table .ref bindings key) => :t
(.call table .acons key value bindings) => :t
(.call table .iter<- bindings) => Iterator
```

The table descriptor supplies the operations. The bindings are a separate value. Iterating yields key/value pairs. Persistent updates return a new value.

## Set iteration

```scheme
(.call set-type .iter<- set) => Iterator
```

The set adapter yields the key from each underlying table entry. A trie set also supports from: for an inclusive lower bound.

```scheme
(import :clan/poo/object :clan/poo/rationaldict :std/iter)
(def dict (RationalDict))
(def entries (.call dict .<-list '((3 . c) (1 . a))))
(for/collect (kv (.call dict .iter<- entries)) kv) ;; => ((1 . a) (3 . c))
```
