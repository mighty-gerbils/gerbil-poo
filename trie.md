# Persistent Patricia tries

A big-endian Patricia trie maps nonnegative integer keys to values. Branch and Skip compress shared key prefixes.

```scheme
(import :clan/poo/trie)
```

## Construct and iterate

```scheme
(SimpleTrie key-type value-type) => object
(SimpleTrieSet element-type) => object
(.call trie-type .iter<- trie [from]) => Iterator
```

Iteration visits keys in increasing order. The optional lower bound is inclusive. Updating a trie preserves the original value.

```scheme
(import :clan/poo/object :clan/poo/number)
(def t (SimpleTrie UInt UInt))
(.call t .ref (.call t .singleton 5 42) 5) ;; => 42
```

## Zippers

```scheme
(.call trie-type .zipper<- trie) => :pair
(.call trie-type .<-zipper zipper) => :t
```

A zipper contains a focused subtree and a path used to rebuild the root. See [the trie zipper notes](doc/triezip.md) for the path representation.
