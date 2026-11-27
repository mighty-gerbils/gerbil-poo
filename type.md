# Composite type descriptors

Combine descriptors to validate Scheme values and select their JSON or binary representation.

```scheme
(import :clan/poo/type)
```

## Products and sequences

```scheme
(Tuple type ...) => object
(List type) => object
(Pair left right) => object
(BytesN n) => object
```

Tuple values are vectors with one element per descriptor. List accepts homogeneous lists. BytesN accepts bytevectors of exactly n bytes. Tuple unmarshalling reads its fields from left to right.

```scheme
(import :clan/poo/mop :clan/poo/number)
(element? (Tuple UInt Bool) #(4 #f)) ;; => #t
```

## Alternatives and records

```scheme
(Exactly value) => object
(Union type ...) => object
(Record key: descriptor ...) => object
(Sum key: descriptor ...) => object
```

Exactly describes a single value. Record describes named slots. Sum uses a tag to distinguish alternatives. See the module for representation options on individual constructors.

```scheme
(import :clan/poo/mop :clan/poo/number :clan/poo/object)
(def Point (Record x: [Integer] y: [Integer]))
(element? Point (object<-alist '((x . 1) (y . 2)))) ;; => #t
(element? Point (object<-alist '((x . 1))))         ;; => #f
```

## Optional value descriptors

```scheme
(OrVoid type) => object
(Maybe type) => object
(Option type) => object
```

| Descriptor | Absent | Present | JSON encoding |
|---|---|---|---|
| `(OrVoid T)` | `(void)` | a bare T | null or the payload |
| `(Maybe T)` | `#f` | a bare T | false or the payload |
| `(Option T)` | `#f` | `(Some value)` | an empty array or a one-element array |

Use `Some` from `:std/struct/option` when a present payload can itself be false. All three binary encodings use byte 0 for absence and byte 1 followed by the encoded payload for presence.

When migrating old POO declarations, rename the former `Maybe` to `OrVoid` and `OrFalse` to `Maybe`. Applying those renames preserves existing JSON and binary data.
