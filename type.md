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
(Maybe type) => object
(OrFalse type) => object
```

The POO descriptor `(Maybe type)` uses `(void)` for absence, including JSON null. Its sentinel corresponds to `:clan/orvoid`. The descriptor `(OrFalse type)` uses `#f` for absence and corresponds to `:clan/maybe`. Both binary encodings use tag byte 0 for absence and tag byte 1 followed by the payload for presence.
