# Finite fields

Field descriptors provide arithmetic over an extension field with a chosen polynomial basis.

```scheme
(import :clan/poo/fq)
```

## Field operations

```scheme
(F_q p n xn) => object
F_2^8 => object
F_2^64 => object
F_2^256 => object
```

Supply the characteristic, extension degree and reduction coefficients. The binary descriptors represent field elements as integers. Their operations are intended for algebra and make no constant-time guarantee.

```scheme
(import :clan/poo/object)
(.call F_2^8 .mul #x57 #x83) ;; => #xc1
```
