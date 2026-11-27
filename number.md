# Numeric type descriptors

The arithmetic operations are slots on descriptors. Call the same operation on different descriptors to select the arithmetic domain.

```scheme
(import :clan/poo/number)
```

## Integer domains

```scheme
(IntegerRange min: lower max: upper) => object
(UIntN bits) => object
(IntN bits) => object
(Z/ modulus) => object
```

IntegerRange includes both bounds. UIntN and IntN describe fixed-width integers. Z/ performs arithmetic modulo its modulus.

```scheme
(import :clan/poo/object)
(.call (Z/ 3) .mul 2 2) ;; => 1
```

## Exponentiation

```scheme
(mul-expt<-mul multiply accumulator base exponent) => :t
```

Computes the accumulator times the requested power by repeated squaring. The multiplication procedure determines the domain.

```scheme
(mul-expt<-mul * 3 2 4) ;; => 48
```
