# Functors and wrappers

These prototypes describe transformations of types, values and functions.

```scheme
(import :clan/poo/fun)
```

## Identity and wrappers

```scheme
Identity => object
Wrapper. => object
Wrap. => object
IdWrap => object
```

Identity passes types, values and functions through unchanged. A wrapper supplies .ap and .unap. The I/O mixin delegates encoding to the underlying descriptor after unwrapping.

```scheme
(import :clan/poo/object)
(.call Identity .bind 4 1+) ;; => 5
```
