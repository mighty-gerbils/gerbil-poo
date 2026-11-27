# Tracing prototype operations

DDT prints typed intermediate values to the error port. trace-poo wraps inherited procedure slots for call tracing.

```scheme
(import :clan/poo/debug)
```

## Tracing

```scheme
(trace-poo object [name]) => object
(DDT tag type expression) => :t
```

DDT returns the value of the final expression. A false tag skips printing and still evaluates the final expression. Provide an explicit trace name for objects without a sexp slot.

```scheme
(DDT #f #f (+ 2 3)) ;; => 5
```
