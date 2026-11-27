# Persistent rational dictionaries

These descriptors adapt gerbil-utils rational dictionaries to the table and set protocols.

```scheme
(import :clan/poo/rationaldict)
```

## Dictionaries and sets

```scheme
(RationalDict [value-type]) => object
RationalSet => object
```

RationalDict defaults to Any for values. Keys are ordered rationals. RationalSet uses the same ordering and presents keys as set elements.

```scheme
(import :clan/poo/object)
(def d (RationalDict))
(.call d .ref (.call d .singleton 1/2 'half) 1/2) ;; => half
```
