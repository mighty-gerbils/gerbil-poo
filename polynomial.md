# Univariate polynomials

A polynomial is a vector of coefficients in ascending degree. The empty vector represents zero.

```scheme
(import :clan/poo/polynomial)
```

## Polynomial arithmetic

```scheme
(.call Polynomial. .add p q) => :vector
(.call Polynomial. .mul p q) => :vector
(.call Polynomial. .division p q) => (values quotient remainder)
```

The .Ring slot selects the coefficient domain and defaults to Real. Division returns both the quotient and remainder.

```scheme
(import :clan/poo/object)
(.call Polynomial. .mul #(1 1) #(1 1)) ;; => #(1 2 1)
```

## Interpolation

```scheme
(lagrange-interpolation polynomial-type xs) => :procedure
```

The returned procedure accepts the ordinates in the same order as the distinct abscissas and returns the interpolating polynomial.
