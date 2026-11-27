# Functional prototypes

A functional prototype receives the final instance and an inherited implementation.

```scheme
(import :clan/poo/proto)
```

## Composition

```scheme
(compose-proto outer inner) => :procedure
(compose-proto* prototypes) => :procedure
(identity-proto self base) => base
```

The leftmost prototype wraps the others. Each sees the same self. An empty list of prototypes leaves the base intact.

## Instantiation

```scheme
(instantiate-proto prototype base) => :procedure
(instantiate-protos prototype ...) => :procedure
```

The self procedure forwards to the completed instance, including overrides. Delay calls to self until construction finishes. The variadic constructor supplies a base that raises on an unimplemented call.

```scheme
(def (double _self next) (lambda (x) (* 2 (next x))))
((instantiate-proto double 1+) 4) ;; => 10
```
