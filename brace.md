# Brace syntax

Importing this module makes braces construct prototype objects in expression position and match their slots in pattern position.

```scheme
(import :clan/poo/brace)
```

## Construct or match

```scheme
{slot: expression ...}
{(:: self supers ...) slot: expression ...}
```

A literal slot name becomes a symbol. A brace pattern looks up the named slots and matches the corresponding values. The core Gerbil method syntax remains available as @@method.

```scheme
(match {x: 3 y: 4} ({y: value} value)) ;; => 4
```
