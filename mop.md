# The metaobject protocol

A type descriptor is itself a prototype. Its slots implement membership, validation, external representations and instance construction.

```scheme
(import :clan/poo/mop)
```

## Membership and validation

```scheme
(element? type value) => :t
(validate type value) => :t
(sexp<- type value) => :t
```

Validation may transform a value, for example by wrapping a function with argument and result checks. TypeError? recognizes errors raised by the type protocol.

```scheme
(element? Bool #f) ;; => #t
(validate Bool #t) ;; => #t
```

## Classes and generic functions

```scheme
(.defgeneric (name receiver arg ...) slot: slot)
(define-type (name self supers slot ...) slot-definition ...)
```

A generic reads its method from the receiver. With from: type it reads the method from the receiver’s .type and passes the receiver to it. Class. describes classes and Slot describes individual slots.

## Instances

```scheme
(instance class slot: value ...) => object
(.new class slot-definition ...) => object
```

An instance starts with the class prototype. The class describes each slot’s type and can supply defaults or computed values. A sealed class also rejects undeclared slots during validation.
