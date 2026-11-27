# Prototype objects

Objects inherit named slots from an ordered list of prototypes. The first lookup computes the precedence list and a slot value is cached when forced.

```scheme
(import :clan/poo/object)
```

## Construct and combine

```scheme
(object<-alist entries supers: supers defaults: defaults) => object
(.mix super ...) => object
(.cc object key: value ...) => object
```

Association-list keys are symbols. Mixing uses C3 precedence. A carbon copy replaces the specified slot definitions and preserves the source object.

```scheme
(def p (object<-alist '((x . 2))))
(.ref (.cc p x: 9) 'x) ;; => 9
(.ref p 'x)             ;; => 2
```

## Read slots

```scheme
(.ref object slot) => :t
(.@ object slot ...) => :t
(.call object slot arg ...) => :t
(.has? object slot ...) => :boolean
```

Use .ref for a computed symbol. The .@ syntax follows a path of literal names. `.has?` follows the same path as `.@`. It forces intermediate slots to find the next receiver. For a nonempty path, a missing slot or a non-object receiver at any step returns `#f`. The final slot is checked for presence without forcing its value, so a slot containing `#f` is present.

```scheme
(.has? (object<-alist '((enabled . #f))) enabled) ;; => #t
```

## Inspect and update

```scheme
(.all-slots object) => :list
(.alist object) => :list
(.put! object slot value)
(force-object object) => object
```

Listing slot names leaves values lazy. Converting to an association list forces them. .put! writes the cached value on the instance.

## Slot definitions

```scheme
(.o (slot expression) ...)
(.def name (slot expression) ...)
(with-slots (slot ...) object body ...)
```

A slot can use the final receiver to read an overridden value. An inherited computation can also call its predecessor. For the slot forms, inheritance order and executable examples, see [Prototype Object Orientation in Gerbil Scheme](doc/poo.md).
