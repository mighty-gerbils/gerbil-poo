# Byte streams and typed I/O

Use these operations with binary ports or prototype objects implementing the corresponding stream methods.

```scheme
(import :clan/poo/io)
```

## Byte streams

```scheme
(object-read-byte input) => :t
(object-write-byte output byte)
(read-bytes-into input bytes offset: start length: count) => :integer
(object-read-bytes input count) => :u8vector
(object-write-bytes output bytes offset: start length: count)
```

The first argument is always the stream. A prototype supplies procedure slots with the same names prefixed by a dot. For example, `.object-write-byte` takes the byte alone. Bulk operations can be specialized as slots or derived from the single-byte operations. Both write methods must return `(void)`. A single-byte read must return an exact integer from 0 through 255 or the EOF object.

The offset and count are nonnegative exact integers. The offset defaults to zero and the count to the remaining buffer length. `read-bytes-into` returns the exact number copied, between zero and the requested count inclusive, with zero at EOF. `object-read-bytes` returns a bytevector of exactly the requested length and raises on premature EOF. Each operation raises an error if a prototype method returns a value outside its contract.

```scheme
(object-read-bytes (open-input-u8vector #u8(4 5 6)) 2) ;; => #u8(4 5)
```

## Representations

```scheme
(bytes<- type value) => :u8vector
(<-bytes type bytes) => :t
(marshal type value port)
(unmarshal type port) => :t
(TS type string) => TV
(TJ type json-string) => TV
```

Marshalling writes a self-delimiting value. Raw byte conversions follow the descriptor’s own format. TS parses a descriptor-specific string and TJ parses its JSON representation.

## Printing

```scheme
(TV type value) => TV
```

Importing this module installs the prototype printer for Gambit ports. Objects can supply a `sexp` slot or a type-specific representation. The printer participates in `write-shared` so repeated object references retain their identity. Other values go through the previously installed printer.
