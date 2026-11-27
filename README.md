# Gerbil-POO

Gerbil-POO is an implementation of Prototype Object Orientation for Gerbil.
This object model is directly inspired by that of Nix, isomorphic to that of Jsonnet.

### Copyright and License

Copyright 2020 François-René Rideau
Gerbil-POO is distributed under the Apache License, version 2.0. See the file [LICENSE](LICENSE).

### Documentation

The [Scheme Workshop 2021 video](https://youtu.be/2szKoUQoNm8) and the
[associated paper](https://github.com/metareflection/poof).

[Prototype Object Orientation in Gerbil Scheme](doc/poo.md),
a document explaining Gerbil-POO.

[Prototype Object Programming in Gerbil Scheme](doc/prototypes.md),
notes from a talk at LispNYC in November 2020.

### Building and testing on Gerbil v0.19

Use the `gerbil-v0.19` branches of both gerbil-poo and gerbil-utils. The build and test drivers use the v0.19 getopt and multicall APIs. With gerbil-utils on the module search path, run `./build.ss`, then `./unit-tests.ss`.

### Module reference

- [Functional prototypes](proto.md)
- [Prototype objects](object.md)
- [Brace syntax](brace.md)
- [The metaobject protocol](mop.md)
- [Composite type descriptors](type.md)
- [Byte streams and typed I/O](io.md)
- [Numeric type descriptors](number.md)
- [Finite fields](fq.md)
- [Univariate polynomials](polynomial.md)
- [Functors and wrappers](fun.md)
- [Persistent table and set protocols](table.md)
- [Persistent Patricia tries](trie.md)
- [Persistent rational dictionaries](rationaldict.md)
- [Tracing prototype operations](debug.md)
- [Command-line option prototypes](cli.md)

### HACKING

If you'd like to build your own object system, with its own optimized meta-object protocol
to implement objects efficiently, come join the team!

See the [doc/TODO.md](doc/TODO.md) document for projects.
