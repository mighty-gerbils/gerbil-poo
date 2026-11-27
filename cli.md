# Command-line option prototypes

Compose parser specifiers with procedures that consume or update the parsed option table.

```scheme
(import :clan/poo/cli)
```

## Compose options

```scheme
(make-options specifiers [processors [super]]) => object
(->getopt-spec options) => :list
```

The base defaults to options/base. Child option groups inherit their parent’s specifiers and processors. options/backtrace, options/path-config-root and options/help are predefined groups.

## Parse and dispatch

```scheme
(call-with-processed-command-line options argv handler) => :t
```

Processors run before the handler. For commands the handler receives a path and the parsed table. Pass the flattened specifier list to a v0.19 multicall entry point when only its grammar is needed.

```scheme
(import (only-in :std/cli/getopt option))
(def count-options (make-options [(option 'count "-n" "--count" value: string->number)]))
(call-with-processed-command-line count-options ["-n" "3"] (lambda (count: n) n)) ;; => 3
```
