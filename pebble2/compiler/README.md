# Pebble 2 Compiler

Pebble 2 is the Go implementation of the Pebble compiler. Build it with Go 1.26
or later and use a C compiler to build Pebble programs.

From this directory, run:

```sh
make
../pebc -run ../examples/bubble_sort.peb
```

The binary is placed next to `../runtime`, so it can compile programs from
other directories. Use `make install` to install it with the runtime, standard
library, and prelude. The [compiler specification](../spec/compiler/README.md)
and [language tests](../tests/README.md) are part of Pebble 2.

## Planned shape

```text
cmd/pebc/            command-line entry point
internal/driver/     compilation orchestration
internal/source/     immutable source files and spans
internal/diagnostic/ structured diagnostics and renderers
internal/syntax/     lexer, parser, and immutable surface tree
internal/module/     import loading and module graph
internal/symbol/     declarations, scopes, and name resolution
internal/types/      concrete TypeID store and interning
internal/sema/       constraints, inference, and checking
internal/hir/        resolved typed IR
internal/mono/       generic specialization
internal/lower/      backend-independent lowering
internal/backend/c/  C emission
internal/toolchain/  C compiler invocation
```

Directories are added when their first real implementation slice begins. We do
not create empty packages merely to mirror this diagram.

## Current implementation

The first vertical slice is complete:

- `internal/source` stores immutable UTF-8 files, byte spans, line indexes, and
  display positions;
- `internal/diagnostic` collects structured diagnostics and renders stable
  color-free text;
- `internal/syntax` defines tokens and implements the lexer, including strict
  literals and nested interpolation modes;
- `internal/syntax` also owns the immutable surface tree and complete-file
  parser: declarations, statements, expression precedence, shared bracket
  terms, type syntax, and bounded local recovery;
- the syntax tests discover the valid and invalid `.peb` files under
  `../tests/lexer` and the expression/type fragments under `../tests/parser`.

The parser corpus also runs the standard library and examples through the Go
implementation so syntax migrations and parser regressions fail ordinary tests.

Run the fast development tests from this directory:

```sh
go test -short ./...
```

Short mode keeps lexer, parser, resolver, checker, typed-IR, and C-emission
coverage. It skips tests that invoke `cc` or run a compiled binary. Run the
full integration suite before a commit that changes backend or runtime
behavior:

```sh
go test ./... -parallel 16
```

The backend integration tests spend most of their time in subprocesses.
`-parallel 16` is the highest value confirmed stable on an 8-core machine.
Higher values can cause the bounded-loop tests' 5-second execution timeout to
fail because of CPU contention.

## Implementation rules

- One compilation owns its mutable state; packages do not expose ambient
  current-module or current-scope globals.
- Source text and the surface tree are immutable after construction.
- Inference variables never enter the concrete type interner.
- Diagnostics are values and are rendered only at the driver boundary.
- Language behavior is exercised primarily through `.peb` files in `../tests`.
- A clean build must be deterministic before persistent caching is attempted.

## Migration

The Go compiler replaces the prototype phase by phase:

1. source database, lexer, and lexer test runner;
2. parser and recovery;
3. modules and name resolution;
4. type storage, inference, and semantic checking;
5. typed IR, generic specialization, and lowering;
6. C backend, runtime ABI, and toolchain driver.
