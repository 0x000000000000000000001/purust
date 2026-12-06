# Hello World (pure PureScript, no custom FFI)

**One PureScript module. Zero custom Rust files. Standalone native Rust executable.**

This minimal example prints a greeting and computes `2 + 2` in pure PureScript
using only `prelude`, `effect`, and `console`.

Want to call your own Rust functions from PureScript? See
[Hello FFI](../hello-ffi/README.md).

## Build and run

From `examples/hello-world` (with sibling `purust-prelude`, `purust-effect`, and
`purust-console` checkouts next to `purust`):

```bash
cd examples/hello-world
../../bin/purust --main Main -o .build/hello-world
./.build/hello-world
```

Expected output:

```text
Hello from purust
2 + 2 = 4
```

Use `--dev` for fast unoptimized Cargo builds during iteration:

```bash
../../bin/purust --dev --main Main -o .build/hello-world
```

## Source

Everything lives in [src/Main.purs](src/Main.purs):

```purescript
module Main where

import Prelude

import Effect (Effect)
import Effect.Console (log)

plus :: Int -> Int -> Int
plus a b = a + b

main :: Effect Unit
main = do
  log "Hello from purust"
  log ("2 + 2 = " <> show (plus 2 2))
```
