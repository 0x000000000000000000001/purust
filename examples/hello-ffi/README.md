# Hello FFI (PureScript + Idiomatic Rust FFI)

**PureScript calling ordinary Rust functions directly, with automatic bridge generation.**

This example prints the same output as [Hello World](../hello-world/README.md)
(`Hello from purust` and `2 + 2 = 4`), implementing string formatting, integer
addition, and console output in plain Rust in [src/Main.rs](src/Main.rs), with no
module prefixes, no manual `Effect` thunks, and no UTF-16 conversions.

## Build and run

From `examples/hello-ffi` (with sibling `purust-prelude` and `purust-effect`
checkouts next to `purust`):

```bash
cd examples/hello-ffi
../../bin/purust --main Main -o .build/hello-ffi
./.build/hello-ffi
```

Expected output:

```text
Hello from purust
2 + 2 = 4
```

Use `--dev` for fast Cargo debug builds:

```bash
../../bin/purust --dev --main Main -o .build/hello-ffi
./.build/hello-ffi
```

## Source

Declare the foreign imports in [src/Main.purs](src/Main.purs):

```purescript
module Main where

import Prelude

import Effect (Effect)

foreign import greet :: String -> String
foreign import addInts :: Int -> Int -> Int
foreign import printLine :: String -> Effect Unit

main :: Effect Unit
main = do
  printLine (greet "purust")
  printLine ("2 + 2 = " <> show (addInts 2 2))
```

Implement them as ordinary Rust in [src/Main.rs](src/Main.rs):

```rust
pub fn greet(name: &str) -> String {
    format!("Hello from {name}")
}

pub fn addInts(a: i32, b: i32) -> i32 {
    a.wrapping_add(b)
}

pub fn printLine(message: &str) {
    println!("{message}");
}
```

See the [Idiomatic Rust FFI guide](../../docs/ffi-idiomatic.md) for generics,
`Option`/`Result`/`Tuple`, records, handles (`&H`, `&mut H`, consuming `H`),
`EffectFnAff` with automatic or cooperative cancellation, and
[docs/ffi.md](../../docs/ffi.md#adding-cargo-crate-dependencies) for root
`Cargo.toml` crate dependencies.
