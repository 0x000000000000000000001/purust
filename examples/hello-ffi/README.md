# Hello FFI (PureScript + Rust FFI)

**PureScript calling handwritten Rust functions directly, with no `console` port required.**

This example prints the same output as [Hello World](../hello-world/README.md)
(`Hello from purust` and `2 + 2 = 4`), implementing string formatting, integer
addition, and console output in [src/Main.rs](src/Main.rs).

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

Use `--dev` for fast Cargo debug builds, or add `--threaded` to test
multi-threaded `Arc` compilation:

```bash
../../bin/purust --dev --threaded --main Main -o .build/hello-ffi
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

Implement them directly in [src/Main.rs](src/Main.rs):

```rust
use std::rc::Rc;

pub fn Main_greet(name: String) -> String {
    format!("Hello from {}", name)
}

pub fn Main_addInts(a: i64, b: i64) -> i64 {
    ((a as i32).wrapping_add(b as i32)) as i64
}

pub fn Main_printLine(message: String) -> crate::UnknownType {
    crate::Value::Func1(purust_core::Func1::Shared(Rc::new(move |_| {
        println!("{}", purust_core::purust_string_to_utf8_lossy(&message));
        crate::Value::Unit
    })))
}
```

See the [Rust FFI guide](../../docs/ffi.md) for type mappings, UTF-16 string
boundary helpers, and external Cargo crate dependencies (`.rs.cargo.json`).
