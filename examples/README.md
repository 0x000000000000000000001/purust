# Examples

Runnable PureScript-to-Rust examples demonstrating pure applications, custom
Rust FFI, and compile-time resource ownership protocols. Want to spin up a new
zero-dependency project anywhere? Run `purust init hello` (see the
[Quickstart](../docs/quickstart.md)).

| Example | Custom Rust FFI | What it shows |
| --- | --- | --- |
| [hello-world](hello-world/README.md) | No | Minimal pure PureScript program printing `Hello from purust` and `2 + 2 = 4` using `prelude`, `effect`, and `console`. |
| [hello-ffi](hello-ffi/README.md) | Yes | Same output (`Hello from purust` and `2 + 2 = 4`) calling handwritten Rust functions (`Main_greet`, `Main_addInts`, `Main_printLine`) with no `console` port. |
| [ffi-session](ffi-session/README.md) | Yes | Compile-time `Open -> Closed` resource protocol over a non-`Clone` Rust session handle, validated in normal (`Rc`) and `--threaded` (`Arc`) modes (including 9 rejected programs). |
| [linearity-lab](linearity-lab/README.md) | Yes | Ownership, Perceus in-place reuse, and FFI resource experiments. |
