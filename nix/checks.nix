{ pkgs, packages }:
let
  manifest = builtins.fromJSON (builtins.readFile ../package.json);
in
{
  build = packages.purust;

  smoke = pkgs.runCommand "purust-cli-smoke" { } ''
    export HOME=$TMPDIR/home
    mkdir -p "$HOME"

    ${packages.purust}/bin/purust --version > version.log
    grep -Fx "purust ${manifest.version}" version.log

    ${packages.purust}/bin/purust --help > help.log
    grep -q "Usage:" help.log

    if ${packages.purust}/bin/purust --main Missing 2> err.log; then
      echo "purust unexpectedly succeeded with no PureScript sources" >&2
      exit 1
    fi
    grep -qi "error\|not found\|missing\|main\|spago" err.log

    touch "$out"
  '';

  # Compile and run both `purust init` and a custom PureScript + idiomatic Rust
  # FFI app completely offline via embedded mu and Cargo (no purs, no purs-tast).
  application = pkgs.runCommandCC "purust-mu-rust-application"
    {
      nativeBuildInputs = [
        packages.purust
        pkgs.rustc
        pkgs.cargo
      ];
    } ''
    export HOME=$TMPDIR/home
    export CARGO_HOME=$TMPDIR/cargo-home
    export CARGO_NET_OFFLINE=true
    mkdir -p "$HOME" "$CARGO_HOME"

    # Provide a local system-allocator shim for mimalloc so Cargo compiles
    # completely offline inside the networkless Nix build sandbox.
    mkdir -p offline-alloc/src
    cat > offline-alloc/Cargo.toml <<'TOML'
[package]
name = "mimalloc"
version = "0.1.32"
edition = "2021"
TOML
    cat > offline-alloc/src/lib.rs <<'RUST'
use std::alloc::{GlobalAlloc, Layout, System};

pub struct MiMalloc;

unsafe impl GlobalAlloc for MiMalloc {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        System.alloc(layout)
    }

    unsafe fn dealloc(&self, ptr: *mut u8, layout: Layout) {
        System.dealloc(ptr, layout)
    }

    unsafe fn alloc_zeroed(&self, layout: Layout) -> *mut u8 {
        System.alloc_zeroed(layout)
    }

    unsafe fn realloc(&self, ptr: *mut u8, layout: Layout, new_size: usize) -> *mut u8 {
        System.realloc(ptr, layout, new_size)
    }
}

#[no_mangle]
pub extern "C" fn mi_option_set_default(_option: std::ffi::c_int, _value: std::ffi::c_long) {}

#[no_mangle]
pub extern "C" fn mi_heap_new() -> *mut std::ffi::c_void {
    std::ptr::null_mut()
}

#[no_mangle]
pub extern "C" fn mi_heap_malloc_aligned(
    _heap: *mut std::ffi::c_void,
    _size: usize,
    _align: usize,
) -> *mut std::ffi::c_void {
    std::ptr::null_mut()
}

#[no_mangle]
pub extern "C" fn mi_heap_zalloc_aligned(
    _heap: *mut std::ffi::c_void,
    _size: usize,
    _align: usize,
) -> *mut std::ffi::c_void {
    std::ptr::null_mut()
}

#[no_mangle]
pub extern "C" fn mi_heap_realloc_aligned(
    _heap: *mut std::ffi::c_void,
    _p: *mut std::ffi::c_void,
    _newsize: usize,
    _align: usize,
) -> *mut std::ffi::c_void {
    std::ptr::null_mut()
}
RUST
    cat > offline-alloc.toml <<'TOML'
[dependencies]
mimalloc = { path = "offline-alloc" }
TOML
    ALLOC_TOML="$PWD/offline-alloc.toml"

    purust init starter
    (
      cd starter
      purust --dev --cargo-toml "$ALLOC_TOML" --main Main -o starter-app
      test "$(./starter-app)" = "Hello from purust, PureScript! fib(10) = 55"
    )

    mkdir -p custom/src
    cat > custom/spago.yaml <<'YAML'
package:
  name: nix-probe
  dependencies: []
workspace: {}
YAML
    cat > custom/src/Main.purs <<'PURS'
module Main where

foreign import data Effect :: Type -> Type
foreign import data Unit :: Type

foreign import greet :: String -> String
foreign import addInts :: Int -> Int -> Int
foreign import printResult :: String -> Int -> Effect Unit

main :: Effect Unit
main = printResult (greet "Nix") (addInts 40 2)
PURS
    cat > custom/src/Main.rs <<'RUST'
pub fn greet(name: &str) -> String {
    format!("Hello from purust {name}")
}

pub fn addInts(a: i32, b: i32) -> i32 {
    a.wrapping_add(b)
}

pub fn printResult(label: &str, value: i32) {
    println!("{label}: {value}");
}
RUST
    (
      cd custom
      purust --dev --cargo-toml "$ALLOC_TOML" --main Main -o nix-probe
      test "$(./nix-probe)" = "Hello from purust Nix: 42"
    )

    touch "$out"
  '';
}
