#!/usr/bin/env bash
# Autonomous self-hosted Rust native build for purust = mu + pbo + purust.
# ZERO Node.js (when a seed binary is present), ZERO purs TAST fork, ZERO iris, ZERO spago CLI.
# Requires only purust (seed binary, or JS fallback) and cargo/rustc.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
HTDOCS="$(cd "$ROOT/../.." && pwd)"
SEED_BIN="${PURUST_SEED_BIN:-$ROOT/bin/purust-native}"
if [[ -z "${PURUST_PBO_DIR:-}" && -d "$HTDOCS/purescript-backend-optimizer-purust" ]]; then
  PBO_DIR="$HTDOCS/purescript-backend-optimizer-purust"
else
  PBO_DIR="${PURUST_PBO_DIR:-$HTDOCS/purescript-backend-optimizer}"
fi
if [[ -z "${PURUST_MU_DIR:-}" && -d "$HTDOCS/mu-purust" ]]; then
  MU_DIR="$HTDOCS/mu-purust"
else
  MU_DIR="${PURUST_MU_DIR:-$HTDOCS/mu}"
fi
LIB_ROOT="${PURUST_LIBRARY_ROOT:-$HTDOCS/purust}"
SPAGO_CACHE="${PURUST_SPAGO_CACHE:-$ROOT/.spago}"
WORK="${PURUST_NATIVE_WORK:-/tmp/purust-native-build}"
OUT_BIN="${PURUST_NATIVE_OUTPUT:-$ROOT/bin/purust-native}"
LTO_MODE="${PURUST_NATIVE_LTO:-off}"
TARGET=""
PROFILE_FLAG=""
KEEP_WORKSPACE=0

while [[ $# -gt 0 ]]; do
  case "$1" in
    --dev) PROFILE_FLAG="--dev"; shift ;;
    --keep-workspace) KEEP_WORKSPACE=1; shift ;;
    --output) OUT_BIN="$2"; shift 2 ;;
    --target) TARGET="$2"; shift 2 ;;
    -h|--help)
      echo "Usage: build-native.sh [--dev] [--keep-workspace] [--target <rust-triple>] [--output <path>]"
      exit 0
      ;;
    *) echo "Unknown option: $1" >&2; exit 1 ;;
  esac
done

if command -v node >/dev/null 2>&1 && [[ -f "$ROOT/tools/embed-native-runtime.mjs" ]]; then
  node "$ROOT/tools/embed-native-runtime.mjs"
fi

SEED_CMD=()
if [[ -x "$SEED_BIN" ]]; then
  SEED_CMD=("$SEED_BIN")
elif [[ -f "$ROOT/bin/purust.js" ]] && command -v node >/dev/null 2>&1; then
  SEED_CMD=(node --expose-gc --stack-size=65536 --max-old-space-size=16384 "$ROOT/bin/purust.js")
else
  echo "Error: neither seed binary ($SEED_BIN) nor bin/purust.js + node found" >&2
  exit 1
fi

rm -rf "$WORK"
mkdir -p "$WORK/output"
ln -s "$ROOT/src" "$WORK/src"
ln -s "$SPAGO_CACHE" "$WORK/.spago"
cp "$ROOT/spago.lock" "$WORK/spago.lock"
cp "$ROOT/Cargo.toml" "$WORK/Cargo.toml"

{
  awk '
    /^package:/ { in_pkg = 1 }
    /^workspace:/ { in_pkg = 0 }
    in_pkg {
      if (/^  test:/) { skip_test = 1; next }
      if (/^  [^ ]/) { skip_test = 0 }
      if (!skip_test) print
    }
  ' "$ROOT/spago.yaml"
  echo "workspace:"
  echo "  packageSet:"
  echo "    registry: 77.10.1"
  echo "  extraPackages:"
  echo "    backend-optimizer:"
  echo "      path: \"$PBO_DIR\""
  echo "    mu:"
  echo "      path: \"$MU_DIR\""
  for d in "$LIB_ROOT"/purust-*; do
    if [[ -d "$d" && -f "$d/spago.yaml" ]]; then
      base="$(basename "$d")"
      pkg="${base#purust-}"
      echo "    $pkg:"
      echo "      path: \"$d\""
    fi
  done
} > "$WORK/spago.yaml"

echo "=== Building purust-native (mu + pbo + purust -> Rust) ==="
flags=(--rust-only --output "$WORK/output" --main Main)
if [[ -n "$PROFILE_FLAG" ]]; then
  flags=("$PROFILE_FLAG" "${flags[@]}")
fi

(
  cd "$WORK"
  "${SEED_CMD[@]}" "${flags[@]}"
)

cf_count="$(find "$WORK/output" -name 'corefn.json' | wc -l | tr -d ' ')"
if [[ "$cf_count" -ne 0 ]]; then
  echo "FAIL: expected 0 corefn.json files in pure in-memory build (found $cf_count)" >&2
  exit 1
fi

mkdir -p "$(dirname "$OUT_BIN")"
OUT_BIN_ABS="$(cd "$(dirname "$OUT_BIN")" && pwd)/$(basename "$OUT_BIN")"
tmp_bin="$(mktemp "$(dirname "$OUT_BIN_ABS")/.purust-native.XXXXXX")"
trap 'rm -f "$tmp_bin"' EXIT

CARGO_ARGS=(build --manifest-path "$WORK/output/purust_output/Cargo.toml" --bin purust_output)
BUILT_SUBDIR="release"
if [[ -n "$PROFILE_FLAG" ]]; then
  BUILT_SUBDIR="debug"
else
  CARGO_ARGS+=(--release)
fi
if [[ -n "$TARGET" ]]; then
  CARGO_ARGS+=(--target "$TARGET")
  BUILT_BIN="$WORK/output/purust_output/target/$TARGET/$BUILT_SUBDIR/purust_output"
else
  BUILT_BIN="$WORK/output/purust_output/target/$BUILT_SUBDIR/purust_output"
fi

CARGO_PROFILE_RELEASE_LTO="$LTO_MODE" cargo "${CARGO_ARGS[@]}"
cp "$BUILT_BIN" "$tmp_bin"
if [[ -z "$PROFILE_FLAG" ]] && command -v strip >/dev/null 2>&1; then
  strip "$tmp_bin" || true
fi
chmod 0755 "$tmp_bin"
mv -f "$tmp_bin" "$OUT_BIN_ABS"
trap - EXIT
echo "=== Built $OUT_BIN_ABS ($(du -h "$OUT_BIN_ABS" | awk '{print $1}')) ==="

if [[ "$KEEP_WORKSPACE" != "1" ]]; then
  rm -rf "$WORK"
fi
