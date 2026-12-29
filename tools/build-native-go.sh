#!/usr/bin/env bash
# Autonomous Go native build for purust = mu + pbo + purust.
# ZERO Node.js, ZERO purs TAST fork, ZERO iris, ZERO spago CLI.
# Requires only gopurs (native binary) and Go.
set -euo pipefail

ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
HTDOCS="$(cd "$ROOT/../.." && pwd)"
GOPURS_BIN="${GOPURS_BIN:-$HTDOCS/gopurs/gopurs/bin/gopurs}"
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
LIB_ROOT="${GOPURS_LIBRARY_ROOT:-$HTDOCS/gopurs}"
SPAGO_CACHE="${PURUST_SPAGO_CACHE:-$ROOT/.spago}"
WORK="${PURUST_NATIVE_WORK:-/tmp/purust-native-build}"
OUT_BIN="${PURUST_NATIVE_OUTPUT:-$ROOT/bin/purust-native}"
GOPROXY_VAL="${PURUST_GOPROXY:-off}"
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
      echo "Usage: build-native.sh [--dev] [--keep-workspace] [--target <os-arch>] [--output <path>]"
      exit 0
      ;;
    *) echo "Unknown option: $1" >&2; exit 1 ;;
  esac
done

if [[ ! -x "$GOPURS_BIN" ]]; then
  echo "Error: gopurs executable not found: $GOPURS_BIN" >&2
  exit 1
fi

if command -v node >/dev/null 2>&1 && [[ -f "$ROOT/tools/embed-native-runtime.mjs" ]]; then
  node "$ROOT/tools/embed-native-runtime.mjs"
fi

rm -rf "$WORK"
mkdir -p "$WORK/output"
ln -s "$ROOT/src" "$WORK/src"
ln -s "$SPAGO_CACHE" "$WORK/.spago"
cp "$ROOT/spago.lock" "$WORK/spago.lock"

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
  if [[ -n "${PURUST_PURLOG_DIR:-}" && -d "$PURUST_PURLOG_DIR" ]]; then
    echo "    purlog:"
    echo "      path: \"$PURUST_PURLOG_DIR\""
  else
    echo "    purlog:"
    echo "      git: https://github.com/0x000000000000000000001/purlog.git"
    echo "      ref: ab8023cc7a832726b90942d65002c73085f0842d"
  fi
  echo "    purwgsl-kernel:"
  echo "      path: \"$HTDOCS/purwgsl/kernel\""
  for d in "$LIB_ROOT"/gopurs-*; do
    if [[ -d "$d" && -f "$d/spago.yaml" ]]; then
      base="$(basename "$d")"
      pkg="${base#gopurs-}"
      echo "    $pkg:"
      echo "      path: \"$d\""
    fi
  done
} > "$WORK/spago.yaml"

cat > "$WORK/output/go.mod" <<'GOMOD'
module gopurs/output

go 1.24.0

require github.com/dlclark/regexp2 v1.11.5
GOMOD
if [[ -f "$LIB_ROOT/gopurs-strings/go.sum" ]]; then
  cp "$LIB_ROOT/gopurs-strings/go.sum" "$WORK/output/go.sum"
else
  cat > "$WORK/output/go.sum" <<'GOSUM'
github.com/dlclark/regexp2 v1.11.5 h1:Q/sSnsKerHeCkc/jSTNq1oCm7KiVgUMZRDUoRu0JQZQ=
github.com/dlclark/regexp2 v1.11.5/go.mod h1:DHkYz0B9wPfa6wondMfaivmHpzrQ3v9q8cnmRbL6yW8=
GOSUM
fi

echo "=== Building purust-native (mu + pbo + purust -> Go) ==="
flags=(--spago --main Main)
if [[ -n "$PROFILE_FLAG" ]]; then
  flags=("$PROFILE_FLAG" "${flags[@]}")
fi

(
  cd "$WORK"
  GOPURS_DAEMON=0 \
  GOPURS_GO_PACKAGES=1 \
  GOPURS_GO_PACKAGE_OVERLAY=1 \
  GOPURS_BUILD_MANIFEST=1 \
  "$GOPURS_BIN" "${flags[@]}"
)

cf_count="$(find "$WORK/output" -name 'corefn.json' | wc -l | tr -d ' ')"
if [[ "$cf_count" -ne 0 ]]; then
  echo "FAIL: expected 0 corefn.json files in pure in-memory build (found $cf_count)" >&2
  exit 1
fi

mkdir -p "$(dirname "$OUT_BIN")"
OUT_BIN_ABS="$(cd "$(dirname "$OUT_BIN")" && pwd)/$(basename "$OUT_BIN")"
tmp_bin="$(mktemp "$(dirname "$OUT_BIN_ABS")/.purust-native.XXXXXX")"
GO_ENV=(GOWORK=off "GOPROXY=$GOPROXY_VAL" GOTOOLCHAIN=local)
if [[ -n "$TARGET" ]]; then
  GOOS_VAL="${TARGET%%-*}"
  GOARCH_VAL="${TARGET#*-}"
  GO_ENV+=("GOOS=$GOOS_VAL" "GOARCH=$GOARCH_VAL")
fi
(
  cd "$WORK/output"
  env "${GO_ENV[@]}" go build -trimpath -ldflags="-s -w" -o "$tmp_bin" ./main
)
chmod 0755 "$tmp_bin"
mv -f "$tmp_bin" "$OUT_BIN_ABS"
echo "=== Built $OUT_BIN_ABS ($(du -h "$OUT_BIN_ABS" | awk '{print $1}')) ==="

if [[ "$KEEP_WORKSPACE" != "1" ]]; then
  rm -rf "$WORK"
fi
