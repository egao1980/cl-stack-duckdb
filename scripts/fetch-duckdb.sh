#!/usr/bin/env bash
# Fetch the prebuilt DuckDB shared library (pinned sha256) and build the
# by-value shim into lib/<os>-<arch>/. Linux, macOS, and Windows (Git Bash).
# Usage: ./scripts/fetch-duckdb.sh
# Env: DUCKDB_VERSION (default 2.0.1), DEST_DIR (optional override)
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && pwd)"
DUCKDB_VERSION="${DUCKDB_VERSION:-2.0.1}"

case "$(uname -s)" in
  Linux) os=linux; dd_os=linux ;;
  Darwin) os=darwin; dd_os=osx ;;
  MINGW*|MSYS*|CYGWIN*) os=windows; dd_os=windows ;;
  *) echo "unsupported OS: $(uname -s)" >&2; exit 1 ;;
esac
case "$(uname -m)" in
  x86_64|amd64) arch=amd64 ;;
  aarch64|arm64) arch=arm64 ;;
  *) echo "unsupported arch: $(uname -m)" >&2; exit 1 ;;
esac

ASSET="duckdb-shared-libs-${dd_os}-${arch}.tar.gz"
URL="https://github.com/duckdb/duckdb/releases/download/v${DUCKDB_VERSION}/${ASSET}"
OUT="${DEST_DIR:-$ROOT/lib/${os}-${arch}}"
BUILD="$ROOT/build/duckdb-${DUCKDB_VERSION}-${os}-${arch}"
TGZ="$ROOT/build/${ASSET%.tar.gz}-${DUCKDB_VERSION}.tar.gz"

mkdir -p "$ROOT/build" "$OUT"
if [[ ! -f "$TGZ" ]]; then
  echo "==> download $URL"
  curl -fsSL "$URL" -o "$TGZ.part"
  mv "$TGZ.part" "$TGZ"
fi

want="$(awk -v a="$ASSET" '$2 == a { print $1 }' "$ROOT/scripts/duckdb.sha256")"
[[ -n "$want" ]] || { echo "no pinned sha256 for $ASSET" >&2; exit 1; }
if command -v sha256sum >/dev/null 2>&1; then
  got="$(sha256sum "$TGZ" | awk '{ print $1 }')"
else
  got="$(shasum -a 256 "$TGZ" | awk '{ print $1 }')"
fi
if [[ "$got" != "$want" ]]; then
  echo "sha256 mismatch for $ASSET: got $got, want $want" >&2
  rm -f "$TGZ"
  exit 1
fi

rm -rf "$BUILD"
mkdir -p "$BUILD/dist"
tar -xzf "$TGZ" -C "$BUILD/dist"

case "$os" in
  linux) cp "$BUILD/dist/libduckdb.so" "$OUT/" ;;
  darwin) cp "$BUILD/dist/libduckdb.dylib" "$OUT/" ;;
  windows) cp "$BUILD/dist/duckdb.dll" "$OUT/" ;;
esac

echo "==> build shim -> $OUT"
cmake -S "$ROOT/shim" -B "$BUILD/shim" -DCMAKE_BUILD_TYPE=Release \
  -DDUCKDB_INCLUDE_DIR="$BUILD/dist" >/dev/null
cmake --build "$BUILD/shim" --config Release >/dev/null
case "$os" in
  linux) cp "$BUILD/shim/libcl_stack_duckdb_shim.so" "$OUT/" ;;
  darwin) cp "$BUILD/shim/libcl_stack_duckdb_shim.dylib" "$OUT/" ;;
  windows) cp "$(find "$BUILD/shim" -name 'cl_stack_duckdb_shim.dll' | head -1)" "$OUT/" ;;
esac

ls -la "$OUT"
