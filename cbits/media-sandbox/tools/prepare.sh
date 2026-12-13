#!/usr/bin/env bash

set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
if [ ! -e "$root/wabt/third_party/picosha2/picosha2.h" ]; then
  echo "the submodules of cbits/media-sandbox are missing: git submodule update --init --recursive" >&2
  exit 1
fi
if [ -z "${WASI_SDK:-}" ]; then
  export WASI_SDK=$root/generated/wasi-sdk
  [ -x "$WASI_SDK/bin/clang" ] || "$root/tools/wasi-sdk.sh" "$WASI_SDK"
fi
if [ -z "${WASM2C:-}" ]; then
  export WASM2C=$root/generated/wasm2c/out/wasm2c
  [ -x "$WASM2C" ] || "$root/tools/wasm2c.sh" "$root/generated/wasm2c"
fi
"$root/tools/generate.sh"
