#!/usr/bin/env bash

# Generates the sandbox module before the core is built. Without WASI_SDK and WASM2C, it downloads wasi-sdk and builds
# wasm2c into cbits/media-sandbox/generated.

set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
if [ -z "${WASI_SDK:-}" ]; then
  export WASI_SDK=$root/generated/wasi-sdk
  [ -x "$WASI_SDK/bin/clang" ] || "$root/tools/wasi-sdk.sh" "$WASI_SDK"
fi
if [ -z "${WASM2C:-}" ]; then
  export WASM2C=$root/generated/wasm2c/out/wasm2c
  [ -x "$WASM2C" ] || "$root/tools/wasm2c.sh" "$root/generated/wasm2c"
fi
"$root/tools/generate.sh"
