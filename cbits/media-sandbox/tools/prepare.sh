#!/usr/bin/env bash

set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
if [ ! -e "$root/wabt/third_party/picosha2/picosha2.h" ]; then
  echo "the submodules of cbits/media-sandbox are missing: scripts/ci/submodules.sh" >&2
  exit 1
fi
host=$(uname -sm | tr ' ' -)
if [ -z "${WASI_SDK:-}" ]; then
  export WASI_SDK=$root/generated/wasi-sdk-$(sed -n 1p "$root/tools/wasi-sdk.txt")-$host
  [ -x "$WASI_SDK/bin/clang" ] || "$root/tools/wasi-sdk.sh" "$WASI_SDK"
fi
if [ -z "${WASM2C:-}" ]; then
  commit=$(git -C "$root/wabt" rev-parse --short=16 HEAD 2> /dev/null) && changes=$(git -C "$root/wabt" status --porcelain --ignore-submodules=none 2> /dev/null) &&
    [ -z "$changes" ] || commit=
  wasm2c=$root/generated/wasm2c-$commit-$host
  export WASM2C=$wasm2c/out/wasm2c
  [ -n "$commit" ] && [ -x "$WASM2C" ] || "$root/tools/wasm2c.sh" "$wasm2c"
fi
inputs=
if tree=$(git -C "$root" rev-parse HEAD:./ 2> /dev/null) && changes=$(git -C "$root" status --porcelain --ignore-submodules=none -- . 2> /dev/null) &&
  [ -z "$changes" ]; then
  inputs="$tree $WASI_SDK $WASM2C"
fi
if [ -n "$inputs" ] && [ -e "$root/generated/image-wasm.c" ] && [ "$(cat "$root/generated/inputs" 2> /dev/null)" = "$inputs" ]; then
  echo "the module is generated from these sources"
  exit 0
fi
rm -f "$root/generated/inputs"
"$root/tools/generate.sh"
[ -z "$inputs" ] || echo "$inputs" > "$root/generated/inputs"
