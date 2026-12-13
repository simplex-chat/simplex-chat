#!/usr/bin/env bash

# Builds wasm2c of the wabt submodule with patches/wabt in the directory $1; the binary is $1/out/wasm2c.

set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
build=$1
rm -rf "$build"
mkdir -p "$build/wabt"
tar -C "$root/wabt" --exclude=./.git --exclude=./third_party/testsuite --exclude=./third_party/gtest -cf - . | tar -C "$build/wabt" -xf -
for patch in "$root"/patches/wabt/*.patch; do
  patch -s -F 0 -p1 -d "$build/wabt" -i "$patch"
done
cmake -S "$build/wabt" -B "$build/out" -DCMAKE_BUILD_TYPE=Release -DBUILD_TESTS=OFF -DBUILD_LIBWASM=OFF -DWITH_WASI=OFF
cmake --build "$build/out" --target wasm2c --parallel
