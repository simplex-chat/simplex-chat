#!/usr/bin/env bash

set -euo pipefail

cd "$(dirname "$0")/../.."
skipped=(third_party/testsuite third_party/gtest third_party/ply third_party/wasm-c-api third_party/uvwasi third_party/simde munit)
options=()
for name in "${skipped[@]}"; do
  options+=(-c "submodule.$name.update=none")
done
git "${options[@]}" submodule update --init --recursive "$@"
