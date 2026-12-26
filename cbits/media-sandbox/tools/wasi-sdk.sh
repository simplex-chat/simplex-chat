#!/usr/bin/env bash

set -euo pipefail

sha256() {
  if command -v sha256sum > /dev/null; then
    sha256sum "$@"
  else
    shasum -a 256 "$@"
  fi
}

root=$(cd "$(dirname "$0")/.." && pwd)
dir=$1
case "$(uname -s)-$(uname -m)" in
  Linux-x86_64) host=x86_64-linux ;;
  Linux-aarch64) host=arm64-linux ;;
  Darwin-x86_64) host=x86_64-macos ;;
  Darwin-arm64) host=arm64-macos ;;
  MINGW*-x86_64 | MSYS*-x86_64) host=x86_64-windows ;;
  *) echo "wasi-sdk: no build for $(uname -s)-$(uname -m)" >&2; exit 1 ;;
esac
version=$(sed -n 1p "$root/tools/wasi-sdk.txt")
sha=$(sed -n "s/^$host //p" "$root/tools/wasi-sdk.txt")
archive=wasi-sdk-$version-$host.tar.gz
mkdir -p "$dir"
curl -fsSL -o "$dir/$archive" "https://github.com/WebAssembly/wasi-sdk/releases/download/wasi-sdk-${version%%.*}/$archive"
echo "$sha  $dir/$archive" | sha256 -c -
tar -xzf "$dir/$archive" -C "$dir" --strip-components=1
rm "$dir/$archive"
