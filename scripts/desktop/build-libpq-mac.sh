#!/bin/bash

set -euo pipefail

prefix=$1
version=17.12
sha256=9cf136a703d8ee2f83465c43be4e9e8e7930c82b0bfba13be7e2537be769ac55
export MACOSX_DEPLOYMENT_TARGET

src=$(mktemp -d)
trap 'rm -rf "$src"' EXIT
curl -fsSL --retry 5 -o "$src/postgresql.tar.bz2" "https://ftp.postgresql.org/pub/source/v$version/postgresql-$version.tar.bz2"
echo "$sha256  $src/postgresql.tar.bz2" | shasum -a 256 -c
tar -C "$src" -xjf "$src/postgresql.tar.bz2"
cd "$src/postgresql-$version"
rm -rf "$prefix"
./configure --prefix="$prefix" --without-icu --without-readline --without-zlib
make -j"$(sysctl -n hw.ncpu)" -C src/interfaces/libpq install
make -C src/include install
make -C src/bin/pg_config install
