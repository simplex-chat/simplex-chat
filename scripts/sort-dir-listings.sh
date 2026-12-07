#!/bin/sh
set -eu

for dir in /project "${CABAL_DIR:-$HOME/.cabal}" "$(ghc --print-global-package-db)"; do
  mkdir -p "$dir" "/unsorted$dir"
  mount --rbind "$dir" "/unsorted$dir"
  disorderfs -o nonempty --multi-user=yes --sort-dirents=yes --reverse-dirents=no --pad-blocks=0 "/unsorted$dir" "$dir"
done
ghc-pkg recache --global
