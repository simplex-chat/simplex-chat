#!/bin/sh
set -eu

for dir in /project "${CABAL_DIR:-$HOME/.cabal}" "$(ghc --print-global-package-db)"; do
  mkdir -p "/unsorted$dir"
  mount --rbind "$dir" "/unsorted$dir"
  disorderfs -o nonempty,hard_remove --multi-user=yes --sort-dirents=yes --reverse-dirents=no --pad-blocks=0 "/unsorted$dir" "$dir"
done
ghc-pkg recache --global
