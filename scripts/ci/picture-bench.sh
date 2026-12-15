#!/usr/bin/env bash

set -euo pipefail

prefix=("$@")

build() {
  ${prefix[@]+"${prefix[@]}"} "$@" < /dev/null
}

sizes() {
  echo "Sizes $1:"
  find dist-newstyle \( -path '*/cbits/media-sandbox/module.o' -o -name 'libHSsimplex-chat-*.a' \) -exec ls -l {} +
  find dist-newstyle -path '*/cbits/media-sandbox/module.o' -exec size {} +
}

while read -r patches; do
  build env SANDBOX_PATCHES="$patches" cbits/media-sandbox/tools/prepare.sh
  build cabal bench picture-bench --enable-tests --benchmark-options=picture-bench.md
  { echo "#### Patches: \`$patches\`"; cat picture-bench.md; } >> "$GITHUB_STEP_SUMMARY"
done <<< "${VARIANTS:-*}"
if [ -n "${BENCH_CC:-}" ]; then
  sizes "before the C options"
  printf 'package simplex-chat\n    ghc-options:%s\n' "$(printf ' -optc%s' $BENCH_CC)" >> cabal.project.local
  build cbits/media-sandbox/tools/prepare.sh
  touch cbits/media-sandbox/module.c
  build cabal build lib:simplex-chat --enable-tests -v2 > bench-cc.log || { tail -n 60 bench-cc.log; exit 1; }
  grep -m1 -E -- "-optc-O.*cbits/media-sandbox/module\.c|cbits/media-sandbox/module\.c.*-optc-O" bench-cc.log | tr ' ' '\n' | grep -- "^-optc-O" || { echo "::error::no compile of module.c with the C options"; tail -n 60 bench-cc.log; exit 1; }
  sizes "with $BENCH_CC"
  build cabal bench picture-bench --enable-tests --benchmark-options=picture-bench.md
  { echo "#### Patches: \`*\`, C options: \`$BENCH_CC\`"; cat picture-bench.md; } >> "$GITHUB_STEP_SUMMARY"
fi
