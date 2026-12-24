#!/usr/bin/env bash

set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
repo=$(cd "$root/../.." && pwd)
fuzz_seconds=${1:-0}
memories=("${@:2}")
[ "${#memories[@]}" -gt 0 ] || memories=(bounds guard)
cc=${SANITIZE_CC:-clang}
out=$root/generated/sanitize

"$root/tools/prepare.sh"
rm -rf "$out"
mkdir -p "$out/crashes"
$cc --version | sed -n 1p

corpus=()
add() {
  local dir=$1 ext
  shift
  for ext in "$@"; do
    while IFS= read -r file; do
      corpus+=("$file")
    done < <(find "$dir" -maxdepth 1 -type f -name "*.$ext" | sort)
  done
}
add "$root/hs-jpeg-turbo/jpeg-turbo/cbits/mozjpeg/testimages" jpg
add "$root/hs-jpeg-turbo/JuicyPixels-spng/cbits/libspng/tests/images" png
add "$root/libtiff/test/images" tiff tif
for dir in pngsuite pngsuite/interlaced testpngs testpngs/badpal testpngs/crashers; do
  add "$root/libpng/contrib/$dir" png
done
add "$root/libwebp/examples" webp
add "$root/libwebp/webp_js" webp
add "$repo/tests/fixtures" jpg png
add "$repo/tests/fixtures/gif" gif
add "$repo/tests/fixtures/webp" webp
echo "${#corpus[@]} inputs"
[ "${#corpus[@]}" -gt 100 ]
mkdir -p "$out/seeds"
for i in "${!corpus[@]}"; do
  cp "${corpus[$i]}" "$out/seeds/$i-$(basename "${corpus[$i]}")"
done

flags=(-O1 -g -fno-omit-frame-pointer -fsanitize=address,undefined -fno-sanitize-recover=undefined -ffp-contract=off
  -DWASM_RT_STACK_DEPTH_COUNT=1 -DWASM_RT_MAX_CALL_STACK_DEPTH=128
  -I "$root" -I "$root/generated" -I "$root/wabt/wasm2c" -I "$root/wabt/third_party/simde")
sources=("$root/host.c" "$root/module.c" "$root/wabt/wasm2c/wasm-rt-mem-impl.c")

for memory in "${memories[@]}"; do
  defines=()
  options=detect_leaks=1
  [ "$memory" = bounds ] && defines=(-DWASM_RT_USE_MMAP=0)
  [ "$memory" = guard ] && options=detect_leaks=1:handle_segv=0:handle_sigbus=0:allow_user_segv_handler=1
  objects=()
  start=$(date +%s)
  for source in "${sources[@]}"; do
    object=$out/$memory-$(basename "$source" .c).o
    $cc "${flags[@]}" "${defines[@]}" -fsanitize=fuzzer-no-link -c "$source" -o "$object"
    objects+=("$object")
  done
  $cc "${flags[@]}" "${defines[@]}" -c "$root/tools/fuzz.c" -o "$out/$memory-replay.o"
  $cc "${flags[@]}" "${defines[@]}" -DFUZZER -c "$root/tools/fuzz.c" -o "$out/$memory-fuzzer.o"
  $cc -fsanitize=address,undefined "${objects[@]}" "$out/$memory-replay.o" -lpthread -lm -o "$out/$memory-replay"
  $cc -fsanitize=fuzzer,address,undefined "${objects[@]}" "$out/$memory-fuzzer.o" -lpthread -lm -o "$out/$memory-fuzzer"
  echo "$memory: built in $(($(date +%s) - start)) s"
  start=$(date +%s)
  if ! MIN_DECODED=1500 ASAN_OPTIONS=$options UBSAN_OPTIONS=print_stacktrace=1:halt_on_error=1 "$out/$memory-replay" "${corpus[@]}" > "$out/$memory-replay.log"; then
    echo "$memory: the replay failed after $(tail -n 1 "$out/$memory-replay.log")"
    exit 1
  fi
  echo "$memory: $(tail -n 1 "$out/$memory-replay.log"), $(($(date +%s) - start)) s in all"
  if [ "$fuzz_seconds" -gt 0 ]; then
    mkdir -p "$out/$memory-corpus"
    ASAN_OPTIONS=$options UBSAN_OPTIONS=print_stacktrace=1:halt_on_error=1 "$out/$memory-fuzzer" -max_total_time="$fuzz_seconds" -timeout=3060 -rss_limit_mb=4096 \
      -max_len=262144 -handle_segv=0 -handle_bus=0 -artifact_prefix="$out/crashes/$memory-" "$out/$memory-corpus" "$out/seeds"
  fi
done
