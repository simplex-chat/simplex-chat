#!/bin/bash

set -euo pipefail

platform=$1
mkdir -p "$2"
out=$(cd "$2" && pwd)
here=$(cd "$(dirname "$0")" && pwd)

convert -size 1920x1920 "xc:rgb(230,120,20)" "xc:rgb(20,120,230)" -set delay 10 -loop 0 "$out/small-file.gif"
for i in 1 2 3 4 5 6 7 8; do
  convert -size 1920x1920 -seed "$i" xc:gray +noise Random "$out/noise-$i.png"
done
convert -delay 10 -loop 0 "$out"/noise-*.png "$out/large-file.gif"
rm "$out"/noise-*.png
ls -la "$out"

measure() {
  local name=$1 run=$2 box=$3
  echo "### Memory of open animations: $name, frames within $box" | tee -a "$out/summary.md"
  for gif in small-file large-file; do
    echo "- $gif.gif, $(stat -c %s "$out/$gif.gif") bytes:" | tee -a "$out/summary.md"
    $run "$gif.gif" ${box/x/ } 10 20 40 2>&1 | sed 's/^/  - /' | tee -a "$out/summary.md" || true
  done
}

run_on_runner() {
  (cd "$out" && ./animation-memory "$@")
}

run_in_emulator() {
  adb shell "cd /data/local/tmp/animation-memory && ./animation-memory $*"
}

case "$platform" in
  desktop)
    libs=$PWD/apps/multiplatform/common/src/commonMain/cpp/desktop/libs/linux-$(uname -m)
    gcc -O2 -o "$out/animation-memory" "$here/animation-memory.c" "$libs"/libHSrts*_thr-*.so -L"$libs" -lsimplex -Wl,-rpath,"$libs"
    measure "desktop, Linux x86_64" run_on_runner 500x1165
    convert -size 2000x2000 "xc:rgb(230,120,20)" "$out/still.png"
    convert -size 2000x2000 "xc:rgb(230,120,20)" "xc:rgb(20,120,230)" -set delay 10 -loop 0 "$out/outside-bounds.gif"
    echo "### A picked animation outside the bounds of animations, desktop" | tee -a "$out/summary.md"
    run_on_runner picked still.png outside-bounds.gif 500 1165 | sed 's/^/- /' | tee -a "$out/summary.md"
    ;;
  android)
    libs=$PWD/apps/multiplatform/common/src/commonMain/cpp/android/libs/arm64-v8a
    "$ANDROID_NDK_LATEST_HOME/toolchains/llvm/prebuilt/linux-x86_64/bin/aarch64-linux-android26-clang" -O2 \
      -o "$out/animation-memory" "$here/animation-memory.c" -L"$libs" -lsimplex -lsupport -Wl,--allow-shlib-undefined \
      -Wl,-rpath,/data/local/tmp/animation-memory
    adb shell mkdir -p /data/local/tmp/animation-memory
    adb push "$libs"/*.so "$out/animation-memory" "$out/small-file.gif" "$out/large-file.gif" /data/local/tmp/animation-memory > /dev/null
    adb shell chmod 755 /data/local/tmp/animation-memory/animation-memory
    measure "Android arm64 in the emulator" run_in_emulator 1313x3058
    ;;
  *)
    echo "usage: $0 desktop|android <output dir>"
    exit 1
    ;;
esac

if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
  cat "$out/summary.md" >> "$GITHUB_STEP_SUMMARY"
fi
