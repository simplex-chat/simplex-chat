#!/usr/bin/env bash
set -euo pipefail

here=$(cd "$(dirname "$0")" && pwd)
mode=${1:-}
out=${2:-$here/build}

if [ ! -f "$here/kiwi/kiwi/kiwi.h" ]; then
  git -C "$here/../.." submodule update --init --depth 1 apps/layout/kiwi
fi

build() {
  local dir=$1
  shift
  cmake -S "$here" -B "$dir" -DCMAKE_BUILD_TYPE=Release "$@"
  cmake --build "$dir" --parallel
}

run_tests() {
  local dir=$1 frame_ms=$2 failed=0
  shift 2
  "$@" "$dir/sxlayout-api" || failed=1
  "$@" "$dir/sxlayout-records" "$here/tests/records.txt" $frame_ms || failed=1
  "$@" "$dir/sxlayout-conform" "$here/tests/css/fixtures.txt" || failed=1
  return $failed
}

size() {
  local target=$1 library=$2 stripped
  shift 2
  stripped=$(mktemp)
  "$@" -o "$stripped" "$library"
  echo "size $target: $(wc -c < "$stripped") bytes, stripped shared library"
  rm -f "$stripped"
}

case "$mode" in
  linux)
    build "$out/linux-$(uname -m)"
    run_tests "$out/linux-$(uname -m)" "$([ "$(uname -m)" = aarch64 ] && echo 16.7)"
    size "linux-$(uname -m)" "$out/linux-$(uname -m)/libsxlayout.so" strip
    ;;
  armhf)
    build "$out/linux-armhf" -DCMAKE_SYSTEM_NAME=Linux -DCMAKE_SYSTEM_PROCESSOR=armv7l \
      -DCMAKE_C_COMPILER=arm-linux-gnueabihf-gcc -DCMAKE_CXX_COMPILER=arm-linux-gnueabihf-g++ \
      -DCMAKE_C_FLAGS="-march=armv7-a -mthumb -mfpu=neon" -DCMAKE_CXX_FLAGS="-march=armv7-a -mthumb -mfpu=neon" \
      -DCMAKE_EXE_LINKER_FLAGS=-static
    lscpu | grep -i -E '^(model name|vendor id)'
    if "$out/linux-armhf/sxlayout-api" > /dev/null 2>&1 || [ $? -ne 126 ]; then
      echo "32-bit ARM code runs natively"
      run_tests "$out/linux-armhf" 16.7
    else
      echo "32-bit ARM code does not run natively on this runner: qemu-arm, without the frame time bound"
      run_tests "$out/linux-armhf" "" qemu-arm
    fi
    size linux-armhf "$out/linux-armhf/libsxlayout.so" arm-linux-gnueabihf-strip
    ;;
  android)
    for abi in armeabi-v7a arm64-v8a; do
      build "$out/android-$abi" -DCMAKE_TOOLCHAIN_FILE="$ANDROID_NDK/build/cmake/android.toolchain.cmake" \
        -DANDROID_ABI=$abi -DANDROID_PLATFORM=android-26 -DANDROID_STL=c++_static
      size "android-$abi" "$out/android-$abi/libsxlayout.so" "$ANDROID_NDK/toolchains/llvm/prebuilt/linux-x86_64/bin/llvm-strip"
    done
    ;;
  apple)
    build "$out/macos-arm64" -DCMAKE_OSX_ARCHITECTURES=arm64
    run_tests "$out/macos-arm64" ""
    size macos-arm64 "$out/macos-arm64/libsxlayout.dylib" strip -x
    build "$out/macos-x86_64" -DCMAKE_OSX_ARCHITECTURES=x86_64
    size macos-x86_64 "$out/macos-x86_64/libsxlayout.dylib" strip -x
    for sdk in iphoneos iphonesimulator; do
      build "$out/ios-$sdk" -DCMAKE_SYSTEM_NAME=iOS -DCMAKE_OSX_SYSROOT=$sdk -DCMAKE_OSX_ARCHITECTURES=arm64 \
        -DCMAKE_OSX_DEPLOYMENT_TARGET=15.0 -DSXL_TESTS=OFF
      size "ios-$sdk-arm64" "$out/ios-$sdk/libsxlayout.dylib" strip -x
    done
    ;;
  windows)
    build "$out/windows-x86_64" -G "MSYS Makefiles"
    run_tests "$out/windows-x86_64" ""
    size windows-x86_64 "$out/windows-x86_64/libsxlayout.dll" strip
    ;;
  *)
    echo "usage: $0 linux|armhf|android|apple|windows [build directory]" >&2
    exit 2
    ;;
esac
