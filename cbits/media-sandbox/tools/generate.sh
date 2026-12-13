#!/usr/bin/env bash

# Generates the module's C into cbits/media-sandbox/generated: the picture libraries and the module's own sources
# compiled to WebAssembly by wasi-sdk, then translated to C by wasm2c.
# WASI_SDK is the directory of wasi-sdk (tools/wasi-sdk.sh), WASM2C the wasm2c of tools/wasm2c.sh; tools/prepare.sh
# provides both.

set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
module=$root/module
gen=$root/generated
work=$gen/work
cc="$WASI_SDK/bin/clang --target=wasm32-wasip1 --sysroot=$WASI_SDK/share/wasi-sysroot -O2 -msimd128"
link="-mexec-model=reactor -Wl,--import-memory -Wl,--stack-first -Wl,-z,stack-size=1048576"
webp_flags="-DNDEBUG -I $root/libwebp"
spng_flags="-DSPNG_STATIC -DSPNG_USE_MINIZ -DMINIZ_NO_STDIO -DMINIZ_NO_TIME -DMINIZ_NO_ARCHIVE_APIS -I $root/libspng/spng -I $root/miniz"
jpeg_flags="-DBMP_SUPPORTED -DPPM_SUPPORTED -DNO_GETENV -DNO_PUTENV -I $module/jpeg -I $root/mozjpeg"
tiff_flags="-I $root/libtiff/libtiff -I $root/zlib $jpeg_flags"
skcms_flags="-DNDEBUG -DSKCMS_HAS_MUSTTAIL=0 -fno-exceptions -fno-rtti -I $root/skcms"

compile() {
  local flags=$1 source object
  shift
  for source in "$@"; do
    object=$work/obj/${source#"$root"/}.o
    mkdir -p "$(dirname "$object")"
    $cc $flags -I "$module" -I "$gen" -I "$root" -c "$source" -o "$object"
    echo "$object"
  done
}

sources() {
  sed "s|^|$root/|" "$module/$1"
}

# the 12- and 16-bit variants of mozjpeg's files, which its CMake build compiles with BITS_IN_JSAMPLE
jpeg_sources() {
  local file bits
  while read -r file bits; do
    if [ -z "$bits" ]; then
      echo "$root/$file"
    else
      echo "#define BITS_IN_JSAMPLE $bits" > "$work/jpeg/${file##*/}-$bits.c"
      echo "#include \"$root/$file\"" >> "$work/jpeg/${file##*/}-$bits.c"
      echo "$work/jpeg/${file##*/}-$bits.c"
    fi
  done < "$module/mozjpeg.txt"
}

python3 -I "$root/tools/sources.py" "$root"
rm -rf "$work" "$gen/image-wasm.c" "$gen/image-wasm.h" "$gen/profiles.h"
mkdir -p "$work/jpeg"
"$WASI_SDK/bin/clang" --version | sed -n 1p
"$WASM2C" --version
python3 -I "$root/tools/profiles.py" "$root/compact-icc-profiles/profiles" > "$gen/profiles.h"
{
  compile "$webp_flags" $(sources libwebp.txt) "$module/webp.c" "$module/frames.c"
  compile "$spng_flags" $(sources libspng.txt) "$module/decode.c" "$module/png.c"
  compile "$jpeg_flags" $(jpeg_sources) "$module/jpeg.c" "$module/jpeg/encode.c"
  compile "$tiff_flags" $(sources libtiff.txt) "$module/tiff.c"
  compile "-DNO_GZIP" $(sources zlib.txt)
  compile "$skcms_flags" $(sources skcms.txt)
  compile "-I $root/skcms" "$module/colour.c"
  compile "-I $root/stb" "$module/stbir.c"
  compile "$spng_flags $jpeg_flags -I $root/stb" "$module/prepare.c"
  compile "" "$module/wuffs.c" "$module/gif.c" "$module/bmp.c" "$module/guest.c"
} > "$work/objects.txt"
echo "$(wc -l < "$work/objects.txt") objects"
$cc $(cat "$work/objects.txt") $link -o "$work/image.wasm"
"$WASM2C" --module-name=image -o "$gen/image-wasm.c" "$work/image.wasm"
python3 -I "$root/tools/check.py" "$gen/image-wasm.c" "$gen/image-wasm.h"
rm -rf "$work"
