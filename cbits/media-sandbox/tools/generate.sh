#!/usr/bin/env bash

set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
if command -v cygpath > /dev/null; then
  root=$(cygpath -m "$root")
fi
module=$root/module
gen=$root/generated
work=$gen/work
src=$work/src
cc="$WASI_SDK/bin/clang --target=wasm32-wasip1 --sysroot=$WASI_SDK/share/wasi-sysroot -O2 -msimd128 -ffile-prefix-map=$root=."
link="-mexec-model=reactor -Wl,--import-memory -Wl,--stack-first -Wl,-z,stack-size=1048576"
read -ra selected <<< "${SANDBOX_PATCHES-*} libwebp/*"

patch_library() {
  local name=$1 dir=$2 patch pattern
  for patch in "$root/patches/$name"/*.patch; do
    for pattern in ${selected[@]+"${selected[@]}"}; do
      if [[ -e $patch && $name/${patch##*/} == $pattern ]]; then
        [ -d "$src/${dir%%/*}" ] || cp -R "$root/${dir%%/*}" "$src/${dir%%/*}"
        patch -s -F 0 -p1 -d "$src/$dir" < "$patch"
        echo "patched by $name/${patch##*/}"
        break
      fi
    done
  done
}

path() {
  local file
  for file in "$@"; do
    if [ -d "$src/${file%%/*}" ]; then
      echo "$src/$file"
    else
      echo "$root/$file"
    fi
  done
}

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
  path $(tr -d '\r' < "$module/$1")
}

python3 -I "$root/tools/sources.py" "$root"
rm -rf "$work" "$gen/profiles.h"
mkdir -p "$src" "$work/libpng"
"$WASI_SDK/bin/clang" --version | sed -n 1p
"$WASM2C" --version
patch_library mozjpeg hs-jpeg-turbo/jpeg-turbo/cbits/mozjpeg
patch_library hs-jpeg-turbo hs-jpeg-turbo
patch_library libwebp libwebp
webp_flags="-DNDEBUG -I $(path libwebp)"
png_flags="-I $work/libpng -I $root/libpng -I $root/zlib"
awk -f "$root/libpng/scripts/options.awk" out="$work/libpng/pnglibconf.pre" version=search "$root/libpng/pngconf.h" "$root/libpng/scripts/pnglibconf.dfa" "$module/libpng.dfa"
awk -f "$root/libpng/scripts/options.awk" out="$work/libpng/pnglibconf.dfn" "$work/libpng/pnglibconf.pre"
echo '#include "pnglibconf.dfn"' > "$work/libpng/pnglibconf.c"
$cc -E -I "$work/libpng" -I "$root/zlib" "$work/libpng/pnglibconf.c" > "$work/libpng/pnglibconf.out"
awk -f "$root/libpng/scripts/dfn.awk" out="$work/libpng/pnglibconf.h" "$work/libpng/pnglibconf.out"
jpeg_flags="-DNO_GETENV -DNO_PUTENV -I $(path hs-jpeg-turbo/jpeg-turbo/cbits) -I $(path hs-jpeg-turbo/jpeg-turbo/cbits/mozjpeg)"
tiff_flags="-I $root/libtiff/libtiff -I $root/zlib $jpeg_flags"
skcms_flags="-DNDEBUG -DSKCMS_HAS_MUSTTAIL=0 -fno-exceptions -fno-rtti -I $root/skcms"
python3 -I "$root/tools/profiles.py" "$root/compact-icc-profiles/profiles" > "$gen/profiles.h"
{
  compile "$webp_flags" $(sources libwebp.txt) "$module/webp.c" "$module/frames.c"
  compile "$png_flags" $(sources libpng.txt) "$module/decode.c" "$module/png.c"
  compile "$jpeg_flags" $(sources mozjpeg.txt) "$(path hs-jpeg-turbo/jpeg-turbo/cbits/wrapper)"/j*.c "$module/jpeg.c" "$(path hs-jpeg-turbo/jpeg-turbo/cbits/encode.c)" \
    "$module/jsimd.c" "$module/jccolor-wasm.c" "$module/jcsample-wasm.c" "$module/jfdctint-wasm.c" "$module/jquanti-wasm.c" "$module/jdcolor-wasm.c" \
    "$module/jdsample-wasm.c" "$module/jidctint-wasm.c"
  compile "$tiff_flags" $(sources libtiff.txt) "$module/tiff.c"
  compile "-DNO_GZIP" $(sources zlib.txt)
  compile "$skcms_flags" $(sources skcms.txt)
  compile "-I $root/skcms" "$module/colour.c"
  compile "-I $root/stb_image_resize" "$module/stbir.c"
  compile "$jpeg_flags -I $root/stb_image_resize" "$module/prepare.c"
  compile "" "$module/wuffs.c" "$module/gif.c" "$module/bmp.c" "$module/guest.c"
} > "$work/objects.txt"
echo "$(wc -l < "$work/objects.txt") objects"
$cc $(cat "$work/objects.txt") $link -o "$work/image.wasm"
"$WASM2C" --module-name=image -o "$work/image-wasm.c" "$work/image.wasm"
python3 -I "$root/tools/check.py" "$work/image-wasm.c" "$work/image-wasm.h"
changed=
for file in image-wasm.c image-wasm.h; do
  if ! cmp -s "$work/$file" "$gen/$file"; then
    mv "$work/$file" "$gen/$file"
    changed=1
  fi
done
rm -rf "$work"
[ -z "$changed" ] || touch "$root/module.c"
