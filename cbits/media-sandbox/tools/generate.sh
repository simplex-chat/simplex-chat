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
read -ra selected <<< "${SANDBOX_PATCHES-*}"

patch_library() {
  local name=$1 patch pattern
  for patch in "$root/patches/$name"/*.patch; do
    for pattern in ${selected[@]+"${selected[@]}"}; do
      if [[ -e $patch && $name/${patch##*/} == $pattern ]]; then
        [ -d "$src/$name" ] || cp -R "$root/$name" "$src/$name"
        patch -s -F 0 -p1 -d "$src/$name" < "$patch"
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
  path $(cat "$module/$1")
}

jpeg_sources() {
  local file bits
  while read -r file bits; do
    if [ -z "$bits" ]; then
      path "$file"
    else
      echo "#define BITS_IN_JSAMPLE $bits" > "$work/jpeg/${file##*/}-$bits.c"
      echo "#include \"$(path "$file")\"" >> "$work/jpeg/${file##*/}-$bits.c"
      echo "$work/jpeg/${file##*/}-$bits.c"
    fi
  done < "$module/mozjpeg.txt"
}

python3 -I "$root/tools/sources.py" "$root"
rm -rf "$work" "$gen/profiles.h"
mkdir -p "$work/jpeg" "$src"
"$WASI_SDK/bin/clang" --version | sed -n 1p
"$WASM2C" --version
patch_library mozjpeg
patch_library stb
patch_library hs-jpeg-turbo
webp_flags="-DNDEBUG -I $root/libwebp"
spng_flags="-DSPNG_STATIC -DSPNG_USE_MINIZ -DMINIZ_NO_STDIO -DMINIZ_NO_TIME -DMINIZ_NO_ARCHIVE_APIS -I $root/libspng/spng -I $root/miniz"
jpeg_flags="-DBMP_SUPPORTED -DPPM_SUPPORTED -DNO_GETENV -DNO_PUTENV -I $(path hs-jpeg-turbo/jpeg-turbo/cbits) -I $(path mozjpeg)"
tiff_flags="-I $root/libtiff/libtiff -I $root/zlib $jpeg_flags"
skcms_flags="-DNDEBUG -DSKCMS_HAS_MUSTTAIL=0 -fno-exceptions -fno-rtti -I $root/skcms"
python3 -I "$root/tools/profiles.py" "$root/compact-icc-profiles/profiles" > "$gen/profiles.h"
{
  compile "$webp_flags" $(sources libwebp.txt) "$module/webp.c" "$module/frames.c"
  compile "$spng_flags" $(sources libspng.txt) "$module/decode.c" "$module/png.c"
  compile "$jpeg_flags" $(jpeg_sources) "$module/jpeg.c" "$(path hs-jpeg-turbo/jpeg-turbo/cbits/encode.c)" \
    "$module/jsimd.c" "$module/jccolor-wasm.c" "$module/jcsample-wasm.c" "$module/jfdctint-wasm.c" "$module/jquanti-wasm.c"
  compile "$tiff_flags" $(sources libtiff.txt) "$module/tiff.c"
  compile "-DNO_GZIP" $(sources zlib.txt)
  compile "$skcms_flags" $(sources skcms.txt)
  compile "-I $root/skcms" "$module/colour.c"
  compile "-I $(path stb)" "$module/stbir.c"
  compile "$spng_flags $jpeg_flags -I $(path stb)" "$module/prepare.c"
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
