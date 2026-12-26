#!/bin/sh

# Creates stub static libraries in apps/ios/Libraries/sim so that the iOS app
# links for the simulator without the Haskell core.
# Run from repo root on macOS.

set -eu

IOS_DIR=apps/ios
PBXPROJ=$IOS_DIR/SimpleX.xcodeproj/project.pbxproj
OUT_DIR=$IOS_DIR/Libraries/sim
ARCH=arm64
MIN_IOS=15.0

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

{
    printf '#include <stdint.h>\n#include <stdlib.h>\ntypedef void *chat_ctrl;\ntypedef struct chat_image_info chat_image_info;\n'
    sed -n -e 's/^extern \(char \*chat_migrate_init_key(.*)\);$/\1 { *ctrl = calloc(1, 1); return calloc(1, 1); }/p' -e t \
        -e 's/^extern \(char \*.*\);$/\1 { return calloc(1, 1); }/p' -e t \
        -e 's/^extern \(int .*\);$/\1 { return 0; }/p' -e t \
        -e 's/^extern \(void \*.*\);$/\1 { return 0; }/p' -e t \
        -e 's/^extern \(void .*\);$/\1 {}/p' "$IOS_DIR/SimpleXChat/SimpleX.h" "$IOS_DIR/SimpleXChat/hs_init.c"
} > "$tmp/stubs.c"

if ! grep -q chat_migrate_init_key "$tmp/stubs.c"; then
    echo "Error: no chat_migrate_init_key in SimpleX.h" >&2
    exit 1
fi

xcrun --sdk iphonesimulator clang -arch "$ARCH" -mios-simulator-version-min="$MIN_IOS" -c "$tmp/stubs.c" -o "$tmp/stubs.o"
xcrun ar rcs "$tmp/libstubs.a" "$tmp/stubs.o"

libs=$(sed -n 's/.*isa = PBXFileReference; lastKnownFileType = archive\.ar; path = "\{0,1\}\(lib[^";]*\.a\)"\{0,1\};.*/\1/p' "$PBXPROJ")
if [ -z "$libs" ]; then
    echo "Error: no static library references found in $PBXPROJ" >&2
    exit 1
fi

mkdir -p "$OUT_DIR"
echo "$libs" | while IFS= read -r lib; do
    cp "$tmp/libstubs.a" "$OUT_DIR/$lib"
    echo "$OUT_DIR/$lib"
done
