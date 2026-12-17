#!/bin/bash

set -euo pipefail

function readlink() {
  echo "$(cd "$(dirname "$1")"; pwd -P)"
}
root_dir="$(dirname "$(dirname "$(readlink "$0")")")"
src=$root_dir/apps/multiplatform/common/src/commonMain/cpp/desktop/qt
dest=$root_dir/apps/multiplatform/common/src/commonMain/cpp/desktop/libs/windows-x86_64/qt

qt_url=https://download.qt.io/online/qtsdkrepository/windows_x86/desktop/qt6_6121/qt6_6121_msvc2022_64/qt.qt6.6121.win64_msvc2022_64/6.12.1-0-202611180427
seven_zip=$(command -v 7z || echo "/c/Program Files/7-Zip/7z.exe")
cmake=$(command -v "/c/Program Files/CMake/bin/cmake.exe" || command -v cmake)

work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
archives=${QT_ARCHIVES:-$work/archives}
mkdir -p "$archives"

download() {
  local url=$1 file=$archives/$2 sha256=$3
  if ! [ -f "$file" ] || ! echo "$sha256  $file" | sha256sum -c --quiet -; then
    curl --tlsv1.2 -fsSL "$url" -o "$file"
    echo "$sha256  $file" | sha256sum -c -
  fi
}

download "${qt_url}qtbase-Windows-Windows_11_24H2-MSVC2022-Windows-Windows_11_24H2-X86_64.7z" qtbase.7z 7e96dac9569f350c4e328be9f4a53ed18175ebfeec3e997cdd16832582ceb71e
download "${qt_url}qtdeclarative-Windows-Windows_11_24H2-MSVC2022-Windows-Windows_11_24H2-X86_64.7z" qtdeclarative.7z 00e0c3b59893fdb19379a50d695a795ba0264c5038c99b6f291f5b42752ebbe1

for archive in qtbase qtdeclarative; do
  "$seven_zip" x -y -o"$(cygpath -w "$work/qt")" "$(cygpath -w "$archives/$archive.7z")" > /dev/null
done
qt=$(dirname "$(dirname "$(dirname "$(dirname "$(find "$work/qt" -path '*/lib/cmake/Qt6/Qt6Config.cmake' | head -n 1)")")")")

"$cmake" -S "$(cygpath -m "$src")" -B "$(cygpath -m "$work/sxqt")" -A x64 -DCMAKE_PREFIX_PATH="$(cygpath -m "$qt")"
"$cmake" --build "$(cygpath -m "$work/sxqt")" --config Release

rm -rf "$dest"
mkdir -p "$dest"
cp "$work/sxqt/Release/sxqt.dll" "$dest/"
cp "$src/main.qml" "$dest/"
"$qt/bin/windeployqt.exe" --qmldir "$(cygpath -m "$src")" --dir "$(cygpath -m "$dest")" \
  --plugindir "$(cygpath -m "$dest/plugins")" --qml-deploy-dir "$(cygpath -m "$dest/qml")" \
  --no-translations --no-system-d3d-compiler --no-opengl-sw --no-compiler-runtime "$(cygpath -m "$dest/sxqt.dll")"
for dll in msvcp140.dll vcruntime140.dll vcruntime140_1.dll; do
  cp "/c/Windows/System32/$dll" "$dest/"
done
du -sb "$dest"
