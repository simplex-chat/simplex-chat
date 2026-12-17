#!/usr/bin/env bash

set -euo pipefail

ARCH="$(uname -m)"
if [ "$ARCH" != x86_64 ]; then
  echo "Qt is packaged for Linux x86-64 only"
  exit 1
fi

function readlink() {
  echo "$(cd "$(dirname "$1")"; pwd -P)"
}
root_dir="$(dirname "$(dirname "$(readlink "$0")")")"
src=$root_dir/apps/multiplatform/common/src/commonMain/cpp/desktop/qt
dest=$root_dir/apps/multiplatform/common/src/commonMain/cpp/desktop/libs/linux-${ARCH}/qt

qt_url=https://download.qt.io/online/qtsdkrepository/linux_x64/desktop/qt6_6121/qt6_6121/qt.qt6.6121.linux_gcc_64/6.12.1-0-202611180427
fcitx_url=https://github.com/fcitx/fcitx5-qt/archive/refs/tags/5.1.17.tar.gz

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

download "${qt_url}qtbase-Linux-RHEL_9_6-GCC-Linux-RHEL_9_6-X86_64.7z" qtbase.7z 4d788ab11c38af56f0d6fead23cf6e133e5fb9c8c31ffe41bfc1df2a21c1dc39
download "${qt_url}qtdeclarative-Linux-RHEL_9_6-GCC-Linux-RHEL_9_6-X86_64.7z" qtdeclarative.7z f1099a9debf5c610ea4d59504dda85b62536febc62e68f47e47cb65c870f08d5
download "${qt_url}icu-linux-Rhel8.6-x86_64.7z" icu.7z 5e2f2e0016e4c3264a2eb38073e65f4a39b7aea8d48424e205551b3ac44c5937
download "$fcitx_url" fcitx5-qt.tar.gz 6c919e9e5a4c5525aaf11727bfb37cb92b3107a8a880f3e331443816806c54f9

for archive in qtbase qtdeclarative; do
  7z x -y -o"$work/qt" "$archives/$archive.7z" > /dev/null
done
qt=$(dirname "$(dirname "$(dirname "$(dirname "$(find "$work/qt" -path '*/lib/cmake/Qt6/Qt6Config.cmake' | head -n 1)")")")")
7z x -y -o"$work/icu" "$archives/icu.7z" > /dev/null
find "$work/icu" -name 'libicu*.so*' -exec cp -a {} "$qt/lib/" \;

cmake -S "$src" -B "$work/sxqt" -G Ninja -DCMAKE_BUILD_TYPE=Release -DCMAKE_PREFIX_PATH="$qt"
cmake --build "$work/sxqt"

mkdir -p "$work/fcitx5-qt"
tar -xzf "$archives/fcitx5-qt.tar.gz" -C "$work/fcitx5-qt" --strip-components=1
cmake -S "$work/fcitx5-qt" -B "$work/fcitx5-qt-build" -G Ninja -DCMAKE_BUILD_TYPE=Release -DCMAKE_PREFIX_PATH="$qt" \
  -DENABLE_QT5=Off -DENABLE_QT6=On -DBUILD_ONLY_PLUGIN=On -DENABLE_QT6_WAYLAND_WORKAROUND=Off
cmake --build "$work/fcitx5-qt-build"
fcitx=$(find "$work/fcitx5-qt-build" -name libfcitx5platforminputcontextplugin.so | head -n 1)

rm -rf "$dest"
mkdir -p "$dest/lib" "$dest/plugins/platforminputcontexts" "$dest/qml/QtQuick"
cp "$work/sxqt/libsxqt.so" "$dest/lib/"
cp "$src/main.qml" "$dest/"
for plugin in \
  platforms/libqxcb.so \
  platforminputcontexts/libibusplatforminputcontextplugin.so \
  platforminputcontexts/libcomposeplatforminputcontextplugin.so \
  xcbglintegrations/libqxcb-glx-integration.so \
  xcbglintegrations/libqxcb-egl-integration.so; do
  mkdir -p "$dest/plugins/$(dirname "$plugin")"
  cp "$qt/plugins/$plugin" "$dest/plugins/$plugin"
done
cp "$fcitx" "$dest/plugins/platforminputcontexts/"
patchelf --set-rpath '$ORIGIN/../../lib' "$dest/plugins/platforminputcontexts/$(basename "$fcitx")"
cp -r "$qt/qml/QtQml" "$dest/qml/"
find "$qt/qml/QtQuick" -maxdepth 1 -type f -exec cp {} "$dest/qml/QtQuick/" \;

find "$dest" -name '*.so*' -type f -print0 \
  | xargs -0 -n1 env LD_LIBRARY_PATH="$qt/lib" ldd \
  | awk -v dir="$qt/lib/" 'index($3, dir) == 1 { print $3 }' \
  | sort -u \
  | while read -r path; do cp -L "$path" "$dest/lib/$(basename "$path")"; done

chmod -R a+rX "$dest"
du -sb "$dest"
