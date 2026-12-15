#!/bin/bash

set -euo pipefail

shopt -s nullglob
ls -ld /Applications/Xcode*.app
runtimes=$(xcrun simctl list runtimes)
chosen=
for xcode in $(printf '%s\n' /Applications/Xcode_26*.app | sort -rV); do
  sdk=$(DEVELOPER_DIR="$xcode/Contents/Developer" xcrun --sdk iphonesimulator --show-sdk-version)
  echo "$xcode: iOS simulator SDK $sdk"
  if [[ $runtimes == *"iOS $sdk "* ]]; then
    chosen=$xcode
    break
  fi
done
if [ -z "$chosen" ]; then
  echo "::error::this runner has no Xcode 26 with an iOS simulator runtime of its SDK"
  exit 1
fi
if [ -L /Applications/Xcode.app ]; then
  sudo ln -sfn "$chosen" /Applications/Xcode.app
fi
version=$(xcodebuild -version)
echo "$version"
if [[ $version != "Xcode 26"* ]]; then
  echo "::error::/Applications/Xcode.app is not $chosen"
  exit 1
fi
