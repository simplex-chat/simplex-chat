#!/bin/bash

set -euo pipefail

shopt -s nullglob
ls -ld /Applications/Xcode*.app
xcodes=(/Applications/Xcode_26*.app)
if [ ${#xcodes[@]} -eq 0 ]; then
  echo "::error::this runner has no Xcode 26"
  exit 1
fi
xcode=$(printf '%s\n' "${xcodes[@]}" | sort -V | tail -n 1)
if [ -L /Applications/Xcode.app ]; then
  sudo ln -sfn "$xcode" /Applications/Xcode.app
fi
xcodebuild -version
if ! xcodebuild -version | grep -q '^Xcode 26'; then
  echo "::error::/Applications/Xcode.app is not $xcode"
  exit 1
fi
xcrun simctl list runtimes
