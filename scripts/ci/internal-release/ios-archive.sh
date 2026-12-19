#!/bin/bash

set -euo pipefail

out=$1
art=${2:-}
core=$out/pkg-ios-aarch64-swift-json.zip
team=5NN7GUYB6T
work=$(mktemp -d)
mkdir -p "$out" ~/Downloads

if [ ! -f "$core" ]; then
  scripts/ci/ios-nix-core.sh "$out"
fi

cp "$core" ~/Downloads/
scripts/ci/ios-sim/prepare-libs.sh
scripts/ios/update-pbxproj.sh

if [ -n "$art" ]; then
  printf 'SIMPLEX_ASSETS_DIR = %s\nSWIFT_ACTIVE_COMPILATION_CONDITIONS = $(inherited) SIMPLEX_ASSETS\n' "$PWD/$art" > apps/ios/Local.xcconfig
  scripts/ios/copy-assets.sh "$PWD/$art"
else
  echo "::warning::no simplex-chat-art checkout: the archive lacks the illustrations of SIMPLEX_ASSETS"
fi

archive=$work/SimpleX.xcarchive
xcodebuild archive -quiet -project apps/ios/SimpleX.xcodeproj -scheme "SimpleX (iOS)" -configuration Release \
  -destination generic/platform=iOS -archivePath "$archive" \
  -onlyUsePackageVersionsFromResolvedFile -skipPackagePluginValidation -skipMacroValidation CODE_SIGNING_ALLOWED=NO

sign() {
  sed "s/\$(AppIdentifierPrefix)/$team./" "$2" > "$work/entitlements.plist"
  for code in "$1"/Frameworks/*.framework "$1"/Frameworks/*.dylib; do
    if [ -e "$code" ]; then
      codesign --force --sign - --timestamp=none "$code"
    fi
  done
  codesign --force --sign - --timestamp=none --entitlements "$work/entitlements.plist" "$1"
}
app=$archive/Products/Applications/SimpleX.app
sign "$app/PlugIns/SimpleX NSE.appex" "apps/ios/SimpleX NSE/SimpleX NSE.entitlements"
sign "$app/PlugIns/SimpleX SE.appex" "apps/ios/SimpleX SE/SimpleX SE.entitlements"
sign "$app" "apps/ios/SimpleX (iOS).entitlements"
codesign --verify --deep --strict "$app"
plutil -replace ApplicationProperties.Team -string "$team" "$archive/Info.plist"
ditto -c -k --keepParent "$archive" "$out/SimpleX.xcarchive.zip"
