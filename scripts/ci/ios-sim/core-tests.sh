#!/bin/bash

set -euo pipefail

derived=$1
footprint="SimpleX Snapshots/PictureSandboxTests/testPreviewHeaderReadsSucceedAndPrintTheirFootprint"
tests=(-only-testing:"SimpleX Snapshots/SnapshotTests" -only-testing:"SimpleX Snapshots/PictureSandboxTests" -skip-testing:"SimpleX Snapshots/SnapshotTests/testPreviews")

xcode=(
  -project apps/ios/SimpleX.xcodeproj
  -scheme "SimpleX (iOS)"
  -configuration Debug
  -derivedDataPath "$derived"
  -onlyUsePackageVersionsFromResolvedFile
  -skipPackagePluginValidation
  -skipMacroValidation
  ARCHS=arm64
  CODE_SIGN_STYLE=Manual
  CODE_SIGN_IDENTITY=-
  DEVELOPMENT_TEAM=
  PROVISIONING_PROFILE_SPECIFIER=
)

xcodebuild build-for-testing -quiet -destination "generic/platform=iOS Simulator" "${xcode[@]}" "${tests[@]}"
status=0
xcodebuild test-without-building -testLanguage en -testRegion US -collect-test-diagnostics never -destination "id=$SIM_UDID" "${xcode[@]}" -only-testing:"$footprint" || status=1
xcodebuild test-without-building -testLanguage en -testRegion US -collect-test-diagnostics never -destination "id=$SIM_UDID" "${xcode[@]}" "${tests[@]}" -skip-testing:"$footprint" || status=1
exit "$status"
