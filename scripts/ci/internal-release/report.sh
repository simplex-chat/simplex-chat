#!/bin/bash

set -euo pipefail

builds='[
  ["Ubuntu 22.04 x86_64", "desktop", "desktop-linux", "ubuntu-22_04-x86_64"],
  ["Ubuntu 24.04 x86_64", "desktop", "desktop-linux", "ubuntu-24_04-x86_64"],
  ["Ubuntu 22.04 aarch64", "desktop", "desktop-linux", "ubuntu-22_04-aarch64"],
  ["Ubuntu 24.04 aarch64", "desktop", "desktop-linux", "ubuntu-24_04-aarch64"],
  ["macOS aarch64", "desktop", "desktop-macos", "macos-aarch64"],
  ["macOS aarch64 PostgreSQL", "desktop", "desktop-macos", "macos-aarch64-postgres"],
  ["macOS x86_64", "desktop", "desktop-macos", "macos-x86_64"],
  ["Windows", "desktop", "desktop-windows", "windows-x86_64"],
  ["Android", "android", "android-build", "apks"],
  ["iOS", "ios", "ios-build", "archive"]
]'
tests='[["Android", "test-android"], ["Desktop", "test-desktop"], ["iOS", "test-ios"]]'

report=$(jq -c --argjson builds "$builds" --argjson tests "$tests" --arg build "$BUILD_YML" '. as $needs | {
  builds: [$builds[] | {name: .[0], kind: .[1], built: (($needs[.[2]].outputs[.[3]] // "") != "")}],
  tests: [($tests[] | {name: .[0], result: $needs[.[1]].result}), {name: "Core, build.yml", result: $build}]
}' <<< "$NEEDS")

if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
  jq -r '
    "### Builds", "", "| Build | Result |", "|---|---|",
    (.builds[] | "| \(.name) | \(if .built then "built" else "**not built**" end) |"),
    "", "### Tests", "", "| Test | Result |", "|---|---|",
    (.tests[] | "| \(.name) | \(if .result == "success" then .result else "**\(.result)**" end) |")
  ' <<< "$report" >> "$GITHUB_STEP_SUMMARY"
fi

jq -r '
  any(.builds[]; .kind == "desktop" and .built) as $desktop
  | any(.builds[]; .kind == "android" and .built) as $android
  | "desktop=\($desktop)", "android=\($android)", "publish=\($desktop or $android)",
    "missing=\([.builds[] | select(.kind != "ios" and (.built | not)) | .name] | join(", "))"
' <<< "$report"
