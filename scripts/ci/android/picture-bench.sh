#!/bin/bash

# Runs PictureBenchTest of android/src/androidTest in the emulator, one app process per case, and writes its tables to
# the given file and to the job summary. The app and its test APK must be installed.
# Usage: scripts/ci/android/picture-bench.sh <report file> [<core variant>]

set -euo pipefail

report=$1
variant=${2:-}
log=$report.log
: > "$log"
native_bridge=$(adb shell getprop ro.dalvik.vm.native.bridge | tr -d '\r')

run() {
  local output
  output=$(adb shell am instrument -w -e class chat.simplex.app.PictureBenchTest "$@" chat.simplex.app.test/androidx.test.runner.AndroidJUnitRunner)
  echo "$output" >> "$log"
  grep -q "^OK (1 test)" <<< "$output" || echo "| case $* failed, see the log | | | | | |"
  sed -n 's/^.*BENCH //p' <<< "$output"
}

{
  echo "## Core: ${variant:-default}"
  echo
  echo "### Pictures sent: the core's chat_prepare_image of a picked picture, the picture and its preview"
  echo
  echo "| Picture | Core, ms | Picture, bytes | Preview, characters |"
  echo "|---|---|---|---|"
  run -e case send
  echo
  echo "### Pictures shown on Android: master's BitmapFactory against the core"
  echo
  if [ -n "$native_bridge" ] && [ "$native_bridge" != 0 ]; then
    echo "The app runs under ARM translation ($native_bridge): the core's code is translated, BitmapFactory's is not."
    echo
  fi
  echo "| Picture | Shown as | Master, ms | Core, ms | Master's size | Core's size |"
  echo "|---|---|---|---|---|---|"
  run -e case display
  echo
  echo "### A chat picture's header, read for its size before its decode: chat_image_open in a box of 0 x 0"
  echo
  echo "| Picture | Plain file, ms | Encrypted file, ms | Size |"
  echo "|---|---|---|---|"
  run -e case header
  echo
  echo "### A preview decoded, as base64ToBitmap decodes it in composition, while the core's host threads are busy"
  echo
  echo "| Load | Median, ms | 95th percentile, ms | Max, ms |"
  echo "|---|---|---|---|"
  run -e case wait
  if [ -z "$variant" ]; then
    echo
    echo "### Memory: peak RSS of an app process that shows the pictures above, and RSS added by animations shown at once"
    echo
    echo "| Shown | Decoder | MB |"
    echo "|---|---|---|"
    for case in memory animations-10 animations-20 animations-40; do
      for decoder in master core; do
        run -e case "$case" -e variant "$decoder"
      done
    done
    echo
    echo "### Memory after each step of the shown pictures above, in another app process per decoder"
    echo
    echo "| Step | Decoder | RSS, MB | Peak RSS, MB |"
    echo "|---|---|---|---|"
    for decoder in master core; do
      run -e case memory-steps -e variant "$decoder"
    done
  fi
} > "$report"

cat "$report"
if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
  cat "$report" >> "$GITHUB_STEP_SUMMARY"
fi
