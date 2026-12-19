#!/bin/bash

set -euo pipefail

variants=$1
out=$2
apk_dir=$RUNNER_TEMP/apk
apk_lib() {
  unzip -p "$1" lib/arm64-v8a/libsimplex.so | sha256sum | cut -d ' ' -f 1
}
default_lib=$(apk_lib "$apk_dir/$DEBUG_APK")

for i in $(seq "$(jq length <<< "$variants")"); do
  name=$(jq -r ".[$((i - 1))].name" <<< "$variants")
  label=$(jq -r ".[$((i - 1))].label" <<< "$variants")
  found=$(mktemp)
  GITHUB_OUTPUT=$found scripts/ci/desktop-linux/earlier-run.sh "$name"
  run_id=$(sed -n 's/^run-id=//p' "$found")
  if [ -z "$run_id" ]; then
    echo "::error::no run uploaded $name"
    exit 1
  fi
  core=$(mktemp -d)
  gh run download "$run_id" -n "$name" -D "$core"
  scripts/ci/android/install-core.sh "$core/$CORE_PKG"
  touch apps/multiplatform/common/src/commonMain/cpp/android/libs/arm64-v8a/*.so
  rm -rf apps/multiplatform/android/.cxx apps/multiplatform/android/build/intermediates/cxx apps/multiplatform/android/build/intermediates/apk
  (cd apps/multiplatform && ANDROID_HOME=$BUILD_ANDROID_HOME ANDROID_SDK_ROOT=$BUILD_ANDROID_HOME ./gradlew --no-daemon --console=plain -Psimplex.assets.dir=../../assets -Pandroid.injected.build.abi=arm64-v8a :android:assembleFossDebug)
  apk=$apk_dir/variant-$i.apk
  cp "apps/multiplatform/android/build/intermediates/apk/foss/debug/$DEBUG_APK" "$apk"
  if [ "$(apk_lib "$apk")" = "$default_lib" ]; then
    echo "::error::the APK of $label has the default core"
    exit 1
  fi
  echo "$label" > "$apk_dir/variant-$i.txt"
  adb install -r -t "$apk"
  scripts/ci/android/picture-bench.sh "$out/picture-bench-variant-$i.md" "$label"
done
