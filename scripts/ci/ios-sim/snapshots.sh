#!/bin/bash

set -euo pipefail

derived=$1
out=$2
mkdir -p "$out"
IFS=, read -ra tests <<< "${SNAPSHOT_TESTS:-SimpleX Snapshots}"
read -ra sims <<< "$SIM_UDID"
other_sizes=("extra-extra-extra-large 0 1" "accessibility-medium 0 1")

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

xcodebuild build-for-testing -quiet -destination "generic/platform=iOS Simulator" "${xcode[@]}" "${tests[@]/#/-only-testing:}"

results=$(mktemp -d)
render() {
  local sim=$1 size=$2 shard=$3 shards=$4 start=$SECONDS status=0
  local selected
  if [ "$shard" -gt 0 ]; then
    selected=("SimpleX Snapshots/SnapshotTests/testPreviews")
  else
    selected=("${tests[@]}")
  fi
  xcrun simctl ui "$sim" content_size "$size"
  TEST_RUNNER_SNAPSHOT_DIR="$out" TEST_RUNNER_SNAPSHOT_SIZE="$size" TEST_RUNNER_SNAPSHOT_SHARD="$shard" TEST_RUNNER_SNAPSHOT_SHARDS="$shards" \
    xcodebuild test-without-building -testLanguage en -testRegion US -collect-test-diagnostics never -destination "id=$sim" -resultBundlePath "$results/$size-$shard" \
    "${xcode[@]}" "${selected[@]/#/-only-testing:}" 2>&1 | while IFS= read -r line; do echo "$size $shard/$shards: $line"; done || status=1
  echo "$size $shard/$shards: $((SECONDS - start)) s"
  return "$status"
}

simulator() {
  local sim=$1 failed=0 job size shard shards
  shift
  for job in "$@"; do
    read -r size shard shards <<< "$job"
    render "$sim" "$size" "$shard" "$shards" || failed=1
  done
  return "$failed"
}

n=${#sims[@]}
jobs=()
for i in "${!sims[@]}"; do
  jobs[i]="large $i $n"
done
for k in "${!other_sizes[@]}"; do
  i=$((n - 1 - k % n))
  jobs[i]+=",${other_sizes[k]}"
done
pids=()
for i in "${!sims[@]}"; do
  IFS=, read -ra sim_jobs <<< "${jobs[i]}"
  simulator "${sims[i]}" "${sim_jobs[@]}" &
  pids+=($!)
done
failed=0
for pid in "${pids[@]}"; do
  wait "$pid" || failed=1
done
for sim in "${sims[@]}"; do
  xcrun simctl ui "$sim" content_size large
done

ls -l "$out"

references="apps/ios/SimpleX Snapshots/References"
if [ -d "$references" ]; then
  python3 "$(dirname "$0")/../snapshots-compare.py" "$references" "$out" "$(dirname "$out")/snapshots-diff"
fi
exit "$failed"
