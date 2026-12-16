#!/bin/bash

set -euo pipefail

package=$(cd "$1" && pwd)
mkdir -p "$2"
out=$(cd "$2" && pwd)
remote=/data/local/tmp/picture-profile
rounds=${PROFILE_ROUNDS:-200}
report=$out/profile.md

device() {
  adb shell "cd $remote && LD_LIBRARY_PATH=$remote $*"
}

phases() {
  echo
  echo "#### $1"
  echo
  echo "| Source | Phase | Median, µs | 90th percentile, µs | Max, µs |"
  echo "|---|---|---|---|---|"
  shift
  device "$@" ./picture-profile test.jpg "$rounds" 2>&1 | tr -d '\r' | sed -n 's/^PROFILE //p; /FORTIFY\|Abort\|status/p' || true
}

cpus() {
  adb shell 'for cpu in /sys/devices/system/cpu/cpu[0-9]*; do echo "${cpu##*cpu} $(cat $cpu/cpufreq/cpuinfo_max_freq 2> /dev/null || echo 0)"; done' | tr -d '\r'
}

mask() {
  awk -v want="$1" 'NR == FNR { if ($2 > top) top = $2; if (bottom == "" || $2 < bottom) bottom = $2; next }
    ($2 == top && want == "big") || ($2 == bottom && want == "little") { mask += 2 ^ $1 }
    END { printf "%x\n", mask }' "$out/cpus.txt" "$out/cpus.txt"
}

adb shell rm -rf "$remote"
adb shell mkdir -p "$remote"
adb push "$package"/picture-profile "$package"/*.so "$package"/test.jpg "$remote" > /dev/null
adb shell chmod 755 "$remote/picture-profile"
cpus > "$out/cpus.txt"

{
  echo "### A preview of test.jpg, test.jpg at its full size and a 1 x 1 PNG, opened, drawn and closed by the core, $rounds rounds"
  echo
  for property in ro.product.model ro.soc.model ro.build.version.release ro.dalvik.vm.native.bridge; do
    echo "- $property: $(adb shell getprop "$property" | tr -d '\r')"
  done
  echo "- CPUs and their highest frequency, kHz: $(tr '\n' ';' < "$out/cpus.txt")"
  phases "Scheduled by the system"
  phases "Pinned to the fastest CPUs, mask $(mask big)" taskset "$(mask big)"
  phases "Pinned to the slowest CPUs, mask $(mask little)" taskset "$(mask little)"
  echo
  echo "#### simpleperf stat, the preview, $rounds rounds after 20"
  echo
  echo '```'
  device simpleperf stat -e task-clock,page-faults,context-switches,cpu-migrations ./picture-profile test.jpg "$rounds" preview 2>&1 | tr -d '\r' | grep -v PROFILE || true
  echo '```'
  echo
  echo "#### simpleperf record, the preview's CPU time by library and symbol, $((rounds * 2)) rounds"
  echo
  echo '```'
  device simpleperf record -o perf.data -- ./picture-profile test.jpg "$((rounds * 2))" preview > /dev/null 2>&1 || true
  device simpleperf report -i perf.data --sort dso,symbol --percent-limit 0.5 2>&1 | tr -d '\r' | grep -v '^#\|^$' | head -n 40 || true
  echo '```'
} > "$report"

adb shell rm -rf "$remote"
cat "$report"
if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
  cat "$report" >> "$GITHUB_STEP_SUMMARY"
fi
