#!/bin/bash

set -euo pipefail

mkdir -p "$1"
out=$(cd "$1" && pwd)
libs=$PWD/apps/multiplatform/common/src/commonMain/cpp/desktop/libs/linux-$(uname -m)
lib=$libs/libsimplex.so
picture=$PWD/tests/fixtures/test.jpg
rounds=${PROFILE_ROUNDS:-300}
harness=$out/picture-profile
report=$out/profile.md

gcc -O2 -o "$harness" scripts/ci/picture-profile.c "$libs"/libHSrts*_thr-*.so -L"$libs" -lsimplex -Wl,-rpath,"$libs"
sudo sysctl -w kernel.perf_event_paranoid=-1 kernel.kptr_restrict=0

phases() {
  echo "| Source | Phase | Median, µs | 90th percentile, µs | Max, µs |"
  echo "|---|---|---|---|---|"
  sed -n 's/^PROFILE //p' "$1"
}

counts() {
  local rounds=$1
  perf stat -x, -e task-clock,context-switches,cpu-migrations,page-faults -o "$out/stat-$rounds.txt" "$harness" "$picture" "$rounds" preview > /dev/null
}

per_round() {
  python3 -I - "$out/stat-100.txt" "$out/stat-600.txt" << 'EOF'
import sys
def read(path):
    values = {}
    for line in open(path):
        fields = line.strip().split(",")
        if len(fields) > 2 and fields[0] and fields[0][0].isdigit():
            values[fields[2]] = float(fields[0])
    return values
few, many = read(sys.argv[1]), read(sys.argv[2])
print("| Event | Per open, frame and close |")
print("|---|---|")
for event in many:
    if event in few:
        print(f"| {event} | {(many[event] - few[event]) / 500:.1f} |")
EOF
}

functions="chat_image_open chat_image_next_frame chat_image_close host_start host_guarded wasm2c_image_instantiate w2c_image_0x5Finitialize w2c_image_probe w2c_image_start w2c_image_next sandbox_close wasm2c_image_free"

trace_script() {
  local available=$1 f
  for f in $functions; do
    if grep -qx "uprobe:$lib:$f" "$available"; then
      echo "uprobe:$lib:$f { @start_$f[tid] = nsecs; }"
      echo "uretprobe:$lib:$f /@start_$f[tid]/ { @ns_$f = stats(nsecs - @start_$f[tid]); delete(@start_$f[tid]); }"
    fi
  done
  for f in mmap mprotect munmap madvise futex; do
    echo "tracepoint:syscalls:sys_enter_$f /pid == cpid/ { @start_$f[tid] = nsecs; }"
    echo "tracepoint:syscalls:sys_exit_$f /pid == cpid && @start_$f[tid]/ { @ns_sys_$f = stats(nsecs - @start_$f[tid]); delete(@start_$f[tid]); }"
  done
  echo "tracepoint:exceptions:page_fault_user /pid == cpid/ { @page_faults = count(); }"
}

"$harness" "$picture" "$rounds" > "$out/phases.txt"
{
  echo "### A preview of test.jpg, test.jpg at its full size and a 1 x 1 PNG, opened, drawn and closed by the core, $rounds rounds"
  echo
  phases "$out/phases.txt"
} > "$report"

if sudo apt-get install -y "linux-tools-$(uname -r)" linux-tools-common > "$out/apt-perf.log" 2>&1; then
  counts 100
  counts 600
  sudo perf record -F 20000 -o "$out/perf.data" -- "$harness" "$picture" 2000 preview > /dev/null 2> "$out/perf-record.log"
  {
    echo
    echo "### perf stat, per round of the preview"
    echo
    per_round
    echo
    echo "### perf record, the preview's CPU time by library and symbol, 2000 rounds"
    echo
    echo '```'
    sudo perf report -i "$out/perf.data" --no-children --sort dso,sym --stdio --percent-limit 0.5 2> /dev/null | grep -v '^#' | grep -v '^$' | head -n 60
    echo '```'
  } >> "$report"
else
  echo "perf is not installable for kernel $(uname -r)" | tee -a "$report"
fi

if sudo apt-get install -y bpftrace > "$out/apt-bpftrace.log" 2>&1; then
  sudo bpftrace -l "uprobe:$lib:*" > "$out/uprobes.txt" 2> /dev/null || true
  trace_script "$out/uprobes.txt" > "$out/phases.bt"
  sudo bpftrace -c "$harness $picture 1000 preview" "$out/phases.bt" > "$out/bpftrace.txt" 2>&1 || true
  {
    echo
    echo "### bpftrace, wall time of the core's functions and system calls in 1000 rounds of the preview"
    echo
    echo '```'
    grep -E '^@|count' "$out/bpftrace.txt" | grep -v PROFILE
    echo '```'
  } >> "$report"
else
  echo "bpftrace is not installable" | tee -a "$report"
fi

cat "$report"
if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
  cat "$report" >> "$GITHUB_STEP_SUMMARY"
fi
