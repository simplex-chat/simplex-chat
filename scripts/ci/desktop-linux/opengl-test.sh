#!/bin/bash

set -euo pipefail

app_dir=$1
out=$2
home=$(mktemp -d)
mkdir -p "$out"

if ! {
  apt-get update -q &&
  DEBIAN_FRONTEND=noninteractive apt-get install -y -q --no-install-recommends \
    xvfb libgl1 libglx-mesa0 libgl1-mesa-dri libegl1 libegl-mesa0 \
    libx11-6 libxext6 libxrender1 libxtst6 libxi6 libxrandr2 libxcursor1 libxinerama1 libxkbcommon0 \
    libfreetype6 fontconfig fonts-dejavu-core libasound2t64 libpulse0 libdbus-1-3 libglib2.0-0t64 libgtk-3-0t64 \
    libgmp10 zlib1g libssl3t64 libzstd1
} > "$out/apt.log" 2>&1; then
  tail -n 20 "$out/apt.log"
  exit 1
fi
dpkg-query -W libgl1-mesa-dri libssl3t64 libzstd1 | tee "$out/packages.txt"

Xvfb :99 -screen 0 1280x800x24 -nolisten tcp > "$out/xvfb.log" 2>&1 &
export DISPLAY=:99
for _ in $(seq 30); do
  [ -S /tmp/.X11-unix/X99 ] && break
  sleep 1
done

start() {
  local run=$1 pid crash api
  HOME=$home force_gl_renderer="CI llvmpipe" \
    JAVA_TOOL_OPTIONS="-Dskiko.hardwareInfo.enabled=true -XX:ErrorFile=$out/$run-hs_err.log" \
    "$app_dir/bin/simplex" > "$out/$run.log" 2>&1 &
  pid=$!
  sleep 40
  if ! kill -0 "$pid" 2> /dev/null; then
    echo "::error::the app stopped within 40 s of its $run start"
    crash=$out/$run-hs_err.log
    if [ -f "$crash" ]; then
      sed -n '/^# Problematic frame/,/^#$/p;/^Current thread/p' "$crash"
      sed -n '/^Java frames/,/^$/p' "$crash" | head -n 6 || true
    else
      tail -n 20 "$out/$run.log"
    fi
    return 1
  fi
  kill "$pid"
  wait "$pid" || true
  grep -B1 -A3 'GraphicsApi:' "$out/$run.log" || true
  api=$(grep -o 'GraphicsApi: [A-Z_]*' "$out/$run.log" | tail -n 1 || true)
  if [ "$api" != 'GraphicsApi: OPENGL' ]; then
    echo "::error::the app did not render with OpenGL at its $run start"
    grep -A2 -E 'Cannot create Linux GL context|Exception in draw scope|Fallback to next API' "$out/$run.log" || true
    return 1
  fi
  echo "$run start: running after 40 s, rendering with OpenGL"
}

start first
start second
