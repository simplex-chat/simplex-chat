#!/bin/bash

set -euo pipefail

name=${1:-}
actions=repos/$GITHUB_REPOSITORY/actions

read_api() {
  gh api "$actions/$1" --jq "$2" | tr -d '\r'
}

not_read() {
  echo "::notice title=${name:-Changes}::$1 could not be read: the last approved release is not used"
  exit 0
}

runs=$(read_api "workflows/internal-release.yml/runs?status=completed&per_page=100" \
  '.workflow_runs[] | select(.event == "push" or .event == "schedule" or .event == "workflow_dispatch") | "\(.id):\(.head_sha)"') || not_read "the runs of internal-release.yml"
for entry in $runs; do
  run=${entry%:*}
  approved=$(read_api "runs/$run/approvals" '[.[] | select(any(.environments[]; .name == "internal-release")) | .state] | unique == ["approved"]') || not_read "the approvals of run $run"
  [ "$approved" = true ] || continue
  deployed=$(read_api "runs/$run/jobs?filter=latest&per_page=100" \
    'any(.jobs[]; (.name == "TestFlight" or .name == "simplex-chat-test release") and (.conclusion == "success" or .conclusion == "failure"))') || not_read "the jobs of run $run"
  [ "$deployed" = true ] || continue
  if [ -z "$name" ]; then
    echo "the last approved release is run $run"
    echo "sha=${entry#*:}" >> "$GITHUB_OUTPUT"
    exit 0
  fi
  found=$(read_api "runs/$run/artifacts?name=$name" 'any(.artifacts[]; .expired | not)') || not_read "the artifacts of run $run"
  if [ "$found" = true ]; then
    echo "::notice title=$name::from run $run, the last approved release"
    echo "run-id=$run" >> "$GITHUB_OUTPUT"
  else
    echo "$name: not in run $run, the last approved release"
  fi
  exit 0
done
echo "${name:+$name: }no approved release"
