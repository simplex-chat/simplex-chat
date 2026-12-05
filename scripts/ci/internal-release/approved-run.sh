#!/bin/bash

set -euo pipefail

name=$1
actions=repos/$GITHUB_REPOSITORY/actions
runs=$(gh api "$actions/workflows/internal-release.yml/runs?status=completed&per_page=100" \
  --jq '.workflow_runs[] | select(.event == "push" or .event == "schedule" or .event == "workflow_dispatch") | .id')
for run in $runs; do
  [ "$(gh api "$actions/runs/$run/approvals" --jq '[.[] | select(any(.environments[]; .name == "internal-release")) | .state] | unique == ["approved"]')" = true ] || continue
  if [ "$(gh api "$actions/runs/$run/artifacts?name=$name" --jq 'any(.artifacts[]; .expired | not)')" = true ]; then
    echo "$name: from run $run, the last approved release"
    echo "run-id=$run" >> "$GITHUB_OUTPUT"
  else
    echo "$name: not in run $run, the last approved release"
  fi
  exit 0
done
echo "$name: no approved release"
