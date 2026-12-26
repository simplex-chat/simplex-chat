#!/bin/bash

set -euo pipefail
shopt -s inherit_errexit

sha=$(git rev-parse HEAD)
for _ in $(seq 180); do
  read -r status conclusion url id < <(gh api "repos/$GITHUB_REPOSITORY/actions/workflows/build.yml/runs?head_sha=$sha&event=push" \
    --jq '.workflow_runs[0] | "\(.status) \(.conclusion) \(.html_url) \(.id)"') || status=unavailable
  [ "$status" = completed ] || [ "$status" = null ] && break
  sleep 60
done
if [ "$conclusion" != success ]; then
  failed=""
  if [ "$status" = completed ]; then
    failed=$(gh api "repos/$GITHUB_REPOSITORY/actions/runs/$id/jobs?per_page=100" --jq '[.jobs[] | select(.conclusion == "failure") | .name] | join(", ")')
  fi
  echo "::error title=build.yml::build.yml of $sha: ${status} ${conclusion} ${url}${failed:+, failed jobs: $failed}"
  exit 1
fi
echo "build.yml passed on $sha: $url"
