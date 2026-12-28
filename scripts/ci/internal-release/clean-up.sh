#!/bin/bash

set -euo pipefail

run=repos/$GITHUB_REPOSITORY/actions/runs/$GITHUB_RUN_ID
rejected=$(gh api "$run/approvals" --jq '[.[] | select(.state == "rejected")] | length')

if [ "$rejected" = 0 ]; then
  for result in "$@"; do
    if [ "$result" != success ] && [ "$result" != skipped ]; then
      echo "::notice title=Release files::an upload ended with $result: the release files are kept for a re-run"
      exit 0
    fi
  done
fi

gh api --paginate "$run/artifacts" \
  --jq '.artifacts[] | select(.name | test("^(packages-.+|android-apks-unsigned|android-bundle-unsigned|ios-archive-unsigned)$")) | "\(.id) \(.name)"' |
  while read -r id name; do
    gh api -X DELETE "repos/$GITHUB_REPOSITORY/actions/artifacts/$id" < /dev/null > /dev/null
    echo "$name is deleted"
  done
