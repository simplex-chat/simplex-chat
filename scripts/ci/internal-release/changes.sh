#!/bin/bash

set -euo pipefail

since=$1
export GIT_NO_LAZY_FETCH=1

omit() {
  echo "::notice title=Changes::$1: the release notes list no changes"
  exit 0
}

[ -n "$since" ] || omit "the commit of the last approved release is not known"
subjects=$(git log --first-parent --format=%s "$since..HEAD") || omit "the history since $since could not be read"
tag=$(gh api "repos/$GITHUB_REPOSITORY-test/releases?per_page=100" \
  --jq "first(.[] | select(.body // \"\" | contains(\"/commit/$since\")) | .tag_name) // \"\"") || tag=""
changes=$(jq -Rnr --arg since "${tag:-${since:0:9}}" --arg pulls "$GITHUB_SERVER_URL/$GITHUB_REPOSITORY/pull" \
  --arg compare "$GITHUB_SERVER_URL/$GITHUB_REPOSITORY/compare/$since...$(git rev-parse HEAD)" '
  [inputs | select(. != "") | "- " + sub("\\(#(?<number>[0-9]+)\\)$"; "(\($pulls)/\(.number))")] as $changes
  | if $changes == [] then "No changes since \($since)."
    else ["Changes since \($since):"] + $changes[:50] + ["All changes: \($compare)"] | join("\n") end' <<< "$subjects")
printf 'changes<<CHANGES\n%s\nCHANGES\n' "$changes" >> "$GITHUB_OUTPUT"
