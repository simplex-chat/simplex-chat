#!/bin/bash

# Finds the newest run of this branch, of the pull request's head repository or else of this repository, that uploaded
# an unexpired artifact with this name, ran build.yml, internal-release.yml or an app workflow on a push, a schedule,
# a dispatch or, for a pull request, a pull request, and built an ancestor of this commit; writes its id as run-id
# to GITHUB_OUTPUT. Needs GH_TOKEN with actions: read and contents: read.
# Usage: scripts/ci/desktop-linux/earlier-run.sh <artifact name>
# Artifacts of other branches, repositories, workflows and commits are not used: they could upload anything under this name.

set -euo pipefail

name=$1
branch=${GITHUB_HEAD_REF:-$GITHUB_REF_NAME}
head_repository=$(jq ".pull_request.head.repo.id // $GITHUB_REPOSITORY_ID" "$GITHUB_EVENT_PATH")
runs=$(gh api "repos/$GITHUB_REPOSITORY/actions/artifacts?name=$name&per_page=100" | jq -r --arg branch "$branch" --argjson head_repository "$head_repository" '
  [.artifacts[]
    | select((.expired | not) and .workflow_run.head_branch == $branch and .workflow_run.head_repository_id == $head_repository)]
  | sort_by(.created_at) | reverse | .[] | "\(.workflow_run.id) \(.workflow_run.head_sha)"')
while read -r run_id sha; do
  [ -n "$run_id" ] || continue
  sha=${sha%$'\r'}
  read -r path event < <(gh api "repos/$GITHUB_REPOSITORY/actions/runs/$run_id" --jq '"\(.path) \(.event)"' < /dev/null) || continue
  case $path in
    .github/workflows/build.yml | .github/workflows/internal-release.yml | .github/workflows/android-emu.yml | .github/workflows/desktop-linux.yml | .github/workflows/ios-sim.yml) ;;
    *) continue ;;
  esac
  case $event in
    push | schedule | workflow_dispatch) ;;
    pull_request) [ "$GITHUB_EVENT_NAME" = pull_request ] || continue ;;
    *) continue ;;
  esac
  ancestry=$(gh api "repos/$GITHUB_REPOSITORY/compare/$sha...$GITHUB_SHA" --jq .status < /dev/null) || continue
  case $ancestry in
    ahead | identical)
      echo "$name: from run $run_id"
      echo "run-id=$run_id" >> "$GITHUB_OUTPUT"
      exit 0
      ;;
  esac
done <<< "$runs"
echo "$name: not built yet"
