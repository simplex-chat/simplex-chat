#!/bin/bash

set -euo pipefail

properties=apps/multiplatform/gradle.properties
pbxproj=apps/ios/SimpleX.xcodeproj/project.pbxproj
repository=${GITHUB_REPOSITORY:-simplex-chat/simplex-chat}-test

one() {
  if [ -z "$2" ] || [ "$(wc -l <<< "$2")" -ne 1 ]; then
    echo "::error::expected one value of $1, found: ${2:-none}" >&2
    return 1
  fi
  echo "$2"
}

property() {
  one "$1" "$(sed -n "s/^${1//./\\.}=//p" "$properties")"
}

setting() {
  one "$1" "$(sed -n "s/^[[:space:]]*$1 = \(.*\);[[:space:]]*\$/\1/p" "$pbxproj" | sort -u)"
}

show() {
  local android_name android_code desktop_name desktop_code ios_name ios_build
  android_name=$(property android.version_name)
  android_code=$(property android.version_code)
  desktop_name=$(property desktop.version_name)
  desktop_code=$(property desktop.version_code)
  ios_name=$(setting MARKETING_VERSION)
  ios_build=$(setting CURRENT_PROJECT_VERSION)
  jq -n \
    --arg android_name "$android_name" \
    --argjson android_code "$android_code" \
    --arg desktop_name "$desktop_name" \
    --argjson desktop_code "$desktop_code" \
    --arg ios_name "$ios_name" \
    --argjson ios_build "$ios_build" \
    '{
      android: {version_name: $android_name, version_code: $android_code},
      desktop: {version_name: $desktop_name, version_code: $desktop_code},
      ios: {version_name: $ios_name, build: $ios_build}
    }'
}

last_release() {
  local answer
  if answer=$(gh api "repos/$repository/contents/release.json" --jq '{sha, release: (.content | @base64d | fromjson)}' 2>&1); then
    echo "$answer"
  elif [[ $answer != *"(HTTP 404)"* ]]; then
    echo "::error::release.json of $repository is not read: $answer" >&2
    return 1
  fi
}

raise() {
  "$0" show | jq -c --argjson android_step "$1" --argjson last "${2:-null}" '
    def above(number; step):
      ($last.release | number // 0) as $recorded
      | if $recorded - number > 1000 then error("release.json has \($recorded), more than 1000 above \(number) in master")
        else [number + step, $recorded + 1] | max end;
    .android.version_code = above(.android.version_code; $android_step)
    | .desktop.version_code = above(.desktop.version_code; 1)
    | .ios.build = above(.ios.build; 1)'
}

offered() {
  local run
  for run in $(gh api "repos/${repository%-test}/actions/workflows/internal-release.yml/runs?head_sha=$1&event=schedule&status=completed" --jq '.workflow_runs[].id'); do
    [ "$(gh api "repos/${repository%-test}/actions/runs/$run/approvals" --jq length)" = 0 ] || return 0
  done
  return 1
}

approval_summary() {
  jq -r --arg since "$2" --arg compare "${GITHUB_SERVER_URL:-https://github.com}/${repository%-test}/compare" --arg actor "${GITHUB_ACTOR:-}" --arg event "${GITHUB_EVENT_NAME:-}" '
    "### Internal release of \(.commit)",
    "",
    "- Started by \($actor), event \($event)",
    (if $since == "" then "- No approved release to compare with" else "- Changes since the last approved release: \($compare)/\($since)...\(.commit)" end),
    "- Android \(.android.version_name) (\(.android.version_code)), desktop \(.desktop.version_name) (\(.desktop.version_code)), iOS \(.ios.version_name) (\(.ios.build))"' <<< "$1"
}

check_numbers() {
  if ! "$0" show | jq -e --argjson numbers "$1" '[.android.version_code, .desktop.version_code, .ios.build] == ($numbers | [.android.version_code, .desktop.version_code, .ios.build])' > /dev/null; then
    echo "::error::the build numbers are not set to $(jq -r '"android \(.android.version_code), desktop \(.desktop.version_code), ios \(.ios.build)"' <<< "$1")" >&2
    return 1
  fi
}

set_numbers() {
  local android desktop ios
  read -r android desktop ios < <(jq -r '"\(.android.version_code) \(.desktop.version_code) \(.ios.build)"' <<< "$1")
  ANDROID=$android DESKTOP=$desktop perl -pe 's/^(android\.version_code=)\d+/$1$ENV{ANDROID}/; s/^(desktop\.version_code=)\d+/$1$ENV{DESKTOP}/' "$properties" > "$properties.new"
  mv "$properties.new" "$properties"
  IOS=$ios perl -pe 's/(CURRENT_PROJECT_VERSION = )\d+;/$1$ENV{IOS};/' "$pbxproj" > "$pbxproj.new"
  mv "$pbxproj.new" "$pbxproj"
  check_numbers "$1"
}

record() {
  local tag last
  tag=$(jq -r '"\(.desktop.version_name)-\(.desktop.version_code)"' <<< "$1")
  for _ in 1 2 3; do
    last=$(last_release)
    if [ -n "$last" ] && jq -e --argjson numbers "$1" '
      [(.release, $numbers) | [.android.version_code, .desktop.version_code, .ios.build]] | transpose | all(.[0] >= .[1])' <<< "$last" > /dev/null; then
      echo "::notice title=simplex-chat-test::release.json has the build numbers of $tag or higher"
      return
    fi
    if jq -n --argjson numbers "$1" --argjson last "${last:-null}" --arg tag "$tag" '
      def highest(number): [($numbers, $last.release) | number // 0] | max;
      ($numbers
        | .android.version_code = highest(.android.version_code)
        | .desktop.version_code = highest(.desktop.version_code)
        | .ios.build = highest(.ios.build)
        | .commit = ($numbers.commit // $last.release.commit)) as $recorded
      | {message: $tag, content: ($recorded | tojson | @base64)} + (if $last then {sha: $last.sha} else {} end)' |
      gh api -X PUT "repos/$repository/contents/release.json" --input - > /dev/null; then
      echo "::notice title=simplex-chat-test::release.json has the build numbers of $tag"
      return
    fi
  done
  echo "::error::release.json of $repository is not written" >&2
  return 1
}

case "${1:-}" in
  show)
    show
    ;;
  next)
    last=$(last_release)
    commit=$(git rev-parse HEAD)
    numbers=$(raise 1 "$last" | jq -c --arg commit "$commit" '. + {commit: $commit}')
    released=$(jq -r '.release.commit // ""' <<< "${last:-null}")
    new=false
    if [ "$released" != "$commit" ] && ! offered "$commit"; then
      new=true
    fi
    echo "numbers=$numbers"
    echo "new=$new"
    if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
      approval_summary "$numbers" "${SINCE:-}" >> "$GITHUB_STEP_SUMMARY"
    fi
    ;;
  set)
    set_numbers "$2"
    ;;
  check)
    check_numbers "$2"
    ;;
  record)
    record "$2"
    ;;
  bump)
    last=$(last_release)
    numbers=$(raise 2 "$last")
    record "$numbers" >&2
    set_numbers "$numbers"
    jq -r '"\(.android.version_name): android \(.android.version_code), desktop \(.desktop.version_code), ios \(.ios.build)"' <<< "$numbers"
    ;;
  *)
    echo "usage: build-numbers.sh show | next | set <numbers> | check <numbers> | record <numbers> | bump" >&2
    exit 1
    ;;
esac
