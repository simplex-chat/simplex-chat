#!/bin/bash

set -euo pipefail
shopt -s inherit_errexit

desktop=$1
android=$2
release=$3
repository=$GITHUB_REPOSITORY-test
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

mkdir -p "$release"
for file in "$desktop"/simplex-desktop-*; do
  [ -e "$file" ] || continue
  cp "$file" "$release"
done

if [ -n "${DESKTOP_UI_UPDATE_KEY:-}" ]; then
  printf '%s\n' "$DESKTOP_UI_UPDATE_KEY" > "$work/ui-update.pem"
  for zip in "$release"/simplex-desktop-ui-*.zip; do
    [ -e "$zip" ] || continue
    unzip -p "$zip" ui.json > "$work/ui.json"
    if ! jq -e --argjson numbers "$NUMBERS" '.version_code == $numbers.desktop.version_code' "$work/ui.json" > /dev/null; then
      echo "::error::$(basename "$zip"): ui.json has version_code $(jq .version_code "$work/ui.json"), not the release's desktop build $(jq .desktop.version_code <<< "$NUMBERS")" >&2
      exit 1
    fi
    openssl pkeyutl -sign -inkey "$work/ui-update.pem" -rawin -in "$work/ui.json" -out "$work/ui.json.sig"
    (cd "$work" && zip -q "$zip" ui.json.sig)
  done
else
  rm -f "$release"/simplex-desktop-ui-*.zip
  echo "::notice title=UI updates::DESKTOP_UI_UPDATE_KEY is not set: the release has no UI updates"
fi

if [ ! -d "$android" ]; then
  echo "::notice title=Android test APKs::the Android build did not pass: the release has no APKs"
elif [ -n "${ANDROID_TEST_KEYSTORE:-}" ]; then
  base64 --decode <<< "$ANDROID_TEST_KEYSTORE" > "$work/test.keystore"
  apksigner=$(ls "$ANDROID_HOME"/build-tools/*/apksigner | sort -V | tail -n 1)
  sign_apk() {
    "$apksigner" sign --alignment-preserved \
      --ks "$work/test.keystore" --ks-pass env:ANDROID_TEST_KEYSTORE_PASSWORD \
      --ks-key-alias "$ANDROID_TEST_KEY_ALIAS" --key-pass env:ANDROID_TEST_KEYSTORE_PASSWORD \
      --out "$release/$2" "$android/$1"
  }
  sign_apk simplex-aarch64.apk simplex-aarch64.apk
  sign_apk simplex-armv7a.apk simplex-armv7a.apk
  "$apksigner" verify --print-certs "$release/simplex-aarch64.apk" | grep SHA-256 >> "$GITHUB_STEP_SUMMARY"
else
  echo "::notice title=Android test APKs::ANDROID_TEST_KEYSTORE is not set: the release has no APKs"
fi
for file in "$android"/simplex-android-*-mapping.txt.gz; do
  [ -e "$file" ] || continue
  cp "$file" "$release"
done

numbers=$(jq . <<< "$NUMBERS")
tag=$(jq -r '"\(.desktop.version_name)-\(.desktop.version_code)"' <<< "$numbers")
notes=$(jq -r --arg url "$GITHUB_SERVER_URL/$GITHUB_REPOSITORY/commit/$GITHUB_SHA" --arg play "${PLAY_SHARING_URL:-}" --arg missing "${MISSING:-}" --arg changes "${CHANGES:-}" --arg testflight "${TESTFLIGHT:-}" '
  "Internal build of \($url)\n\n" +
  "Android \(.android.version_name) (\(.android.version_code)), " +
  "desktop \(.desktop.version_name) (\(.desktop.version_code)), " +
  (if $testflight == "true" then "iOS \(.ios.version_name) (\(.ios.build))" else "iOS: not in TestFlight" end) +
  (if $changes == "" then "" else "\n\n\($changes)" end) +
  (if $missing == "" then "" else "\n\nMissing from this release: \($missing)" end) +
  (if $play == "" then "" else
    "\n\nGoogle Play, internal app sharing, valid for 60 days: \($play)\n" +
    "Before installing, turn on internal app sharing in the Play Store app: in Settings, About, tap the Play Store version 7 times, then turn on Internal app sharing.\n" +
    "Install it only on a device without SimpleX from the Play Store: Google signs it with another key, and Play removes the installed app, with its data, before installing it."
  end)' <<< "$numbers")
{
  echo "### $tag"
  echo
  echo "$notes"
  echo
  printf -- '- `%s`\n' $(ls "$release")
  echo
  echo '```json'
  echo "$numbers"
  echo '```'
} >> "$GITHUB_STEP_SUMMARY"

if [ -z "${SIMPLEX_CHAT_TEST_TOKEN:-}" ]; then
  echo "::notice title=simplex-chat-test::SIMPLEX_CHAT_TEST_TOKEN is not set: $tag is not published"
  exit 0
fi

export GH_TOKEN=$SIMPLEX_CHAT_TEST_TOKEN
gh release create "$tag" "$release"/* --repo "$repository" --title "$tag" --notes "$notes"
echo "::notice title=simplex-chat-test::$tag is published"
