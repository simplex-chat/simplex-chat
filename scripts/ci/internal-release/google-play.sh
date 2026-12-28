#!/bin/bash

set -euo pipefail
shopt -s inherit_errexit

if [ -z "${GOOGLE_PLAY_SERVICE_ACCOUNT:-}" ]; then
  echo "::notice title=Google Play::GOOGLE_PLAY_SERVICE_ACCOUNT is not set: the bundle is not shared"
  exit 0
fi

bundle=$1
sharing=https://androidpublisher.googleapis.com/upload/androidpublisher/v3/applications/internalappsharing/chat.simplex.app/artifacts/bundle
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

KEYSTORE_PASSWORD=$(openssl rand -hex 16)
export KEYSTORE_PASSWORD
"$JAVA_HOME/bin/keytool" -genkeypair -keystore "$work/run.keystore" -storepass:env KEYSTORE_PASSWORD \
  -alias run -keyalg RSA -keysize 2048 -validity 10000 -dname "CN=SimpleX Chat internal build"
"$JAVA_HOME/bin/jarsigner" -keystore "$work/run.keystore" -storepass:env KEYSTORE_PASSWORD "$bundle" run

base64url() {
  openssl base64 -A | tr '+/' '-_' | tr -d '='
}

google() {
  local response
  if ! response=$(curl -sS --fail-with-body "$@"); then
    echo "::error title=Google Play::$(printf '%s' "$response" | tr '\n' ' ')" >&2
    return 1
  fi
  printf '%s\n' "$response"
}

jq -r .private_key <<< "$GOOGLE_PLAY_SERVICE_ACCOUNT" > "$work/service-account.pem"
header=$(printf '{"alg":"RS256","typ":"JWT"}' | base64url)
claims=$(jq -c --argjson now "$(date +%s)" \
  '{iss: .client_email, scope: "https://www.googleapis.com/auth/androidpublisher", aud: .token_uri, iat: $now, exp: ($now + 600)}' \
  <<< "$GOOGLE_PLAY_SERVICE_ACCOUNT" | base64url)
signature=$(printf '%s.%s' "$header" "$claims" | openssl dgst -sha256 -sign "$work/service-account.pem" | base64url)
token=$(google "$(jq -r .token_uri <<< "$GOOGLE_PLAY_SERVICE_ACCOUNT")" \
  --data-urlencode grant_type=urn:ietf:params:oauth:grant-type:jwt-bearer \
  --data-urlencode "assertion=$header.$claims.$signature" | jq -r .access_token)
echo "::add-mask::$token"

url=$(google -H "Authorization: Bearer $token" -X POST -H "Content-Type: application/octet-stream" \
  --data-binary "@$bundle" "$sharing?uploadType=media" | jq -er .downloadUrl)
echo "url=$url" >> "$GITHUB_OUTPUT"
printf '### Google Play\n\nInternal app sharing, valid for 60 days: %s\n' "$url" >> "$GITHUB_STEP_SUMMARY"
echo "::notice title=Google Play::the bundle is shared for 60 days: $url"
