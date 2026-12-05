#!/bin/bash

set -euo pipefail

build=$1
api=https://api.appstoreconnect.apple.com/v1
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
printf '%s' "$APP_STORE_CONNECT_KEY" > "$work/AuthKey.p8"
openssl=openssl
if homebrew=$(brew --prefix openssl@3 2> /dev/null) && [ -x "$homebrew/bin/openssl" ]; then
  openssl=$homebrew/bin/openssl
fi

not_set() {
  echo "::warning title=TestFlight::What to Test of build $build is not set: $1" >&2
  exit 0
}

base64url() {
  "$openssl" base64 -A | tr '+/' '-_' | tr -d '='
}

token() {
  local header claims
  header=$(printf '{"alg":"ES256","kid":"%s","typ":"JWT"}' "$APP_STORE_CONNECT_KEY_ID" | base64url)
  claims=$(jq -cn --arg issuer "$APP_STORE_CONNECT_ISSUER_ID" --argjson now "$(date +%s)" \
    '{iss: $issuer, iat: $now, exp: ($now + 600), aud: "appstoreconnect-v1"}' | base64url)
  printf '%s.%s.' "$header" "$claims"
  printf '%s.%s' "$header" "$claims" | "$openssl" dgst -sha256 -sign "$work/AuthKey.p8" | "$openssl" asn1parse -inform DER |
    sed -n 's/.*INTEGER *://p' | while read -r half; do printf '%64s' "$half"; done | tr ' ' 0 | perl -ne 'print pack "H*", $_' | base64url
}

apple() {
  local response
  response=$(curl -sS -g --fail-with-body --max-time 60 -H "Authorization: Bearer $(token)" "$@") ||
    not_set "App Store Connect answered: $(printf '%s' "$response" | tr '\n' ' ')"
  printf '%s\n' "$response"
}

apple "$api/apps?filter[bundleId]=chat.simplex.app" > "$work/apps.json"
app=$(jq -r '.data[0].id // ""' "$work/apps.json")
[ -n "$app" ] || not_set "App Store Connect has no app chat.simplex.app"
for _ in $(seq 60); do
  apple "$api/builds?filter[app]=$app&filter[version]=$build" > "$work/builds.json"
  read -r state id < <(jq -r '.data[0] | "\(.attributes.processingState // "MISSING") \(.id // "")"' "$work/builds.json")
  [ "$state" = PROCESSING ] || [ "$state" = MISSING ] || break
  sleep 30
done
[ "$state" = VALID ] || not_set "its processing state in App Store Connect is $state"
jq -Rn --arg build "$id" '
  def fit: if (join("\n") | length) <= 3900 or length <= 2 then . else .[:-2] + .[-1:] | fit end;
  {data: {
    type: "betaBuildLocalizations",
    attributes: {locale: "en-US", whatsNew: ([inputs] | fit | join("\n"))},
    relationships: {build: {data: {type: "builds", id: $build}}}
  }}' <<< "$CHANGES" > "$work/localization.json"
apple -X POST -H "Content-Type: application/json" --data-binary "@$work/localization.json" "$api/betaBuildLocalizations" > /dev/null
echo "::notice title=TestFlight::What to Test of build $build is set"
