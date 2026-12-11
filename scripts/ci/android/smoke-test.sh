#!/bin/bash

# Installs the APK in the booted emulator (emulator.sh) and runs the scripted UI cases with the ui helper: onboarding to
# the chat list, a local group with tests/fixtures/test.jpg picked in Google Photos as its picture, then the chat list
# with the reachable toolbar (the default) and with the top bar, then test.jpg, logo-large-rgba.png, a JPEG of one
# colour and a GIF animation picked in Google Photos and sent in the group, then, with Google Photos off, the GIF
# animation picked in the system photo picker and sent, and a photo picked there as the picture of a new group, then
# the JPEG of one colour added to Private notes under a file name of an emoji and checked for its colour.
# Usage: scripts/ci/android/smoke-test.sh <apk> <output dir> [start|onboarding|layouts|backend]
# With "start" it stops at the first screen, for an agent to go on from; with "onboarding", at the chat list. "backend"
# also adds the test SMP server (NAMES_SERVER, from backend.sh, reached through emulator.sh reverse) under Your servers
# and tests it, before both layouts.
# Each step saves a numbered screenshot, the accessibility tree and the text on screen to the output dir, prints the
# text to the log, and adds a line to steps.log there; logcat is in app.log. What the screens show is checked without
# stopping: every check is listed in checks.txt and the job summary, and the test fails at the end if any failed.
# The app keeps running for later steps of the job, which get UI_OUT.

set -euo pipefail

apk=$1
export UI_OUT=$2
cases=${3:-layouts}
case "$cases" in
  start | onboarding | layouts | backend) ;;
  *)
    echo "error: unknown case \"$cases\": start, onboarding, layouts (the default) or backend"
    exit 1
    ;;
esac
package=chat.simplex.app
local_chat="seeded notes"
search_field="Search or paste SimpleX link"
picture_colour=230,120,20
ui=$(dirname "$0")/ui
fixtures=$(dirname "$0")/../../../tests/fixtures
checks=$UI_OUT/checks.txt
mkdir -p "$UI_OUT"
: > "$checks"
if [ -n "${GITHUB_ENV:-}" ]; then
  echo "UI_OUT=$UI_OUT" >> "$GITHUB_ENV"
fi

report_checks() {
  [ -s "$checks" ] || return 0
  echo "::group::checks"
  cat "$checks"
  echo "::endgroup::"
  if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
    {
      echo "### Smoke test checks"
      echo
      sed 's/^/- /' "$checks"
    } >> "$GITHUB_STEP_SUMMARY"
  fi
}

finish() {
  local status=$?
  if [ "$status" -ne 0 ]; then
    "$ui" shot final || true
  fi
  echo "::group::the core and crashes in logcat"
  grep -E 'ndk_translation|SIMPLEX *: (start|App crashed)|AndroidRuntime: (FATAL EXCEPTION|Process: )|Fatal signal' "$UI_OUT/app.log" | head -n 100 || true
  echo "::endgroup::"
  report_checks
  exit "$status"
}
trap finish EXIT

fail() {
  echo "error: $*"
  exit 1
}

check() {
  local what=$1
  shift
  if "$@"; then
    echo "PASS $what" | tee -a "$checks"
  else
    echo "FAIL $what" | tee -a "$checks"
    echo "::error::$what"
  fi
}

# A crash: the app logs its own under SIMPLEX ("App crashed"), Android's FATAL EXCEPTION covers one before the app's
# handler is set, and a native fatal signal names the process by the last 15 characters of its name. Not any line
# with "error" or from AndroidRuntime, which logs every uiautomator dump.
app_running() {
  ! grep -q 'SIMPLEX *: App crashed' "$UI_OUT/app.log" &&
    ! grep -A 1 'FATAL EXCEPTION' "$UI_OUT/app.log" | grep -q "Process: $package," &&
    ! grep -q "Fatal signal .*(${package: -15})" "$UI_OUT/app.log" &&
    adb shell pidof "$package" > /dev/null
}

y_of() {
  local pos
  pos=$("$ui" find "$1") || return 1
  cut -d ' ' -f 2 <<< "$pos"
}

above() {
  local a b
  a=$(y_of "$1") || return 1
  b=$(y_of "$2") || return 1
  [ "$a" -lt "$b" ]
}

screen_height() {
  adb shell wm size | sed -n 's/^Physical size: [0-9]*x//p'
}

# Back closes one screen at a time, here between the screens of Settings, which cover the chat list without removing it
# from the tree: a restart is what returns to the chat list.
back_to() {
  for _ in 1 2 3 4 5; do
    "$ui" find "$1" > /dev/null 2>&1 && return 0
    "$ui" key BACK
  done
  "$ui" find "$1" > /dev/null
}

# On a first start the chat list can show for a moment before onboarding, long enough to open its What's new sheet over
# the first screen: it is closed and noted, not failed.
first_screen() {
  local deadline=$((SECONDS + 180))
  until "$ui" find "Get started" > /dev/null 2>&1; do
    app_running || return 1
    if "$ui" find "New in" > /dev/null 2>&1; then
      echo "NOTE the What's new sheet covered the first onboarding screen" | tee -a "$checks"
      "$ui" shot whats-new-over-onboarding
      "$ui" click-text OK
    fi
    [ "$SECONDS" -lt "$deadline" ] || return 1
    sleep 1
  done
}

# After Your network Android asks about instant notifications, in front of the conditions: the app's alert, then the
# system's battery dialog, each with "Allow". The conditions show for a moment between the two.
allow_notifications_and_accept() {
  local deadline=$((SECONDS + 120))
  until "$ui" find "Talk to someone" > /dev/null 2>&1; do
    if "$ui" find "Allow" > /dev/null 2>&1; then
      "$ui" shot notifications
      "$ui" click-text "Allow"
    elif "$ui" find "Accept" > /dev/null 2>&1; then
      "$ui" shot network-commitments
      "$ui" click-text "Accept"
    fi
    [ "$SECONDS" -lt "$deadline" ] || return 1
    sleep 1
  done
}

# The centre "x y" of the first text field below the text, which may have neither a text nor a placeholder.
field_below() {
  local y
  y=$(y_of "$1") || return 1
  "$ui" tree | sed -n -E 's/^EditText .* at ([0-9]+),([0-9]+) size ([0-9]+)x([0-9]+).*/\1 \2 \3 \4/p' |
    awk -v y="$y" '$2 > y { print $1 + int($3 / 2), $2 + int($4 / 2); exit }'
}

# The centre "x y" of the switch in the row of the text.
switch_of() {
  local y
  y=$(y_of "$1") || return 1
  "$ui" tree | sed -n -E 's/.* at ([0-9]+),([0-9]+) size ([0-9]+)x([0-9]+) .*checkable.*/\1 \2 \3 \4/p' |
    awk -v y="$y" '$2 <= y && y <= $2 + $4 { print $1 + int($3 / 2), $2 + int($4 / 2); exit }'
}

# The user picker's button in the toolbar, left of the chats that show the same profile image placeholder.
open_settings() {
  local x y
  "$ui" wait "profile image placeholder" 10
  read -r x y < <("$ui" text | sed -n 's/^\([0-9]*\),\([0-9]*\) profile image placeholder$/\1 \2/p' | sort -n | head -n 1)
  "$ui" click "$x" "$y"
  "$ui" click-text "Settings" 10
}

# Green pixels of the test status left of a server's host name: SimplexGreen, the tick of a server that passed its test.
green_before() {
  local x y l t r b png
  read -r x y l t r b < <("$ui" find "$1") || return 1
  "$ui" shot "$2" > /dev/null || return 1
  png=$(find "$UI_OUT" -maxdepth 1 -name "*-$2.png" | sort | tail -n 1)
  convert "$png" -alpha off -crop "${l}x$((b - t))+0+$t" +repage -fuzz 20% -fill black +opaque 'rgb(77,218,103)' \
    -fill white -opaque 'rgb(77,218,103)' -colorspace Gray -format '%[fx:round(mean*w*h)]' info:
}

# Waits up to 60 s for Test servers to finish: the test status turns green, or the app shows that the test failed.
server_tested() {
  local deadline=$((SECONDS + 60)) green
  while [ "$SECONDS" -lt "$deadline" ]; do
    if "$ui" find "Server test failed" > /dev/null 2>&1; then
      "$ui" shot server-test-failed
      return 1
    fi
    green=$(green_before 127.0.0.1 server-test) || return 1
    echo "green pixels before the test server's host: $green"
    if [ "$green" -ge 50 ]; then
      return 0
    fi
    sleep 2
  done
  return 1
}

# Settings > Network & servers > Your servers: the test SMP server added, tested and saved. Its address has 127.0.0.1,
# which the emulator forwards to the runner's.
test_server() {
  local x y
  open_settings
  "$ui" click-text "Network & servers" 10
  "$ui" click-text "Your servers" 10
  "$ui" click-text "Add server" 10
  "$ui" click-text "Enter server manually" 10
  "$ui" wait "Your server address" 10
  read -r x y < <(field_below "Your server address") || fail "no address field for the new server"
  "$ui" click "$x" "$y"
  "$ui" type "$NAMES_SERVER"
  # a server entered by hand is off, and Test servers tests only the servers that are on
  read -r x y < <(switch_of "Use for new connections") || fail "no \"Use for new connections\" switch"
  "$ui" click "$x" "$y"
  "$ui" shot new-server
  back_to "Test servers" || fail "no Your servers after adding the server"
  "$ui" wait 127.0.0.1 10
  "$ui" click-text "Test servers"
  check "the test SMP server passes Test servers" server_tested
  back_to "Save servers" || fail "no Network & servers after Your servers"
  "$ui" click-text "Save servers"
  "$ui" shot servers-saved
  "$ui" relaunch
}

# A group of the user's own, with tests/fixtures/test.jpg picked in Google Photos as its picture: without chats the
# chat list shows the onboarding pages, not the search field.
create_local_chat() {
  "$ui" click-text "Start new chat" 10
  "$ui" click-text "Create group" 10
  "$ui" wait "Enter group name" 10
  group_picture photos test-card jpg-photos-group
  "$ui" click-text "Enter group name" 10
  "$ui" type "$local_chat"
  "$ui" wait "$local_chat" 10
  "$ui" shot new-group
  "$ui" click-text "Create group" 10
  # the app offers to invite members once it has created the group; without contacts it has no "Skip inviting members"
  "$ui" wait "Invite members" 30
  "$ui" shot group-created
  "$ui" relaunch
  "$ui" wait "$search_field" 30
  "$ui" shot local-chat
}

# The search field and "Add list" next to it: at the bottom of the chat list, "Add list" above the field; at the top, below it.
check_layout() {
  local layout=$1 field half
  half=$(($(screen_height) / 2))
  field=$(y_of "$search_field") || field=""
  "$ui" shot "$layout-layout"
  check "$layout: \"$local_chat\" listed" "$ui" find "$local_chat"
  if [ "$layout" = reachable ]; then
    check "reachable: the search field is in the bottom half" [ "${field:-0}" -gt "$half" ]
    check "reachable: \"Add list\" above the search field" above "Add list" "$search_field"
  else
    check "top: the search field is in the top half" [ "${field:-$((half * 2))}" -lt "$half" ]
    check "top: \"Add list\" below the search field" above "$search_field" "Add list"
  fi
}

add_images() {
  local made=$UI_OUT/pictures image
  mkdir -p "$made"
  convert -size 320x240 "xc:rgb($picture_colour)" "$made/one-colour.jpg"
  convert -size 160x120 "xc:rgb($picture_colour)" "xc:rgb(20,120,230)" -set delay 50 -loop 0 "$made/two-frames.gif"
  adb push "$fixtures/logo-large-rgba.png" /sdcard/Pictures/simplex-logo/simplex-logo.png
  adb push "$fixtures/test.jpg" /sdcard/Pictures/test-card/test-card.jpg
  adb push "$made/one-colour.jpg" /sdcard/Pictures/one-colour/one-colour.jpg
  adb push "$made/two-frames.gif" /sdcard/Pictures/two-frames/two-frames.gif
  for image in simplex-logo/simplex-logo.png test-card/test-card.jpg one-colour/one-colour.jpg two-frames/two-frames.gif; do
    adb shell am broadcast -a android.intent.action.MEDIA_SCANNER_SCAN_FILE -d "file:///sdcard/Pictures/$image" > /dev/null
  done
}

pick_in_photos() {
  local folder=$1 picked=$2
  if ! "$ui" click-text "$folder" 30; then
    "$ui" shot "no-folder-$folder"
    return 1
  fi
  sleep 2
  "$ui" shot "picker-folder-$folder"
  "$ui" click-text Photo 30 || return 1
  if ! "$ui" wait "$picked" 10; then
    "$ui" shot "picker-selected-$folder"
    "$ui" click-text Done 5 || "$ui" click-text Add 5 || true
  fi
}

pick_in_system() {
  local item=$1 picked=$2
  "$ui" click-text "$item" 20 || return 1
  if ! "$ui" wait "$picked" 10; then
    "$ui" shot picker-selected
    "$ui" click-text Add 5 || true
  fi
}

image_picker_package() {
  adb shell cmd package resolve-activity --brief -a android.intent.action.PICK -t 'image/*' | tail -n 1 | cut -d / -f 1
}

no_decoding_error() {
  ! "$ui" find "Decoding error" > /dev/null 2>&1
}

group_picture() {
  local picker=$1 name=$2 label=$3
  "$ui" click-text "Edit image" 10
  "$ui" click-text "From Gallery" 10
  sleep 3
  "$ui" shot "picker-$label"
  if ! "pick_in_$picker" "$name" "Delete image"; then
    echo "FAIL $label: the picker shows the picture" | tee -a "$checks"
    back_to "Enter group name" || fail "no new group after the picker"
    return 0
  fi
  "$ui" wait "Delete image" 20 || "$ui" wait "Decoding error" 10 || true
  "$ui" shot "group-picture-$label"
  check "$label: no decoding error" no_decoding_error
  check "$label: the picture becomes the group's picture" "$ui" find "Delete image"
  if ! no_decoding_error; then
    "$ui" click-text OK 10
  fi
}

colour_at_centre() {
  local x y png
  read -r x y _ < <("$ui" find "$1") || return 1
  "$ui" shot "$2" > /dev/null || return 1
  png=$(find "$UI_OUT" -maxdepth 1 -name "*-$2.png" | sort | tail -n 1)
  convert "$png" -alpha off -crop "1x1+$x+$y" -depth 8 txt:- | sed -n 's/^0,0: *(\([0-9]*\),\([0-9]*\),\([0-9]*\)).*/\1,\2,\3/p'
}

in_picture_colour() {
  local colour expected i
  colour=$(colour_at_centre "$1" "$2") || return 1
  echo "colour at the centre of \"$1\": $colour, of the picture: $picture_colour"
  IFS=, read -r -a colour <<< "$colour"
  IFS=, read -r -a expected <<< "$picture_colour"
  [ "${#colour[@]}" -eq 3 ] || return 1
  for i in 0 1 2; do
    [ "${colour[i]}" -ge $((expected[i] - 40)) ] && [ "${colour[i]}" -le $((expected[i] + 40)) ] || return 1
  done
}

sent_files() {
  adb shell run-as "$package" ls files/app_files 2> /dev/null | grep -c "^IMG_.*\.$1\$" || true
}

sent_file() {
  local deadline=$((SECONDS + 30))
  until [ "$(sent_files "$1")" -gt "$2" ]; do
    [ "$SECONDS" -lt "$deadline" ] || return 1
    sleep 1
  done
}

core_returned_no_image() {
  grep -c "core returned no image" "$UI_OUT/app.log" || true
}

send_image() {
  local picker=$1 name=$2 ext=$3 label=$4 colour=${5:-} sent no_image
  sent=$(sent_files "$ext")
  no_image=$(core_returned_no_image)
  "$ui" click-text Attach 10
  "$ui" click-text Image 10
  sleep 3
  "$ui" shot "picker-$label"
  if ! "pick_in_$picker" "$name" "Cancel image preview"; then
    if [ "$picker" = photos ]; then
      echo "NOTE $label: Google Photos does not list the folder $name" | tee -a "$checks"
    else
      echo "FAIL $label: the system photo picker shows no \"$name\"" | tee -a "$checks"
    fi
    back_to Attach || fail "no chat after the picker"
    return 0
  fi
  check "$label: the compose area shows the picked image" "$ui" wait "Cancel image preview" 30
  "$ui" shot "preview-$label"
  if [ -n "$colour" ]; then
    check "$label: the preview has the picture's colour" in_picture_colour "preview image" "preview-colour-$label"
  fi
  "$ui" click-text "Send Message" 10
  check "$label: the image is sent as a .$ext file" sent_file "$ext" "$sent"
  "$ui" shot "sent-$label"
  check "$label: the core resized the image" [ "$(core_returned_no_image)" -eq "$no_image" ]
}

send_images() {
  "$ui" click-text "$local_chat" 10
  "$ui" wait Attach 10
  send_image photos test-card jpg jpg
  send_image photos simplex-logo png png
  send_image photos one-colour jpg jpg-one-colour colour
  send_image photos two-frames gif gif-photos
}

pick_in_system_photo_picker() {
  local photos
  photos=$(image_picker_package)
  echo "image picker: $photos"
  [[ "$photos" =~ ^[a-z][a-z0-9_]*(\.[a-z0-9_]+)+$ ]] || fail "no single app opens ACTION_PICK for images: $photos"
  adb shell pm disable-user --user 0 "$photos"
  echo "image picker with $photos off: $(image_picker_package)"
  send_image system "GIF taken on" gif gif-system-picker
  back_to "Start new chat" || fail "no chat list after the system photo picker"
  "$ui" click-text "Start new chat" 10
  "$ui" click-text "Create group" 10
  "$ui" wait "Enter group name" 10
  group_picture system "Photo taken on" system-picker-group
  back_to "profile image placeholder" || fail "no chat list after the group picture"
  adb shell pm enable --user 0 "$photos"
}

console_command() {
  local x y
  for _ in 1 2 3; do
    open_settings
    for _ in 1 2 3 4; do
      read -r x y < <("$ui" text | sed -n -E 's/^([0-9]+),([0-9]+) [0-9]+\.[0-9]+\.[0-9]+.* \([0-9]+\)$/\1 \2/p') && break
      "$ui" scroll 540 1600 down
    done
    "$ui" click "$x" "$y"
    "$ui" click-text "Developer tools" 10
    "$ui" click-text "Chat console" 10
    read -r x y < <("$ui" tree | sed -n -E 's/^EditText .* at ([0-9]+),([0-9]+) size ([0-9]+)x([0-9]+).*/\1 \2 \3 \4/p' | awk '{ print $1 + int($3 / 2), $2 + int($4 / 2) }' | tail -n 1)
    "$ui" click "$x" "$y"
    if "$ui" type "$1"; then
      "$ui" click-text "Send Message" 10
      sleep 3
      "$ui" shot console
      "$ui" relaunch
      return
    fi
    "$ui" relaunch
  done
  fail "the chat console does not show the typed command"
}

picture_named_with_emoji() {
  local made=$UI_OUT/pictures
  printf 'cp /data/local/tmp/one-colour.jpg "files/app_files/\360\237\214\210.jpg"\n' > "$made/copy.sh"
  adb push "$made/one-colour.jpg" "$made/copy.sh" /data/local/tmp/ > /dev/null
  adb shell run-as "$package" sh /data/local/tmp/copy.sh
  console_command "/_create *1 json [{\"filePath\":\"\\ud83c\\udf08.jpg\",\"msgContent\":{\"type\":\"image\",\"text\":\"\",\"image\":\"\"}}]"
  "$ui" click-text "Private notes" 10
  "$ui" wait Image 20
  sleep 3
  check "a picture whose file name has an emoji is shown in its colour" in_picture_colour Image emoji-picture
  back_to "$search_field"
}

# private routing to unknown servers only: the preset servers that would proxy to the test SMP server can't reach the
# runner's 127.0.0.1; developer tools at the debug level put the app's debug log in logcat
started=$SECONDS
"$ui" start "$apk" NetworkSMPProxyMode=Unknown DeveloperTools=true LogLevel=DEBUG
first_screen || fail "no first onboarding screen 180 s after the start, or the app stopped: its crashes in logcat are below"
echo "first screen after $((SECONDS - started)) s"
"$ui" shot first-screen
if [ "$cases" = start ]; then
  echo "smoke test: the app shows its first screen"
  exit 0
fi

"$ui" click-text "Get started"
"$ui" click-text "Enter profile name" 30
"$ui" type citester
"$ui" wait citester 10
"$ui" shot profile-name
"$ui" click-text "Create profile"

"$ui" wait "Continue" 60
"$ui" shot your-network
"$ui" click-text "Continue"

allow_notifications_and_accept || fail "no chat list 120 s after Your network"
"$ui" shot chat-list
echo "onboarding reached the chat list $((SECONDS - started)) s after the start"

if [ "$cases" != onboarding ]; then
  if [ "$cases" = backend ]; then
    : "${NAMES_SERVER:?NAMES_SERVER must be the test SMP server address}"
    test_server
  fi
  add_images
  create_local_chat
  check_layout reachable
  "$ui" layout top
  check_layout top
  send_images
  pick_in_system_photo_picker
  picture_named_with_emoji
fi
check "the app is running and logged no crash" app_running

if grep -q '^FAIL' "$checks"; then
  fail "the smoke test failed checks: $(grep -c '^FAIL' "$checks") of $(grep -cE '^(PASS|FAIL)' "$checks")"
fi
echo "smoke test passed: $cases"
