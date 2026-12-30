#!/bin/bash

# Starts the desktop app on a virtual display and runs the scripted UI cases with the ui helper: onboarding to the
# chat list, a local group, then the chat list with the toolbar at the bottom (the default), a 1-time link, after which
# the subscription indicator's percentage reads 100%, the update channels in
# Settings with "Allow alpha builds" off and on, Alpha selected and reset to Stable by the toggle turned off,
# the chat list with the toolbar at the top, then
# tests/fixtures/test.jpg and logo-large-rgba.png picked in the file dialog and sent in the group, then, with
# UI_UPDATE_JARS and UI_UPDATE_KEY_FILE, UI updates of the next build numbers run, failed and removed at restarts.
# Usage: scripts/ci/desktop-linux/smoke-test.sh <app dir> <output dir> [start|onboarding|layouts|setup|backend]
# With "start" it stops at the first screen, for an agent to go on from; with "onboarding", at the chat list.
# "setup" creates the group, makes the test SMP server (backend.sh) the one that resolves SimpleX names, and stops;
# "backend" does the same, connects to the name that backend.sh registered, and goes on to both layouts.
# Both need NAMES_SERVER, the test SMP server's address.
# Each step saves a numbered screenshot and the text read from it to the output dir, prints the text to the log,
# and adds a line to steps.log there. What the screens show is checked without stopping: every check is listed in
# checks.txt and the job summary, and the test fails at the end if any failed. The app keeps running for later
# steps of the job, which get UI_OUT.

set -euo pipefail

app_dir=$1
export UI_OUT=$2
cases=${3:-layouts}
case "$cases" in
  start | onboarding | layouts | setup | backend) ;;
  *)
    echo "error: unknown case \"$cases\": start, onboarding, layouts (the default), setup or backend"
    exit 1
    ;;
esac
# backend.sh registered seeded.testing for ci_contact
name_label=seeded
local_chat="seeded notes"
ui=$(dirname "$0")/ui
checks=$UI_OUT/checks.txt
# switches are at the right of the left pane, where Settings open
switch_x=335
fixtures=$(cd "$(dirname "$0")/../../../tests/fixtures" && pwd)
state=${UI_STATE:-${RUNNER_TEMP:-/tmp}/ui}
settings=$state/config/simplex/settings.properties
ui_updates=$state/data/simplex/ui_updates
gradle_properties=$(dirname "$0")/../../../apps/multiplatform/gradle.properties
version=$(sed -n 's/^desktop.version_name=//p' "$gradle_properties")
compose_y=730
paperclip_x=415
message_x=700
compose_area=976x200+390+500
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
  echo "::group::app log, last 300 lines"
  tail -n 300 "$UI_OUT/app.log" || true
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

# text compared as ui compares it: letters and digits, lowercase, a lowercase l read as i
normalise() {
  tr -cd '[:alnum:]' <<< "$1" | tr '[:upper:]' '[:lower:]' | tr l i
}

# Prints "x y" of the text in the chat list pane, left of x 390: a phrase equal to it, else, unless the second argument
# is "exact", the first containing it. The chats, results and Settings are there; the right pane shows the open chat,
# which can have the same names.
left_pane_position() {
  local target line x y found=""
  target=$(normalise "$1")
  while IFS= read -r line; do
    x=${line%%,*}
    y=${line#*,}
    y=${y%% *}
    [ "$x" -lt 390 ] || continue
    case "$(normalise "${line#* }")" in
      "$target")
        echo "$x $y"
        return 0
        ;;
      *"$target"*)
        found=${found:-"$x $y"}
        ;;
    esac
  done < <("$ui" text)
  [ -n "$found" ] && [ "${2:-}" != exact ] || return 1
  echo "$found"
}

on_screen() {
  left_pane_position "$1" "${2:-}" > /dev/null
}

not_on_screen() {
  ! left_pane_position "$1" "${2:-}" > /dev/null
}

y_of() {
  local pos
  pos=$(left_pane_position "$1") || return 1
  cut -d ' ' -f 2 <<< "$pos"
}

above() {
  local a b
  a=$(y_of "$1") || return 1
  b=$(y_of "$2") || return 1
  [ "$a" -lt "$b" ]
}

# the value is on the same line as its setting's title
in_line_with() {
  local value title
  value=$(y_of "$1") || return 1
  title=$(y_of "$2") || return 1
  [ $((value - title)) -lt 10 ] && [ $((title - value)) -lt 10 ]
}

# Scrolls the left pane down until the text shows above its bottom toolbar.
scroll_to() {
  local y
  for _ in 1 2 3 4 5 6 7 8; do
    if y=$(y_of "$1") && [ "$y" -lt 640 ]; then
      return 0
    fi
    "$ui" scroll 195 400 down
  done
  return 1
}

# Escape closes one screen at a time, and clears the search field
back_to_chat_list() {
  for _ in 1 2 3 4 5 6; do
    on_chat_list && return 0
    "$ui" key Escape
  done
  on_chat_list
}

# New chat has the same search field
on_chat_list() {
  not_on_screen "Settings" && not_on_screen "Chat preferences" && not_on_screen "Network" && not_on_screen "New chat" && on_screen "Search or paste SimpleX link"
}

# Opens Settings from the user menu, behind the profile picture at the left of the toolbar, in the line of its title "Chats".
open_settings() {
  local y
  y=$(y_of Chats) || y=730
  "$ui" click 27 "$y"
  "$ui" click-text "Settings" 10
}

# Turns "Reachable app toolbars" off in Settings > Appearance, which moves the toolbar and the search field to the top.
use_top_toolbar() {
  local y
  "$ui" key Escape
  open_settings
  "$ui" click-text "Appearance" 10
  "$ui" wait "Reachable app toolbars" 10
  "$ui" shot appearance
  y=$(y_of "Reachable app toolbars")
  "$ui" click "$switch_x" "$y"
  "$ui" shot appearance-toolbar-switched
  back_to_chat_list || true
  "$ui" shot top-chat-list
  y=$(y_of "Search or paste SimpleX link") || fail "no search field after closing Settings"
  [ "$y" -lt 200 ] || fail "the search field is still at the bottom (y $y) after switching Reachable app toolbars"
}

# The search field and "Add list" next to it: at the bottom of the chat list, "Add list" above the field; at the top, below it.
check_layout() {
  local layout=$1 field
  field=$(y_of "Search or paste SimpleX link") || field=""
  "$ui" shot "$layout-layout"
  check "$layout: \"$local_chat\" listed" on_screen "$local_chat"
  if [ "$layout" = bottom ]; then
    check "bottom: the search field is at the bottom" [ "${field:-0}" -gt 600 ]
    check "bottom: \"Add list\" above the search field" above "Add list" "Search or paste SimpleX link"
  else
    check "top: the search field is at the top" [ "${field:-900}" -lt 200 ]
    check "top: \"Add list\" below the search field" above "Search or paste SimpleX link" "Add list"
  fi
}

# A group of the user's own: without chats the chat list shows no search field.
create_local_chat() {
  local y
  # the pencil at the right of the bottom toolbar opens New chat
  "$ui" click 363 730
  "$ui" click-text "Create group" 10
  "$ui" wait "Enter group name" 10
  y=$(y_of "Enter group name")
  "$ui" click 195 $((y + 40))
  "$ui" type "$local_chat"
  "$ui" shot new-group
  "$ui" click-text "Create group" 10
  "$ui" click-text "Skip inviting members" 10 || true
  "$ui" shot group-created
  "$ui" key Escape
  back_to_chat_list || fail "no chat list after creating the group"
  # the group stays open in the right pane: Escape doesn't close a chat on desktop
  on_screen "$local_chat" || fail "\"$local_chat\" is not in the chat list"
  "$ui" shot local-chat
}

indicator_full() {
  local out
  out=$("$ui" text) || fail "no screen"
  grep -qE '^[0-9]+,[0-9]+ (.*[^0-9])?1[0O][0O] ?%' <<< "$out"
}

indicator_not_full() {
  ! indicator_full
}

indicator_full_within() {
  local deadline=$((SECONDS + $1))
  until indicator_full; do
    [ "$SECONDS" -lt "$deadline" ] || return 1
    sleep 1
  done
}

check_indicator() {
  back_to_chat_list || fail "no chat list for the subscription indicator"
  "$ui" shot indicator-before
  check "indicator: not 100% before a 1-time link" indicator_not_full
  "$ui" click 363 730
  "$ui" click-text "Create 1-time link" 10
  "$ui" wait "Share this 1-time invite link" 60
  "$ui" shot one-time-link
  "$ui" key Escape
  if "$ui" wait "Keep unused invitation" 5; then
    "$ui" click-text Keep 5
  fi
  if on_screen "New chat" exact; then
    "$ui" click 27 730
  fi
  back_to_chat_list || fail "no chat list after the 1-time link"
  check "indicator: 100% within 30 s of a 1-time link" indicator_full_within 30
  "$ui" shot indicator-after
}

# The first item of the dropdown opened from the line at y $2, which repeats that line's value below it.
menu_first_item() {
  local target line x y deadline=$((SECONDS + 10))
  target=$(normalise "$1")
  while [ "$SECONDS" -lt "$deadline" ]; do
    while IFS= read -r line; do
      x=${line%%,*}
      y=${line#*,}
      y=${y%% *}
      if [ "$x" -lt 390 ] && [ "$y" -gt $(($2 + 20)) ] && [ "$(normalise "${line#* }")" = "$target" ]; then
        echo "$x $y"
        return 0
      fi
    done < <("$ui" text)
    sleep 1
  done
  return 1
}

# Clicks a server role's value until its dropdown shows. The menu is open when an item reads exactly "yes", which no
# role's value does ("default (yes)", "default (no)", "no"); it can take longer to show than OCR takes to read the screen.
open_role_menu() {
  for _ in 1 2 3; do
    "$ui" click-text "$1" 10 || return 1
    for _ in 1 2 3; do
      left_pane_position yes exact > /dev/null && return 0
      sleep 1
    done
  done
  return 1
}

# Settings > Network & servers: the test SMP server added with the names role, and names off for the preset
# operators, so that only the test server resolves names.
use_names_server() {
  local x y operator
  open_settings
  # OCR reads "Network & servers" as two phrases
  "$ui" click-text "Network" 10
  "$ui" click-text "Your servers" 10
  "$ui" click-text "Add server" 10
  "$ui" click-text "Enter server manually" 10
  "$ui" wait "Your server address" 10
  y=$(y_of "Your server address")
  "$ui" click 195 $((y + 50))
  "$ui" type "$NAMES_SERVER"
  y=$(y_of "Use for new connections")
  "$ui" click "$switch_x" "$y"
  "$ui" shot new-server
  "$ui" key Escape
  # the New server screen shows the address with "127.0.0.1" too, until it closes
  "$ui" wait "Add server" 10
  "$ui" wait "Test servers" 10
  "$ui" click-text "127.0.0.1" 10
  "$ui" wait "SMP server" 10
  scroll_to "To resolve names" || fail "no \"To resolve names\" in the test server's settings"
  # A dropdown opens from its value; a custom server's roles default to yes, yes and no, so the first "default (yes)"
  # is the receiving one. A directory service can't reply to queues on this server, so it only resolves names.
  open_role_menu "default (yes)" || fail "no menu for the test server's \"To receive\""
  # OCR misreads the short "no", the item after "yes"
  read -r x y < <(left_pane_position yes exact) || fail "the \"To receive\" menu closed"
  "$ui" click "$x" $((y + 48))
  # this menu opens over the address's QR code, where OCR can miss "yes", so it is the row under the menu's first item
  y=$(y_of "To resolve names")
  "$ui" click-text "default (no)" 10
  read -r x y < <(menu_first_item "default (no)" "$y") || fail "no menu for the test server's \"To resolve names\""
  "$ui" click "$x" $((y + 48))
  "$ui" shot names-server-roles
  # the first "default (yes)" and the first "yes" are on the lines after "To receive", so it is no
  in_line_with "default (yes)" "For private routing" || fail "the test server's \"To receive\" is still its default"
  in_line_with "yes" "To resolve names" || fail "the test server's \"To resolve names\" is not yes, or \"To receive\" is"
  "$ui" key Escape
  "$ui" wait "Add server" 10
  "$ui" key Escape
  for operator in "SimpleX Chat" Flux; do
    "$ui" click-text "$operator" 10
    # the operator's own toggle: the title "<operator> servers" can wrap
    "$ui" wait "Use servers" 10
    scroll_to "To resolve names" || fail "no \"To resolve names\" in the $operator settings"
    y=$(y_of "To resolve names")
    "$ui" click "$switch_x" "$y"
    "$ui" shot "names-off-$(tr -cd 'a-zA-Z' <<< "$operator")"
    "$ui" key Escape
    "$ui" wait "Your servers" 10
  done
  scroll_to "Save servers" || fail "no \"Save servers\" in Network & servers"
  "$ui" click-text "Save servers" 10
  sleep 2
  "$ui" shot servers-saved
  back_to_chat_list || fail "no chat list after saving the servers"
}

# A bare name in the search field is offered with the .testing domain; the test SMP server resolves it to ci_contact's
# address, and the app shows that profile before connecting.
connect_by_name() {
  "$ui" click-text "Search or paste SimpleX link"
  "$ui" type "$name_label"
  "$ui" wait "Connect to $name_label.testing" 15
  "$ui" shot name-typed
  "$ui" click-text "Connect to $name_label.testing"
  check "$name_label.testing resolves to ci_contact" "$ui" wait ci_contact 60
  check "the app offers to open a new chat with ci_contact" "$ui" wait "Open new chat" 10
  "$ui" shot name-resolved
  "$ui" click-text Cancel 10 || "$ui" key Escape
  back_to_chat_list || fail "no chat list after the name's alert"
}

sent_files() {
  find "$state/data" -name "IMG_*.$1" | wc -l
}

sent_file() {
  local deadline=$((SECONDS + 30))
  until [ "$(sent_files "$1")" -gt "$2" ]; do
    [ "$SECONDS" -lt "$deadline" ] || return 1
    sleep 1
  done
}

latest_shot() {
  find "$UI_OUT" -maxdepth 1 -name "[0-9][0-9]-$1.png" | sort | tail -n 1
}

compose_changed() {
  local changed
  convert "$(latest_shot "$1")" -crop "$compose_area" +repage "$UI_OUT/compose-$1.png"
  convert "$(latest_shot "$2")" -crop "$compose_area" +repage "$UI_OUT/compose-$2.png"
  changed=$(compare -metric AE -fuzz 10% "$UI_OUT/compose-$1.png" "$UI_OUT/compose-$2.png" null: 2>&1 || true)
  changed=${changed%% *}
  echo "pixels changed above the message field: $changed"
  [ "${changed%%.*}" -gt 2000 ]
}

core_returned_no_image() {
  grep -c "core returned no image" "$UI_OUT/app.log" || true
}

send_image() {
  local file=$1 ext=$2 sent no_image x y
  sent=$(sent_files "$ext")
  no_image=$(core_returned_no_image)
  "$ui" shot "before-$ext"
  "$ui" click "$paperclip_x" "$compose_y"
  "$ui" click-text Image 10
  "$ui" wait "File Name" 20
  "$ui" shot "file-dialog-$ext"
  read -r x y _ < <("$ui" find "File Name")
  "$ui" click $((x + 250)) "$y"
  "$ui" type "$fixtures/$file"
  "$ui" key Return
  sleep 3
  "$ui" shot "preview-$ext"
  check "$ext: the compose area shows the picked image" compose_changed "before-$ext" "preview-$ext"
  "$ui" click "$message_x" "$compose_y"
  "$ui" key Return
  check "$ext: the image is sent as a .$ext file" sent_file "$ext" "$sent"
  "$ui" shot "sent-$ext"
  check "$ext: the core resized the image" [ "$(core_returned_no_image)" -eq "$no_image" ]
}

send_images() {
  local x y
  read -r x y < <(left_pane_position "$local_chat") || fail "no \"$local_chat\" in the chat list"
  "$ui" click "$x" "$y"
  send_image test.jpg jpg
  send_image logo-large-rgba.png png
}

open_update_channels() {
  local x y
  read -r x y < <(left_pane_position "$1" exact) || fail "no update channel $1 in Settings > app version"
  "$ui" click "$x" "$y"
  "$ui" wait Beta 10 || fail "no update channel menu"
}

switch_internal_builds() {
  local y
  "$ui" click-text "Developer tools" 10
  "$ui" wait "Show developer options" 10
  scroll_to "Allow alpha builds" || fail "no \"Allow alpha builds\" in Developer tools"
  "$ui" shot "internal-builds-before-$1"
  y=$(y_of "Allow alpha builds")
  "$ui" click "$switch_x" "$y"
  "$ui" shot "internal-builds-$1"
}

update_check_lines() {
  grep -cE "Failed to get the latest release|Skipping update|No assets to download" "$UI_OUT/app.log" || true
}

end_update_check() {
  for _ in $(seq 30); do
    if "$ui" find "Remind later" > /dev/null 2>&1; then
      "$ui" click-text "Remind later" 10
      return 0
    fi
    [ "$(update_check_lines)" -gt "$1" ] && return 0
    sleep 1
  done
  return 1
}

open_app_version() {
  local x y
  open_settings
  scroll_to "$version" || fail "no app version $version in Settings"
  read -r x y < <(left_pane_position "$version") || fail "no app version $version in Settings"
  "$ui" click "$x" "$y"
  "$ui" wait "Check for updates" 10
}

check_internal_builds() {
  local lines
  open_app_version
  open_update_channels Disabled
  "$ui" shot update-channels
  check "the update channels lack Alpha while alpha builds are not allowed" not_on_screen Alpha exact
  "$ui" click-text "App version" 10
  switch_internal_builds on
  check "\"Allow alpha builds\" is saved on" grep -qx AllowInternalBuilds=true "$settings"
  "$ui" key Escape
  "$ui" wait "Check for updates" 10
  open_update_channels Disabled
  "$ui" shot update-channels-internal
  check "the update channels list Alpha while alpha builds are allowed" on_screen Alpha exact
  lines=$(update_check_lines)
  "$ui" click-text Alpha 10
  check "the update check started by selecting Alpha logs its end or offers an update, closed with Remind later" end_update_check "$lines"
  "$ui" shot update-channel-internal
  check "Alpha is saved as the update channel" grep -qx AppUpdateChannel=INTERNAL "$settings"
  check "Alpha is shown as the update channel" in_line_with Alpha "Check for updates"
  lines=$(update_check_lines)
  switch_internal_builds off
  check "the update check started by the reset to Stable logs its end or offers an update, closed with Remind later" end_update_check "$lines"
  check "\"Allow alpha builds\" is saved off" grep -qx AllowInternalBuilds=false "$settings"
  check "the update channel is saved as Stable after alpha builds are not allowed" grep -qx AppUpdateChannel=STABLE "$settings"
  "$ui" key Escape
  "$ui" wait "Check for updates" 10
  "$ui" shot update-channel-stable
  check "Stable is shown as the update channel after alpha builds are not allowed" in_line_with Stable "Check for updates"
  open_update_channels Stable
  "$ui" shot update-channels-reset
  check "the update channels lack Alpha after alpha builds are not allowed" not_on_screen Alpha exact
  "$ui" click-text "App version" 10
  back_to_chat_list || fail "no chat list after the update channels"
}

stage_ui_update() {
  python3 "$(dirname "$0")/ui-update.py" "$app_dir" "$UI_UPDATE_JARS" "$UI_UPDATE_KEY_FILE" "$1" "$ui_updates/$1" "${@:2}"
}

ui_update_state() {
  [ "$(cat "$ui_updates/$1/state" 2> /dev/null)" = "$2" ]
}

ui_update_confirmed() {
  for _ in $(seq 30); do
    ui_update_state "$1" CONFIRMED && return 0
    sleep 1
  done
  return 1
}

ui_update_removed() {
  for _ in $(seq 30); do
    [ -e "$ui_updates/$1" ] || return 0
    sleep 1
  done
  return 1
}

start_app() {
  local lines
  lines=$(update_check_lines)
  "$ui" start "$app_dir"
  "$ui" wait "Search or paste SimpleX link" 60 || fail "no chat list after the app started"
  end_update_check "$lines" || true
}

use_installed_ui() {
  open_app_version
  "$ui" click-text "Developer tools" 10
  "$ui" wait "Show developer options" 10
  scroll_to "Use the installed UI" || fail "no \"Use the installed UI\" in Developer tools"
  "$ui" shot use-installed-ui
  "$ui" click-text "Use the installed UI" 10
  "$ui" wait "Please restart the app." 10 || fail "no request to restart after \"Use the installed UI\""
  "$ui" shot use-installed-ui-restart
  "$ui" click-text OK 10
  back_to_chat_list || fail "no chat list after \"Use the installed UI\""
}

app_build() {
  local shown=0
  open_app_version
  "$ui" shot "app-build-$1"
  on_screen "App build: $1" || shown=1
  back_to_chat_list || fail "no chat list after the app version"
  return $shown
}

check_ui_updates() {
  local code lines
  code=$(sed -n 's/^desktop.version_code=//p' "$gradle_properties")
  "$ui" stop
  sed -i -e 's/^AppUpdateChannel=.*/AppUpdateChannel=INTERNAL/' -e 's/^AllowInternalBuilds=.*/AllowInternalBuilds=true/' "$settings"
  stage_ui_update $((code + 1))
  start_app
  check "the UI update of build $((code + 1)) runs after a restart" app_build $((code + 1))
  check "the UI update $((code + 1)) is confirmed after the chat started" ui_update_confirmed $((code + 1))
  "$ui" stop
  stage_ui_update $((code + 2)) --without chat/simplex/desktop/MainKt.class
  start_app
  check "the UI update $((code + 2)) without its main class is marked failed" ui_update_state $((code + 2)) FAILED
  check "the UI update $((code + 1)) runs after $((code + 2)) failed to load" app_build $((code + 1))
  check "the restarted UI update $((code + 1)) is confirmed again" ui_update_confirmed $((code + 1))
  "$ui" stop
  stage_ui_update $((code + 3))
  "$ui" start "$app_dir"
  "$ui" stop
  check "the UI update $((code + 3)) stays started when the app stops before the confirmation" ui_update_state $((code + 3)) STARTED
  start_app
  check "the UI update $((code + 3)) is marked failed at the next start" ui_update_state $((code + 3)) FAILED
  check "the UI update $((code + 1)) runs after $((code + 3)) failed to start" app_build $((code + 1))
  check "the restarted UI update $((code + 1)) is confirmed again" ui_update_confirmed $((code + 1))
  "$ui" stop
  printf x >> "$(ls "$ui_updates/$((code + 1))"/common-desktop-*.jar)"
  start_app
  check "the UI update $((code + 1)) with a changed jar is removed" [ ! -e "$ui_updates/$((code + 1))" ]
  check "the installed UI of build $code runs after the UI updates failed" app_build "$code"
  "$ui" stop
  stage_ui_update $((code + 4))
  start_app
  check "the UI update $((code + 4)) is confirmed after the chat started" ui_update_confirmed $((code + 4))
  check "the older UI update $((code + 2)) stays until $((code + 4)) is confirmed at a second start" [ -e "$ui_updates/$((code + 2))" ]
  "$ui" stop
  start_app
  check "the older UI updates are removed once $((code + 4)) is confirmed at a second start" ui_update_removed $((code + 2))
  use_installed_ui
  check "\"Use the installed UI\" marks the running UI update $((code + 4)) failed" ui_update_state $((code + 4)) FAILED
  "$ui" stop
  start_app
  check "the installed UI of build $code runs after \"Use the installed UI\"" app_build "$code"
  "$ui" stop
  stage_ui_update $((code + 5))
  start_app
  check "the UI update $((code + 5)) is confirmed after the chat started" ui_update_confirmed $((code + 5))
  "$ui" stop
  "$ui" start "$app_dir"
  "$ui" stop
  check "the confirmed UI update $((code + 5)) is on trial when the app stops before its confirmation" ui_update_state $((code + 5)) RESTARTED
  start_app
  check "the confirmed UI update $((code + 5)) is marked failed at the next start" ui_update_state $((code + 5)) FAILED
  check "the installed UI of build $code runs after $((code + 5)) failed to start" app_build "$code"
  "$ui" stop
  stage_ui_update $((code + 6))
  start_app
  check "the UI update $((code + 6)) is confirmed after the chat started" ui_update_confirmed $((code + 6))
  open_app_version
  lines=$(update_check_lines)
  switch_internal_builds off
  check "the update check started by leaving Alpha logs its end or offers an update, closed with Remind later" end_update_check "$lines"
  check "leaving Alpha marks the running UI update $((code + 6)) removed" ui_update_state $((code + 6)) REMOVED
  check "leaving Alpha deletes the UI update $((code + 5))" [ ! -e "$ui_updates/$((code + 5))" ]
  back_to_chat_list || fail "no chat list after leaving Alpha"
  "$ui" stop
  start_app
  check "the removed UI update $((code + 6)) is deleted at the next start" [ ! -e "$ui_updates/$((code + 6))" ]
  check "the installed UI of build $code runs after leaving Alpha" app_build "$code"
}

reload_ui() {
  local x y
  open_app_version
  "$ui" click-text "Developer tools" 10
  "$ui" wait "Show developer options" 10
  scroll_to "Reload UI" || fail "no \"Reload UI\" in Developer tools"
  read -r x y < <(left_pane_position "Reload UI") || fail "no \"Reload UI\" in Developer tools"
  "$ui" shot "reload-ui-$1"
  "$ui" click "$x" "$y"
  "$ui" wait "Search or paste SimpleX link" 60 || fail "no chat list after the UI reload"
}

ui_reloads() {
  grep -c "I: UI reload" "$UI_OUT/app.log" || true
}

chat_running_responses() {
  grep -c "response type chatRunning" "$UI_OUT/app.log" || true
}

check_ui_reload() {
  local code next reloads running
  code=$(sed -n 's/^desktop.version_code=//p' "$gradle_properties")
  next=$((code + 7))
  "$ui" stop
  sed -i -e 's/^AppUpdateChannel=.*/AppUpdateChannel=INTERNAL/' -e 's/^AllowInternalBuilds=.*/AllowInternalBuilds=true/' "$settings"
  start_app
  reloads=$(ui_reloads)
  running=$(chat_running_responses)
  stage_ui_update $next
  reload_ui first
  check "the UI reloads from the UI update $next, with the jars of build $((code + 1)), without a restart" app_build $((code + 1))
  check "the reloaded UI finds the chat running" [ "$(chat_running_responses)" -gt "$running" ]
  check "the reloaded UI lists \"$local_chat\"" on_screen "$local_chat"
  check "the UI update $next is confirmed after the reload" ui_update_confirmed $next
  reload_ui second
  check "the UI reloads again from the UI update $next" app_build $((code + 1))
  use_installed_ui
  check "\"Use the installed UI\" marks the UI update $next failed" ui_update_state $next FAILED
  check "\"Use the installed UI\" keeps the UI update $next running until a restart" app_build $((code + 1))
  reload_ui third
  check "a reload after \"Use the installed UI\" runs the installed UI of build $code" app_build "$code"
  sleep 15
  check "the installed UI in a class loader of its own writes no state file into the app" [ ! -e "$app_dir/lib/app/state" ]
  check "the app logs the three reloads" [ "$(ui_reloads)" -eq $((reloads + 3)) ]
  grep "I: UI reload" "$UI_OUT/app.log"
}

# private routing to unknown servers only: the preset servers that would proxy name lookups can't reach the test SMP
# server on 127.0.0.1; developer tools at the debug level put the app's debug log in app.log
"$ui" start "$app_dir" NetworkSMPProxyMode=Unknown DeveloperTools=true LogLevel=DEBUG ShowSubscriptionPercentage=true AppUpdateNoticeShown=true LANoticeShown=true

# onboarding to the chat list
"$ui" wait "Create your profile" 180
"$ui" shot first-screen
if [ "$cases" = start ]; then
  echo "smoke test: the app shows its first screen"
  exit 0
fi
"$ui" click-text "Create your profile"

"$ui" wait "Create profile" 30
"$ui" click-text "Enter profile name"
"$ui" type citester
"$ui" shot profile-name
"$ui" click-text "Create profile"

# a new desktop database gets a random passphrase, which onboarding offers to replace
"$ui" wait "Use random passphrase" 60
"$ui" shot database-passphrase
"$ui" click-text "Use random passphrase"
"$ui" wait "OK" 10
"$ui" shot random-passphrase-alert
"$ui" click-text "OK"

"$ui" wait "Continue" 60
"$ui" shot your-network
"$ui" click-text "Continue"

"$ui" wait "Accept" 30
"$ui" shot network-commitments
"$ui" click-text "Accept"

"$ui" wait "Talk to someone" 60
sleep 3
"$ui" shot chat-list
if [ "$cases" = onboarding ]; then
  echo "smoke test passed: onboarding reached the chat list"
  exit 0
fi

create_local_chat
if [ "$cases" = setup ] || [ "$cases" = backend ]; then
  : "${NAMES_SERVER:?NAMES_SERVER must be the test SMP server address}"
  use_names_server
  if [ "$cases" = setup ]; then
    echo "smoke test setup done: \"$local_chat\" created, $NAMES_SERVER resolves names"
    exit 0
  fi
  connect_by_name
fi

check_layout bottom
check_indicator
check_internal_builds
use_top_toolbar
check_layout top
send_images
if [ -n "${UI_UPDATE_JARS:-}" ]; then
  check_ui_updates
  check_ui_reload
fi

if grep -q '^FAIL' "$checks"; then
  fail "the smoke test failed checks: $(grep -c '^FAIL' "$checks") of $(grep -cE '^(PASS|FAIL)' "$checks")"
fi
echo "smoke test passed: onboarding reached the chat list, which shows \"$local_chat\" with the toolbar at the bottom and at the top"
