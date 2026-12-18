#!/bin/bash

set -uo pipefail

app_dir=$(cd "$1" && pwd)
export UI_OUT=$2
export UI_STATE=$3
mode=$4
here=$(cd "$(dirname "$0")" && pwd)
state=$UI_STATE
app_log=$UI_OUT/app.log
checks=$UI_OUT/checks.txt
mkdir -p "$UI_OUT" "$state/data" "$state/config" "$state/tmp" "$state/ocr"
: > "$checks"
: > "$app_log"
pids=()
case "$mode" in
  xwayland) wayland=yes ;;
  *) wayland=no ;;
esac
case "$mode" in
  fcitx) im=fcitx ;;
  *) im=ibus ;;
esac
scale=1
[ "$mode" = hidpi ] && scale=2

log() {
  echo "$(date -u +%H:%M:%S) $*" | tee -a "$UI_OUT/steps.log"
}

check() {
  local what=$1
  shift
  if "$@"; then
    echo "PASS $mode: $what" | tee -a "$checks"
  else
    echo "FAIL $mode: $what" | tee -a "$checks"
    echo "::error::$mode: $what"
  fi
}

finish() {
  [ -f "$state/app.pid" ] && kill "$(cat "$state/app.pid")" 2> /dev/null
  ibus exit 2> /dev/null
  pkill -x fcitx5 2> /dev/null
  for pid in "${pids[@]}"; do kill "$pid" 2> /dev/null; done
  if [ -n "${GITHUB_STEP_SUMMARY:-}" ] && [ -s "$checks" ]; then
    {
      echo "### Qt view: $mode"
      echo
      sed 's/^/- /' "$checks"
    } >> "$GITHUB_STEP_SUMMARY"
  fi
  if grep -q '^FAIL' "$checks" || ! grep -q '^PASS' "$checks"; then
    echo "Qt view tests failed in $mode: $(grep -c '^FAIL' "$checks") of $(grep -cE '^(PASS|FAIL)' "$checks") checks"
    exit 1
  fi
}
trap finish EXIT

start_display() {
  pkill -KILL -f "$app_dir/bin/simplex" 2> /dev/null
  pkill -KILL -x Xvfb 2> /dev/null
  pkill -KILL -x sway 2> /dev/null
  pkill -KILL -x fcitx5 2> /dev/null
  sleep 1
  if [ "$wayland" = yes ]; then
    export XDG_RUNTIME_DIR=$state/runtime
    mkdir -p "$XDG_RUNTIME_DIR"
    chmod 700 "$XDG_RUNTIME_DIR"
    local before x=""
    before=$(ls /tmp/.X11-unix 2> /dev/null)
    printf 'xwayland force\noutput HEADLESS-1 resolution 1440x900\n' > "$state/sway.conf"
    WLR_BACKENDS=headless WLR_RENDERER=pixman WLR_LIBINPUT_NO_DEVICES=1 sway --config "$state/sway.conf" \
      > "$UI_OUT/sway.log" 2>&1 &
    pids+=($!)
    for _ in $(seq 40); do
      WAYLAND_DISPLAY=$(find "$XDG_RUNTIME_DIR" -maxdepth 1 -type s -name 'wayland-*' -printf '%f\n' | head -n 1)
      [ -n "$WAYLAND_DISPLAY" ] && break
      sleep 0.5
    done
    export WAYLAND_DISPLAY
    for _ in $(seq 40); do
      x=$(comm -13 <(echo "$before") <(ls /tmp/.X11-unix 2> /dev/null) | head -n 1)
      [ -n "$x" ] && break
      sleep 0.5
    done
    export UI_DISPLAY=":${x#X}"
  else
    export UI_DISPLAY=:99
    Xvfb "$UI_DISPLAY" -screen 0 "$((1440 * scale))x$((900 * scale))x24" -nolisten tcp > "$UI_OUT/xvfb.log" 2>&1 &
    pids+=($!)
  fi
  export DISPLAY=$UI_DISPLAY
  for _ in $(seq 40); do
    xdpyinfo > /dev/null 2>&1 && break
    sleep 0.5
  done
  if [ "$wayland" = no ]; then
    openbox --sm-disable > "$UI_OUT/openbox.log" 2>&1 &
    pids+=($!)
  fi
  log "display $DISPLAY ($mode), wayland ${WAYLAND_DISPLAY:-none}"
}

start_services() {
  eval "$(dbus-launch --sh-syntax)"
  pids+=("$DBUS_SESSION_BUS_PID")
  /usr/libexec/at-spi-bus-launcher --launch-immediately > "$UI_OUT/at-spi.log" 2>&1 &
  pids+=($!)
  if [ "$im" = fcitx ]; then
    mkdir -p "$HOME/.config/fcitx5"
    printf '%s\n' '[Groups/0]' 'Name=Default' 'Default Layout=us' 'DefaultIM=pinyin' '' \
      '[Groups/0/Items/0]' 'Name=keyboard-us' 'Layout=' '' '[Groups/0/Items/1]' 'Name=pinyin' 'Layout=' '' \
      '[GroupOrder]' '0=Default' > "$HOME/.config/fcitx5/profile"
    fcitx5 -d -r > "$UI_OUT/fcitx5.log" 2>&1
    for _ in $(seq 40); do
      fcitx5-remote > /dev/null 2>&1 && break
      sleep 0.5
    done
    export XMODIFIERS=@im=fcitx
  else
    ibus-daemon --daemonize --replace > "$UI_OUT/ibus.log" 2>&1
    for _ in $(seq 40); do
      ibus list-engine > /dev/null 2>&1 && break
      sleep 0.5
    done
    export IBUS_ADDRESS_FILE
    IBUS_ADDRESS_FILE=$(ls -t "$HOME"/.config/ibus/bus/* | head -n 1)
    gsettings set org.freedesktop.ibus.general use-global-engine true 2> /dev/null
    export XMODIFIERS=@im=ibus
  fi
  log "session bus $DBUS_SESSION_BUS_ADDRESS, XMODIFIERS $XMODIFIERS"
}

app_env() {
  unset WAYLAND_DISPLAY QT_IM_MODULE QT_IM_MODULES
  export XDG_DATA_HOME=$state/data XDG_CONFIG_HOME=$state/config
  export JAVA_TOOL_OPTIONS="-Djava.io.tmpdir=$state/tmp -Dskiko.renderApi=SOFTWARE"
  export LD_LIBRARY_PATH=$app_dir/lib/app/resources
  [ "$mode" = old-x11 ] && export LD_LIBRARY_PATH=$state/old-x11:$LD_LIBRARY_PATH
  export QT_LINUX_ACCESSIBILITY_ALWAYS_ON=1
  case "$mode" in
    default-renderer) ;;
    renderer-failure) export QSG_RHI_BACKEND=vulkan VK_ICD_FILENAMES=$state/no-driver.json VK_DRIVER_FILES=$state/no-driver.json ;;
    *) export QT_QUICK_BACKEND=software ;;
  esac
  [ "$mode" = hidpi ] && export GDK_SCALE=2
}

start_app() {
  log "start app"
  (
    app_env
    exec setsid "$app_dir/bin/simplex" < /dev/null >> "$app_log" 2>&1
  ) &
  app_pid=$!
  echo "$app_pid" > "$state/app.pid"
  win=$(timeout 180 xdotool search --sync --onlyvisible --name '^SimpleX$' | head -n 1)
  if [ -z "$win" ]; then
    log "error: no app window"
    return 1
  fi
  log "app window $win"
}

second_launch() {
  (
    app_env
    timeout 60 "$app_dir/bin/simplex" "$@" < /dev/null >> "$UI_OUT/second-launch.log" 2>&1
  )
}

alive() {
  ps -o stat= -p "$1" 2> /dev/null | grep -qv Z
}

stop_app() {
  local pid
  pid=$(cat "$state/app.pid")
  kill "$pid" 2> /dev/null
  for _ in $(seq 20); do
    alive "$pid" || break
    sleep 0.5
  done
  kill -9 "$pid" 2> /dev/null
  rm -f "$state/app.pid"
  log "app stopped"
}

grab() {
  if [ "$wayland" = yes ]; then
    timeout 20 grim "$1"
  else
    timeout 20 import -window root "$1"
  fi
}

shot() {
  local n f
  n=$(find "$UI_OUT" -maxdepth 1 -name '[0-9][0-9]-*.png' | wc -l)
  f=$(printf '%s/%02d-%s.png' "$UI_OUT" $((n + 1)) "$1")
  grab "$f"
  log "shot $(basename "$f")"
}

ocr_find() {
  local o=$state/ocr
  grab "$o/screen.png" || return 1
  convert "$o/screen.png" -colorspace Gray -depth 8 "$o/gray.pgm"
  convert "$o/gray.pgm" -resize 200% -lat 60x60-5% "$o/dark.png"
  convert "$o/gray.pgm" \( +clone -morphology Erode Rectangle:9x1 -morphology Erode Rectangle:1x9 -morphology Dilate Rectangle:9x1 -morphology Dilate Rectangle:1x9 \) -compose Difference -composite -negate -resize 200% "$o/light.png"
  tesseract "$o/dark.png" "$o/dark" --psm 11 tsv > /dev/null 2>&1
  tesseract "$o/light.png" "$o/light" --psm 11 tsv > /dev/null 2>&1
  python3 "$here/../desktop-linux/screen-text.py" 2 "$o" find "$1"
}

ocr_has() {
  ocr_find "$1" > /dev/null 2>&1
}

wait_text() {
  local deadline=$((SECONDS + $2))
  until ocr_has "$1"; do
    [ "$SECONDS" -lt "$deadline" ] || return 1
    sleep 0.5
  done
}

click() {
  timeout 10 xdotool mousemove "$1" "$2" click "${3:-1}"
  sleep 1
  log "click $1,$2"
}

key() {
  for k in "$@"; do
    timeout 10 xdotool key --delay 80 -- "$k"
  done
  sleep 1
  log "key $*"
}

type_text() {
  timeout 20 xdotool type --delay 60 -- "$1"
  sleep 1
  log "type \"$1\""
}

qt_state() {
  grep -aoE 'state [0-9]+ focusWindow=.*' "$app_log" | tail -n 1
}

state_has() {
  qt_state | grep -qF -- "$1"
}

state_shows() {
  for _ in $(seq 20); do
    state_has "$1" && return 0
    sleep 0.25
  done
  return 1
}

state_value() {
  qt_state | grep -oE "$1=[^ ]+" | cut -d= -f2
}

composing() {
  for _ in $(seq 20); do
    qt_state | grep -q 'field="" preedit="[^"]' && return 0
    sleep 0.25
  done
  return 1
}

x_window() {
  local tree line
  tree=$(timeout 10 xwininfo -tree -id "$win" 2> /dev/null)
  line=$(grep -m 1 "$1" <<< "$tree") || return 1
  sed -E 's/.* ([0-9]+)x([0-9]+)\+-?[0-9]+\+-?[0-9]+ +\+(-?[0-9]+)\+(-?[0-9]+).*/\3 \4 \1 \2/' <<< "$line"
}

canvas_rect() {
  x_window 'XEmbedCanvasPeer'
}

view_rect() {
  x_window '"Chats"'
}

view_shown() {
  for _ in $(seq 40); do
    view_rect > /dev/null && return 0
    sleep 0.25
  done
  return 1
}

view_removed() {
  for _ in $(seq 40); do
    view_rect > /dev/null || return 0
    sleep 0.25
  done
  return 1
}

layout() {
  read -r canvas_x canvas_y canvas_w canvas_h < <(canvas_rect) || return 1
  qt_top=$canvas_y
  qt_bottom=$((canvas_y + canvas_h))
  field_x=$((canvas_x + canvas_w / 2))
  qt_field_y=$((qt_bottom - 30 * scale))
  toolbar_y=$((qt_bottom + 28 * scale))
  profile_x=$((canvas_x + 27 * scale))
  new_chat_x=$((canvas_x + 363 * scale))
  compose_x=$((canvas_x + 300 * scale))
  center_x=$((canvas_x + canvas_w + 300 * scale))
  center_y=$((canvas_y + 300 * scale))
  log "canvas $canvas_x,$canvas_y ${canvas_w}x$canvas_h"
}

row_y() {
  echo $((qt_top + (31 + 32 + 64 * $1) * scale))
}

colour_rect() {
  grab "$state/ocr/screen.png" || return 1
  convert "$state/ocr/screen.png" -fuzz 5% -fill black +opaque "$1" -format '%@' info: \
    | sed -E 's/^([0-9]+)x([0-9]+)\+([0-9]+)\+([0-9]+)$/\3 \4 \1 \2/'
}

last_frame_top() {
  local x y w magenta
  read -r x y w _ <<< "$1"
  magenta=$(colour_rect '#ff00ff') || return 1
  log "last frame's border $magenta, canvas before the overlay $1"
  read -r mx my mw _ <<< "$magenta"
  [ "$mx" = "$x" ] && [ "$my" = "$y" ] && [ "$mw" = "$w" ]
}

geometry_equals_canvas() {
  local canvas view magenta w h
  canvas=$(canvas_rect) || return 1
  view=$(view_rect) || return 1
  magenta=$(colour_rect '#ff00ff') || return 1
  read -r _ _ w h <<< "$canvas"
  log "geometry: canvas $canvas, view $view, magenta border $magenta, Qt's $(qt_state | grep -oE 'geometry=[^ ]+ [^ ]+')"
  [ "$canvas" = "$view" ] && [ "$canvas" = "$magenta" ] && state_shows "geometry=0,0 $((w / scale))x$((h / scale))"
}

view_started() {
  for _ in $(seq 120); do
    [ -n "$(qt_state)" ] && view_shown && return 0
    sleep 0.5
  done
  return 1
}

show() {
  check "the view starts and shows inside the app window" view_started
  sleep 3
  layout
  shot view-shown
  timeout 10 xwininfo -root -tree > "$UI_OUT/x-windows-shown.txt" 2>&1
  check "the view's geometry equals the canvas's, and its border is drawn at the canvas's edges" geometry_equals_canvas
  check "the view's rows are drawn in the app window" ocr_has "Alice Wong"
}

accessibility() {
  timeout 60 python3 "$here/atspi.py" tree > "$UI_OUT/atspi-tree.txt" 2>&1
  check "AT-SPI lists the view's rows with names" grep -q 'list item "Alice Wong, See you at ten tomorrow, 10:42"' "$UI_OUT/atspi-tree.txt"
}

focus_and_typing() {
  click "$compose_x" "$toolbar_y"
  key Tab
  check "Tab from Compose focuses the view's first row" state_shows "focusItem=row:Alice Wong"
  check "the view's window is Qt's focus window after Tab" state_shows "focusWindow=view"
  key Down Down
  check "Down Down moves the view's list to the third row" state_shows "currentIndex=2"
  key Tab
  check "Tab moves to the view's text field" state_shows "focusItem=field"
  type_text "hello qt"
  check "typing reaches the view's text field" state_shows 'field="hello qt"'
  shot field-typed
  key Tab
  check "Tab from the view's text field leaves the view" state_shows "focusWindow=none"
  type_text "x"
  check "keys after Tab out do not reach the view" state_has 'field="hello qt"'
  key shift+Tab
  check "Shift+Tab from Compose returns to the view's text field" state_shows "focusItem=field"
  key shift+Tab
  check "Shift+Tab moves to the view's list" state_shows "focusItem=row:Carol Diaz"
  click "$field_x" "$(row_y 4)"
  check "a click on the fifth row selects it" state_shows "currentIndex=4"
  check "the view is focused after the click" state_shows "focusWindow=view"
  click "$field_x" "$qt_field_y"
  type_text " click"
  check "a click on the view's field and typing reach it" state_shows 'field="hello qt click"'
  click "$compose_x" "$toolbar_y"
  check "the view is not focused after a click on Compose" state_shows "focusWindow=none"
  type_text "z"
  check "keys after a click on Compose do not reach the view" state_has 'field="hello qt click"'
  click "$field_x" "$(row_y 1)"
  click "$field_x" "$(row_y 3)"
  click "$field_x" "$qt_field_y"
  key ctrl+a BackSpace
  type_text "three"
  check "after three clicks into the view, typing reaches its field" state_shows 'field="three"'
}

wheel() {
  local before after
  click "$compose_x" "$toolbar_y"
  before=$(state_value contentY)
  timeout 10 xdotool mousemove "$field_x" "$(row_y 2)"
  sleep 0.5
  timeout 10 xdotool click --repeat 5 --delay 120 5
  sleep 2
  after=$(state_value contentY)
  log "wheel: contentY $before -> $after"
  check "the wheel over the view scrolls its list" awk -v a="${before:-0}" -v b="${after:-0}" 'BEGIN { exit !(b > a) }'
  check "the wheel over the view leaves the keyboard focus in Compose" state_has "focusWindow=none"
  timeout 10 xdotool click --repeat 5 --delay 120 4
  sleep 1
}

focus_field() {
  if [ "$wayland" = yes ]; then
    key shift+Tab
  else
    click "$field_x" "$qt_field_y"
  fi
  key ctrl+a BackSpace
}

input_method() {
  focus_field
  if [ "$im" = fcitx ]; then
    fcitx5-remote -s pinyin
  else
    ibus engine libpinyin
  fi
  type_text "nihao"
  sleep 1
  shot ime-preedit
  check "the $im input method composes in the view's field: a preedit, the field still empty" composing
  key space
  sleep 1
  shot ime-committed
  check "the $im input method commits exactly 你好 into the view's field" state_shows "$(printf 'field="\\u%s\\u%s"' 4f60 597d)"
  if [ "$im" = fcitx ]; then
    fcitx5-remote -s keyboard-us
  else
    ibus engine xkb:us::eng
  fi
}

clipboard() {
  focus_field
  type_text "clip-from-qt"
  key ctrl+a ctrl+c
  check "text copied in the view's field is on the X clipboard" bash -c "[ \"\$(timeout 5 xclip -o -selection clipboard)\" = clip-from-qt ]"
  printf 'clip-from-x' | xclip -selection clipboard
  focus_field
  key ctrl+v
  check "text on the X clipboard pastes into the view's field" state_shows 'field="clip-from-x"'
}

hostile_rows() {
  ss -ltn | grep ':8765 ' > "$UI_OUT/listener-socket.txt"
  click "$field_x" "$(row_y 0)"
  for _ in $(seq 14); do
    timeout 10 xdotool key Down
    sleep 0.3
  done
  sleep 3
  shot hostile-rows
  check "a listener runs on the hostile row's address" grep -q ':8765 ' "$UI_OUT/listener-socket.txt"
  check "no connection reached the listener of the hostile row's URLs" bash -c "[ ! -s '$UI_OUT/listener.log' ]"
  check "the view refused the hostile http URL" grep -aq "sxqt: url refused: http://127.0.0.1:8765/avatar.png" "$app_log"
  check "the view refused the file URL with a host" grep -aq "sxqt: url refused: file://127.0.0.1/share/avatar.png" "$app_log"
  check "the view refused the hostless file URL of a UNC path" grep -aqE 'sxqt: url refused: file:.*127\.0\.0\.1/share/x\.png' "$app_log"
  check "the hostile name is drawn as literal text" ocr_has "Mallory <img"
  for _ in $(seq 14); do timeout 10 xdotool key Up; done
  sleep 1
}

overlay() {
  local name=$1 open_x=$2 open_y=$3 shown_text=$4 close_x=$5 close_y=$6 before after canvas
  timeout 10 xdotool mousemove "$field_x" "$(row_y 2)" click --repeat 3 --delay 120 5
  sleep 2
  before=$(state_value contentY)
  canvas=$(canvas_rect)
  click "$open_x" "$open_y"
  check "$name: shows \"$shown_text\"" wait_text "$shown_text" 10
  check "$name: the view's window is removed while it covers the column" view_removed
  [ "$name" = "user picker" ] && check "$name: the column shows the view's last frame above the picker" last_frame_top "$canvas"
  shot "overlay-$name"
  click "$close_x" "$close_y"
  check "$name: the view's window is back after it closes" view_shown
  sleep 2
  after=$(state_value contentY)
  shot "overlay-$name-closed"
  check "$name: the view keeps its scroll position ($before)" awk -v a="${before:-x}" -v b="${after:-y}" 'BEGIN { exit !(a > 0 && a - b < 1 && b - a < 1) }'
  check "$name: the view's geometry equals the canvas's after it closes" geometry_equals_canvas
  timeout 10 xdotool mousemove "$field_x" "$(row_y 2)" click --repeat 3 --delay 120 4
  sleep 1
}

overlays() {
  overlay "user picker" "$profile_x" "$toolbar_y" "Settings" "$center_x" "$center_y"
  overlay "new chat" "$new_chat_x" "$toolbar_y" "Create group" "$profile_x" "$toolbar_y"
}

dialog_keeps_focus() {
  click "$field_x" "$qt_field_y"
  key ctrl+a BackSpace
  type_text "a"
  second_launch "simplexchat:/qt-host/test"
  check "dialog: the alert of a link opened from another launch shows" wait_text "Update the app to open this link" 20
  check "dialog: the view's window is removed while the alert covers the column" view_removed
  shot overlay-dialog
  click $((canvas_x + canvas_w + 50 * scale)) $((canvas_y + 50 * scale))
  check "dialog: the view's window is back after the alert closes" view_shown
  sleep 1
  type_text "b"
  check "dialog: the view, focused before the alert, takes the keys after it closes" state_shows 'field="ab"'
  check "dialog: the view's geometry equals the canvas's after the alert closes" geometry_equals_canvas
}

image_sent() {
  local x y w h
  for _ in $(seq 40); do
    read -r x y w h < <(colour_rect '#00ff00')
    if [ "${w:-0}" -ge 100 ] && [ "${h:-0}" -ge 100 ]; then
      image_x=$((x + w / 2))
      image_y=$((y + h / 2))
      return 0
    fi
    sleep 0.5
  done
  return 1
}

image_over_column() {
  local x w
  for _ in $(seq 20); do
    read -r x _ w _ < <(colour_rect '#00ff00')
    [ "${w:-0}" -ge 100 ] && [ "$x" -lt $((canvas_x + canvas_w)) ] && return 0
    sleep 0.5
  done
  return 1
}

group_with_image() {
  convert -size 480x240 xc:'#00ff00' "$state/image.png"
  click "$new_chat_x" "$toolbar_y"
  wait_text "Create group" 10
  click $((canvas_x + 111 * scale)) $((qt_bottom - 215 * scale))
  wait_text "Enter group name" 10
  click "$field_x" $((canvas_y + 300 * scale))
  type_text overlays
  click $((canvas_x + 111 * scale)) $((canvas_y + 361 * scale))
  check "group: the view's window is back after a group is created" view_shown
  click "$compose_x" "$toolbar_y"
  key Escape
  printf '%s' "$state/image.png" | xclip -selection clipboard
  click "$center_x" $((toolbar_y - 57 * scale))
  key ctrl+v
  sleep 2
  key Return
  check "group: an image sent in the group is drawn in its chat" image_sent
  shot group-image
}

chat_overlays() {
  local canvas
  group_with_image
  [ -n "${image_x:-}" ] || return
  canvas=$(canvas_rect)
  click "$image_x" "$image_y" 3
  check "menu: the image's menu shows \"Reply\"" wait_text "Reply" 10
  check "menu: the view's window is removed while the menu is shown" view_removed
  check "menu: the column shows the view's last frame" last_frame_top "$canvas"
  shot overlay-menu
  key Escape
  check "menu: the view's window is back after the menu closes" view_shown
  sleep 2
  check "menu: the view's geometry equals the canvas's after the menu closes" geometry_equals_canvas
  click "$image_x" "$image_y"
  check "full-screen view: the image is drawn over the chat list column" image_over_column
  check "full-screen view: the view's window is removed while it is shown" view_removed
  shot overlay-full-screen
  key Escape
  check "full-screen view: the view's window is back after it closes" view_shown
  sleep 2
  check "full-screen view: the view's geometry equals the canvas's after it closes" geometry_equals_canvas
}

resize_and_move() {
  timeout 20 xdotool windowsize "$win" 1100 700
  sleep 3
  layout
  shot resized
  check "after a resize, the view's geometry equals the canvas's" geometry_equals_canvas
  timeout 20 xdotool windowmove "$win" 200 120
  sleep 3
  layout
  shot moved
  check "after a move, the view's geometry equals the canvas's" geometry_equals_canvas
  timeout 20 xdotool windowsize "$win" 1366 768
  timeout 20 xdotool windowmove "$win" 0 0
  sleep 3
  layout
}

minimise_restore() {
  timeout 10 xdotool windowminimize "$win"
  sleep 2
  timeout 10 xdotool windowactivate "$win"
  sleep 3
  layout
  shot restored
  check "the view is drawn after the window is minimised and restored" geometry_equals_canvas
}

exit_app() {
  local status
  timeout 10 xdotool windowactivate "$win"
  key alt+F4
  for _ in $(seq 40); do
    alive "$app_pid" || break
    sleep 0.5
  done
  if alive "$app_pid"; then
    check "the app exits within 20 s of closing its window" false
    stop_app
    return
  fi
  wait "$app_pid"
  status=$?
  rm -f "$state/app.pid"
  check "the app exits with status 0 after closing its window" [ "$status" -eq 0 ]
}

restart() {
  start_app || return 1
  check "the view starts and shows inside the app window" view_started
  sleep 3
  layout
}

start_display
start_services

case "$mode" in
  xvfb)
    nc -lk 127.0.0.1 8765 > "$UI_OUT/listener.log" 2>&1 &
    pids+=($!)
    python3 "$here/create-profile.py" "$app_dir/lib/app/resources" "$state/data/simplex" "$state/config/simplex" \
      | tee "$UI_OUT/create-profile.log"
    start_app
    show
    accessibility
    focus_and_typing
    wheel
    input_method
    clipboard
    hostile_rows
    overlays
    dialog_keeps_focus
    chat_overlays
    resize_and_move
    minimise_restore
    exit_app
    ;;
  fcitx)
    restart
    shot view-shown
    input_method
    stop_app
    ;;
  default-renderer)
    restart
    shot view-shown
    check "with Qt's default renderer, the view's geometry equals the canvas's" geometry_equals_canvas
    overlay "user picker" "$profile_x" "$toolbar_y" "Settings" "$center_x" "$center_y"
    stop_app
    ;;
  hidpi)
    restart
    shot view-shown
    check "Qt runs at device pixel ratio 2 beside Compose at scale 2" state_shows "dpr=2"
    check "at scale 2, the view's geometry equals the canvas's" geometry_equals_canvas
    click "$compose_x" "$toolbar_y"
    key Tab
    check "at scale 2, Tab reaches the view's list" state_shows "focusItem=row:Alice Wong"
    stop_app
    ;;
  zoom)
    sed -i '/^DensityScale=/d' "$state/config/simplex/settings.properties"
    echo DensityScale=1.5 >> "$state/config/simplex/settings.properties"
    restart
    shot view-shown-zoom
    check "the view gets the app's zoom 1.5" state_shows "zoom=1.5"
    check "at zoom 1.5, the canvas is as wide as the chat list column, 1.5 x 388 px" [ "$canvas_w" -eq 582 ]
    check "at zoom 1.5, the view's geometry equals the canvas's" geometry_equals_canvas
    stop_app
    sed -i '/^DensityScale=/d' "$state/config/simplex/settings.properties"
    ;;
  xwayland)
    restart
    shot view-shown
    check "under XWayland, the view's geometry equals the canvas's" geometry_equals_canvas
    click "$compose_x" "$toolbar_y"
    key Tab
    check "under XWayland, Tab from Compose reaches the view's list" state_shows "focusItem=row:Alice Wong"
    key Tab
    type_text "wayland"
    check "under XWayland, typing reaches the view's field" state_shows 'field="wayland"'
    key Tab
    check "under XWayland, Tab leaves the view" state_shows "focusWindow=none"
    input_method
    stop_app
    ;;
  old-x11)
    restart
    log "libX11 mapped by the app: $(grep -oE '/[^ ]*libX11[^ ]*' "/proc/$app_pid/maps" | sort -u | tr '\n' ' ')"
    check "the app runs with libX11 $(cat "$state/old-x11/version") of Ubuntu 22.04" grep -q "$state/old-x11/libX11.so.6" "/proc/$app_pid/maps"
    click "$field_x" "$qt_field_y"
    type_text "old"
    check "with libX11 of Ubuntu 22.04, typing reaches the view's field" state_shows 'field="old"'
    sleep 20
    check "with libX11 of Ubuntu 22.04, the app runs 20 s after typing" alive "$app_pid"
    stop_app
    ;;
  no-xcb-cursor)
    start_app
    sleep 10
    shot without-qt
    check "without libxcb-cursor0, the app's log names the missing libxcb-cursor.so.0" grep -aq 'sxqt: libxcb-cursor.so.0: cannot open shared object file' "$app_log"
    check "without libxcb-cursor0, the app shows no view window" view_removed
    check "without libxcb-cursor0, the app runs 10 s after its window shows" alive "$app_pid"
    stop_app
    ;;
  renderer-failure)
    start_app
    sleep 10
    shot without-view
    check "when Qt Quick cannot create its renderer, the app's log names the failure" grep -aq 'sxqt: Failed to initialize graphics backend' "$app_log"
    check "when Qt Quick cannot create its renderer, the app shows no view window" view_removed
    check "when Qt Quick cannot create its renderer, the app runs 10 s after its window shows" alive "$app_pid"
    stop_app
    ;;
esac
