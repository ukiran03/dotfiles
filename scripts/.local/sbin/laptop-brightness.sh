#!/usr/bin/env bash

up_icon="display-brightness-symbolic"
down_icon="display-brightness-symbolic"
reset_icon="display-brightness-symbolic"

DEFAULT_BRIGHTNESS="45%"
PIPE_PATH="$HOME/.config/xmobar/fifo/brightness-fifo"
LOCK_FILE="${XDG_RUNTIME_DIR:-/tmp}/brightness-fifo.lock"

_check() {
	if ! command -v "$1" >/dev/null 2>&1; then
		echo "Error: $1 is not installed." >&2
		exit 1
	fi
}

_check "brightnessctl"
_check "dunstify"

mkdir -p "$(dirname "$PIPE_PATH")"
if [[ ! -p "$PIPE_PATH" ]]; then
	rm -rf "$PIPE_PATH"
	mkfifo "$PIPE_PATH"
fi

get_brightness() {
	brightnessctl -m | awk -F, '{gsub(/%/, "", $4); print $4}'
}

write_to_pipe() {
	(
		flock -n 9 || exit 0
		printf "%s\n" "$1" > "$PIPE_PATH"
	) 9>"$LOCK_FILE" &
	disown "$!" 2>/dev/null
}

send_notification() {
	local val="$1"
	local icon="$2"
	local msg="$3"
	dunstify -a "system" -u low -r 4434 -h int:value:"$val" \
		-i "$icon" "Brightness: ${val}%" "$msg" -t 2000
}

case "${1:-}" in
up)
	brightnessctl set +5% >/dev/null
	send_notification "$(get_brightness)" "$up_icon" "Increasing"
	;;
down)
	brightnessctl set 5%- >/dev/null
	send_notification "$(get_brightness)" "$down_icon" "Decreasing"
	;;
reset)
	brightnessctl set "$DEFAULT_BRIGHTNESS" >/dev/null
	send_notification "$(get_brightness)" "$reset_icon" "Restored to Default"
	;;
status)
	printf "%s%%\n" "$(get_brightness)"
	exit 0
	;;
*)
	echo "Usage: $0 {up|down|reset|status}" >&2
	exit 1
	;;
esac

write_to_pipe "$(get_brightness)%"
