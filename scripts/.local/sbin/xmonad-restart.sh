#!/usr/bin/env bash
set -u

# 1. Kill existing bar instances (exact process name match)
pkill -x xmobar

# 2. Restart XMonad and notify only if the command succeeds
if xmonad --restart; then
    # Refresh status indicators
    laptop-brightness.sh > /dev/null 2>&1

    # Notify on success
    dunstify -r 505 -a ignore -i '/home/ukiran/.config/xmonad/assets/xmonad-logo.svg' 'Reloaded Xmonad'
fi
