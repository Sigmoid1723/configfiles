#!/bin/bash

choice=$(printf "Shutdown\nReboot\nLock\nLogout" | dmenu \
    -i \
    -p "Power" \
    -nb "#2C001E" \
    -nf "#d0d0d0" \
    -sb "#d97706" \
    -sf "#ffffff")
    # -nb "#1f1f1f" \
    # -nf "#cfcfcf" \
    # -sb "#ff8800" \
    # -sf "#000000")

case "$choice" in
    "Shutdown")
        systemctl poweroff
        ;;
    "Reboot")
        systemctl reboot
        ;;
    "Lock")
        ~/.config/i3/i3lockscript.sh
        ;;
    "Logout")
        i3-msg exit
        ;;
esac
