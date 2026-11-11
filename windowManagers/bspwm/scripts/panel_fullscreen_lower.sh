#!/bin/bash
# Subscribes to fullscreen state changes and raises/lowers the desktop panel

bspc subscribe node_state | while read -r _ _ _ _ state status; do
    if [ "$state" = "fullscreen" ]; then
        if [ "$status" = "on" ]; then
            # Lower the panel behind the fullscreen window
            xdo lower -N plasmashell 2>/dev/null || true
            xdo lower -N xfce4-panel 2>/dev/null || true
        else
            # Raise the panel back to its normal layer
            xdo raise -N plasmashell 2>/dev/null || true
            xdo raise -N xfce4-panel 2>/dev/null || true
        fi
    fi
done
