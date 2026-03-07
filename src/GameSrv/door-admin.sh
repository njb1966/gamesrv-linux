#!/bin/bash
#
# Door Game Admin Console
#
# Boots a QEMU FreeDOS VM with the specified door game image mounted on C:
# Gives you a full DOS prompt for running sysop tools, config, reset, etc.
#
# Usage: ./door-admin.sh <door-name>
#
# Examples:
#   ./door-admin.sh sre      # Run SRE SYSOP, SRE RESET, etc.
#   ./door-admin.sh bre      # Run BRE config tools
#   ./door-admin.sh lord     # Run LORDCFG.EXE
#   ./door-admin.sh tw2002   # Configure Trade Wars
#   ./door-admin.sh planets  # Configure Planets: TEOS
#
# To quit the VM: Ctrl+A then X
#

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
FREEDOS_IMG="$SCRIPT_DIR/freedos/freedos-boot.img"
DOORS_DIR="$SCRIPT_DIR/doors"

# --- Help ---
if [ $# -lt 1 ] || [ "$1" = "-h" ] || [ "$1" = "--help" ]; then
    echo "Door Game Admin Console"
    echo ""
    echo "Usage: $0 <door-name>"
    echo ""
    echo "Available doors:"
    for ini in "$DOORS_DIR"/*.ini; do
        [ -f "$ini" ] || continue
        name=$(basename "$ini" .ini)
        # Skip internal/sample files
        [[ "$name" == _* ]] && continue
        img=$(grep -i "^GameImagePath" "$ini" 2>/dev/null | cut -d= -f2 | xargs)
        if [ -n "$img" ] && [ -f "$SCRIPT_DIR/$img" ]; then
            display=$(grep -i "^Name" "$ini" 2>/dev/null | cut -d= -f2 | xargs)
            printf "  %-12s %s\n" "$name" "$display"
        fi
    done
    echo ""
    echo "To quit the VM: Ctrl+A then X"
    exit 0
fi

DOOR_NAME="$1"
DOOR_INI="$DOORS_DIR/$DOOR_NAME.ini"

# --- Validate ---
if [ ! -f "$FREEDOS_IMG" ]; then
    echo "ERROR: FreeDOS boot image not found: $FREEDOS_IMG"
    exit 1
fi

if [ ! -f "$DOOR_INI" ]; then
    echo "ERROR: No door config found: $DOOR_INI"
    echo "Run '$0 --help' to see available doors."
    exit 1
fi

# Resolve game image path from ini
IMG_REL=$(grep -i "^GameImagePath" "$DOOR_INI" | cut -d= -f2 | xargs)
if [ -z "$IMG_REL" ]; then
    echo "ERROR: No GameImagePath in $DOOR_INI"
    exit 1
fi
GAME_IMG="$SCRIPT_DIR/$IMG_REL"

if [ ! -f "$GAME_IMG" ]; then
    echo "ERROR: Game image not found: $GAME_IMG"
    exit 1
fi

# Check if a QEMU instance is already using this image (player in-game)
if pgrep -f "$GAME_IMG" > /dev/null 2>&1; then
    echo "WARNING: A QEMU process is already using this image!"
    echo "A player may be in-game. Running admin now could corrupt data."
    read -p "Continue anyway? (y/N) " confirm
    if [ "$confirm" != "y" ] && [ "$confirm" != "Y" ]; then
        echo "Aborted."
        exit 1
    fi
fi

DOOR_DISPLAY=$(grep -i "^Name" "$DOOR_INI" | cut -d= -f2 | xargs)

echo "=== Door Admin: $DOOR_DISPLAY ==="
echo ""
echo "  A: = FreeDOS boot floppy"
echo "  C: = $DOOR_NAME game files"
echo ""
echo "  Changes to C: are saved directly to the image."
echo "  To quit: Ctrl+A then X"
echo ""

qemu-system-i386 \
    -machine pc \
    -m 16 \
    -boot a \
    -drive "file=$FREEDOS_IMG,format=raw,if=floppy,index=0,snapshot=on" \
    -drive "file=$GAME_IMG,format=raw,if=ide,index=0,file.locking=off" \
    -display curses \
    -monitor none \
    -no-reboot
