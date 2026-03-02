#!/bin/bash
#
# Test LORD with both curses display AND serial output to a file.
# This helps debug whether LORD sends output to VGA, serial, or neither.
#
# Creates a node image with DOOR.SYS and EXTERNAL.BAT, boots QEMU with
# both curses display and serial port logging.
#

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
BASE_DIR="$(dirname "$SCRIPT_DIR")"
FREEDOS_IMG="$SCRIPT_DIR/freedos-boot.img"
GAME_IMG="$BASE_DIR/doors/lord/lord.img"
NODE_DIR="$BASE_DIR/node_test"
NODE_IMG="$NODE_DIR/node.img"
SERIAL_LOG="$NODE_DIR/serial.log"

mkdir -p "$NODE_DIR"

# Create a minimal DOOR.SYS
cat > "$NODE_DIR/door.sys" << 'EOF'
COM1:
57600
8
1
57600
Y
Y
Y
Y
Test User
City, State
555-555-5555
555-555-5555
PASSWORD
10
1
00/00/00
3600
60
GR
24
N


00/00/00
0
Z
0
0
0
0
00/00/00
C:\
C:\
New Sysop
Test User
00:00
Y
Y
Y
7
0
00/00/00
00:00
00:00
0
0
0
0
No Comment
0
0
EOF

# Create EXTERNAL.BAT
cat > "$NODE_DIR/external.bat" << 'EOF'
@echo off
C:
CD \
COPY D:\DOOR.SYS C:\ >NUL
CALL START.BAT 1
EOF

# Build node image
rm -f "$NODE_IMG"
dd if=/dev/zero of="$NODE_IMG" bs=1024 count=1440 2>/dev/null
mformat -i "$NODE_IMG" -f 1440 ::
mcopy -o -i "$NODE_IMG" "$NODE_DIR/door.sys" "::DOOR.SYS"
mcopy -o -i "$NODE_IMG" "$NODE_DIR/external.bat" "::EXTERNAL.BAT"

echo "=== Test LORD with curses + serial ==="
echo "  Serial output will be logged to: $SERIAL_LOG"
echo "  Watch it in another terminal with: tail -f $SERIAL_LOG"
echo ""
echo "  VGA display shown in curses mode."
echo "  Press Ctrl+A then X to quit QEMU."
echo ""

# Launch QEMU with curses display AND serial to file
qemu-system-i386 \
    -machine pc \
    -m 16 \
    -boot a \
    -fda "$FREEDOS_IMG" \
    -drive "file=$GAME_IMG,format=raw,if=ide,index=0,snapshot=on" \
    -drive "file=$NODE_IMG,format=raw,if=ide,index=1" \
    -display curses \
    -serial file:"$SERIAL_LOG" \
    -monitor none \
    -no-reboot
