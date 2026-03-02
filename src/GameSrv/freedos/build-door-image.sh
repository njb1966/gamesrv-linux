#!/bin/bash
#
# Build a FAT16 hard disk image from a directory of DOS door game files.
#
# Usage: ./build-door-image.sh <game-directory> <output.img> [size_mb]
#
# Example:
#   ./build-door-image.sh /home/nick/lord lord.img 32
#
# The resulting .img can be referenced in the door's INI file:
#   [DOOR]
#   GameImagePath=doors/lord/lord.img
#

set -e

if [ $# -lt 2 ]; then
    echo "Usage: $0 <game-directory> <output.img> [size_mb]"
    echo ""
    echo "  game-directory  Directory containing the DOS door game files"
    echo "  output.img      Output FAT16 image file"
    echo "  size_mb          Image size in MB (default: 32)"
    exit 1
fi

GAME_DIR="$1"
OUTPUT="$2"
SIZE_MB="${3:-32}"

if [ ! -d "$GAME_DIR" ]; then
    echo "ERROR: Directory not found: $GAME_DIR"
    exit 1
fi

SIZE_KB=$((SIZE_MB * 1024))

echo "=== Building Door Game Image ==="
echo "  Source: $GAME_DIR"
echo "  Output: $OUTPUT"
echo "  Size:   ${SIZE_MB}MB"
echo ""

# Create blank image
dd if=/dev/zero of="$OUTPUT" bs=1024 count=$SIZE_KB 2>/dev/null

# Format as FAT16 (superfloppy - no partition table)
mformat -i "$OUTPUT" -F -h 64 -s 32 -T $((SIZE_KB * 2)) ::

# Copy all files from the game directory
echo "Copying files..."
find "$GAME_DIR" -maxdepth 1 -type f | while read -r file; do
    fname=$(basename "$file")
    echo "  $fname"
    mcopy -i "$OUTPUT" "$file" "::$fname" 2>/dev/null || echo "  WARNING: Failed to copy $fname"
done

# Copy subdirectories (one level deep)
find "$GAME_DIR" -maxdepth 1 -mindepth 1 -type d | while read -r dir; do
    dname=$(basename "$dir")
    echo "  /$dname/"
    mmd -i "$OUTPUT" "::$dname" 2>/dev/null || true
    find "$dir" -maxdepth 1 -type f | while read -r file; do
        fname=$(basename "$file")
        mcopy -i "$OUTPUT" "$file" "::$dname/$fname" 2>/dev/null || echo "  WARNING: Failed to copy $dname/$fname"
    done
done

echo ""
echo "Done! Image: $OUTPUT"
echo ""
echo "Contents:"
mdir -i "$OUTPUT" ::
echo ""
echo "Add to your door INI file:"
echo "  [DOOR]"
echo "  Name=<game name>"
echo "  Command=<game executable>"
echo "  Parameters=*DOORSYS"
echo "  Platform=DOS"
echo "  GameImagePath=$OUTPUT"
