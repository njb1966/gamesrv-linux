#!/bin/bash
#
# Build a FreeDOS boot floppy image for GameSrv QEMU door runner.
#
# Prerequisites: mtools, wget/curl, unzip
#
# This script:
#   1. Downloads FreeDOS 1.3 Floppy Edition
#   2. Extracts the boot floppy image
#   3. Strips unnecessary files
#   4. Adds custom CONFIG.SYS and AUTOEXEC.BAT
#   5. Adds BNU FOSSIL driver (if provided)
#   6. Produces: freedos-boot.img (1.44MB bootable floppy)
#
# Usage: ./build-boot-image.sh
#

set -e

SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
WORK_DIR="$SCRIPT_DIR/build-tmp"
OUTPUT="$SCRIPT_DIR/freedos-boot.img"

FREEDOS_URL="https://www.ibiblio.org/pub/micro/pc-stuff/freedos/files/distributions/1.3/official/FD13-FloppyEdition.zip"

echo "=== GameSrv FreeDOS Boot Image Builder ==="
echo ""

# Clean up any previous build
rm -rf "$WORK_DIR"
mkdir -p "$WORK_DIR"

# Step 1: Download FreeDOS Floppy Edition
echo "[1/5] Downloading FreeDOS 1.3 Floppy Edition..."
if [ -f "$SCRIPT_DIR/FD13-FloppyEdition.zip" ]; then
    echo "  Already downloaded, using cached copy."
    cp "$SCRIPT_DIR/FD13-FloppyEdition.zip" "$WORK_DIR/"
else
    wget -q --show-progress -O "$WORK_DIR/FD13-FloppyEdition.zip" "$FREEDOS_URL" || {
        echo "ERROR: Failed to download FreeDOS. Please download manually from:"
        echo "  $FREEDOS_URL"
        echo "and place FD13-FloppyEdition.zip in $SCRIPT_DIR/"
        exit 1
    }
    # Cache it for future rebuilds
    cp "$WORK_DIR/FD13-FloppyEdition.zip" "$SCRIPT_DIR/"
fi

# Step 2: Extract the boot floppy
echo "[2/5] Extracting boot floppy image..."
cd "$WORK_DIR"
unzip -q FD13-FloppyEdition.zip

# Find the boot/install floppy (144m disk images)
BOOT_IMG=$(find . -name "*.img" -o -name "*.IMG" | head -1)
if [ -z "$BOOT_IMG" ]; then
    # Try looking for the specific known filename
    BOOT_IMG=$(find . -iname "*1440*.img" -o -iname "*boot*.img" -o -iname "*install*.img" | head -1)
fi

if [ -z "$BOOT_IMG" ]; then
    echo "  Available files:"
    find . -name "*.img" -o -name "*.IMG" 2>/dev/null
    echo "ERROR: Could not find a floppy image in the FreeDOS archive."
    echo "Please check the archive contents and update this script."
    exit 1
fi

echo "  Using: $BOOT_IMG"

# Step 3: Make a working copy
echo "[3/5] Preparing boot image..."
cp "$BOOT_IMG" "$WORK_DIR/freedos-boot.img"
IMG="$WORK_DIR/freedos-boot.img"

# List current contents
echo "  Current image contents:"
mdir -i "$IMG" :: 2>/dev/null || echo "  (could not list - may need different mtools syntax)"

# Remove unnecessary files to free space (keep KERNEL.SYS and COMMAND.COM)
echo "  Cleaning up unnecessary files..."
for f in INSTALL.BAT SETUP.BAT README.TXT HELP.TXT FDSETUP.* DISPLAY.* KEYB.* MODE.* NLSFUNC.* COUNTRY.* KEYBOARD.* HIMEMX.* JEMMEX.* JEMM386.*; do
    mdel -i "$IMG" "::$f" 2>/dev/null || true
done

# Also clean subdirectories if they exist
# (FreeDOS floppy editions sometimes have subdirs)
for d in PACKAGES SETUP BIN; do
    mdeltree -i "$IMG" "::$d" 2>/dev/null || true
done

# Step 4: Create custom CONFIG.SYS and AUTOEXEC.BAT
echo "[4/5] Installing GameSrv boot configuration..."

# CONFIG.SYS - minimal config for door games
cat > "$WORK_DIR/CONFIG.SYS" << 'DOSEOF'
DOS=HIGH,UMB
FILES=40
BUFFERS=20
LASTDRIVE=Z
DOSEOF

# AUTOEXEC.BAT - loads FOSSIL, then runs the door via E:\EXTERNAL.BAT
cat > "$WORK_DIR/AUTOEXEC.BAT" << 'DOSEOF'
@ECHO OFF
IF EXIST A:\BNU.COM A:\BNU.COM
IF EXIST A:\SHARE.EXE A:\SHARE.EXE
IF EXIST D:\EXTERNAL.BAT CALL D:\EXTERNAL.BAT
FDAPM POWEROFF
DOSEOF

# Copy config files to image
mcopy -o -i "$IMG" "$WORK_DIR/CONFIG.SYS" "::CONFIG.SYS"
mcopy -o -i "$IMG" "$WORK_DIR/AUTOEXEC.BAT" "::AUTOEXEC.BAT"

# Step 5: Add FOSSIL driver if available
echo "[5/5] Checking for FOSSIL driver..."
if [ -f "$SCRIPT_DIR/BNU.COM" ]; then
    echo "  Found BNU.COM, adding to image."
    mcopy -o -i "$IMG" "$SCRIPT_DIR/BNU.COM" "::BNU.COM"
elif [ -f "$SCRIPT_DIR/bnu.com" ]; then
    echo "  Found bnu.com, adding to image."
    mcopy -o -i "$IMG" "$SCRIPT_DIR/bnu.com" "::BNU.COM"
else
    echo "  WARNING: BNU.COM (FOSSIL driver) not found."
    echo "  Door games that use FOSSIL will not work without it."
    echo "  Place BNU.COM in $SCRIPT_DIR/ and re-run this script."
fi

# Add SHARE.EXE if available
if [ -f "$SCRIPT_DIR/SHARE.EXE" ]; then
    mcopy -o -i "$IMG" "$SCRIPT_DIR/SHARE.EXE" "::SHARE.EXE"
elif [ -f "$SCRIPT_DIR/share.exe" ]; then
    mcopy -o -i "$IMG" "$SCRIPT_DIR/share.exe" "::SHARE.EXE"
else
    echo "  Note: SHARE.EXE not found (optional, needed for multi-node games)."
fi

# Copy final image to output
cp "$IMG" "$OUTPUT"

# Clean up
rm -rf "$WORK_DIR"

echo ""
echo "=== Done! ==="
echo "Boot image: $OUTPUT"
echo ""
echo "Image contents:"
mdir -i "$OUTPUT" ::
echo ""
echo "Next steps:"
echo "  1. If not already done, place BNU.COM in $SCRIPT_DIR/ and re-run"
echo "  2. Create a door game FAT image (see build-door-image.sh)"
echo "  3. Configure a door INI in doors/ directory"
echo "  4. Start GameSrv and test!"
