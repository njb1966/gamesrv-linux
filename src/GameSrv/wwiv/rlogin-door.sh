#!/bin/bash
# rlogin-door.sh - Connects WWIV to GameSrv via RLogin protocol
# Usage: rlogin-door.sh <host> <port> <username> <doorname>
#
# WWIV chain config:
#   Filename: bash -c "/path/to/rlogin-door.sh 157.230.152.152 5513 %N DOORNAME"
#   Exec Mode: STDIO

HOST="$1"
PORT="$2"
USERNAME="$3"
DOORNAME="$4"

if [ -z "$HOST" ] || [ -z "$PORT" ] || [ -z "$USERNAME" ] || [ -z "$DOORNAME" ]; then
    echo "Usage: rlogin-door.sh <host> <port> <username> <doorname>"
    exit 1
fi

# Build RLogin header: \0<client-user>\0<server-user>\0<term-type/speed>\0
# client-user = password (GameSrv doesn't validate, so we send the username)
# server-user = username
# term-type = xtrn=DOORNAME/38400
HEADER="\x00${USERNAME}\x00${USERNAME}\x00xtrn=${DOORNAME}/38400\x00"

# Use exec to replace shell with ncat, sending header then bridging stdio
exec ncat "$HOST" "$PORT" -e "/bin/bash -c 'printf \"${HEADER}\"; cat'" 2>/dev/null
