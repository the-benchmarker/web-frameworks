#!/bin/sh
set -eu

WORKERS="${WORKERS:-$(nproc)}"
if [ -z "$WORKERS" ] || [ "$WORKERS" -lt 1 ]; then
  WORKERS=1
fi

PIDS=""
cleanup() {
  trap - TERM INT
  for pid in $PIDS; do
    kill -TERM "$pid" 2>/dev/null || true
  done
  wait 2>/dev/null || true
  exit 0
}
trap cleanup TERM INT

i=0
while [ "$i" -lt "$WORKERS" ]; do
  /opt/web/server >/dev/null 2>&1 &
  PIDS="$PIDS $!"
  i=$((i + 1))
done

wait
