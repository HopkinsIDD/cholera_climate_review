#!/bin/bash
# Watch one batch and speak only when it finishes or fails. Reads only: it calls
# Analysis/bash/run_status.sh (sacct over ssh) every <minutes>, never submits.
#
# Usage (leave it running in the background on this machine):
#   nohup Analysis/bash/watch_run.sh <batch> [minutes] >/dev/null 2>&1 &
#
# minutes: poll interval, at least 15 (default 15).
# On DONE, FAILED or "no job found" it appends one line to
# ~/.local/state/run_watch.log (shared by every repo, outside git),
# sends a desktop notification (notify-send) and exits. A failure stops the
# watch even if other tasks still run. ssh errors are logged and retried.
# Stop it early with: pkill -f "watch_run.sh <batch>"

set -uo pipefail
DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$DIR/../.." && pwd)"
BATCH="${1:?Usage: $0 <batch> [minutes]}"
[[ "$BATCH" =~ ^[A-Za-z0-9_.-]{1,80}$ ]] || { echo "watch_run: bad batch name" >&2; exit 2; }
MIN="${2:-15}"
# Checked before any arithmetic: bash evaluates a[$(cmd)] inside (( )).
[[ "$MIN" =~ ^[0-9]{1,4}$ ]] || { echo "watch_run: minutes must be an integer" >&2; exit 2; }
(( MIN < 15 )) && MIN=15
LOG="${XDG_STATE_HOME:-$HOME/.local/state}/run_watch.log"; mkdir -p "$(dirname "$LOG")"
# The repo name, also from inside a worktree.
NAME="$(basename "$(dirname "$(git -C "$REPO" rev-parse --path-format=absolute --git-common-dir)")")"

say() {  # one line to the log, and a desktop notification
  echo "$(date '+%Y-%m-%d %H:%M') ${NAME} ${BATCH}: $1" >> "$LOG"
  notify-send -u "$2" "${NAME}: ${BATCH}" "$1" 2>/dev/null || true
}

echo "$(date '+%Y-%m-%d %H:%M') ${NAME} ${BATCH}: watching every ${MIN} min (pid $$)" >> "$LOG"
while true; do
  out=$("$DIR/run_status.sh" "$BATCH" 2>&1); rc=$?
  counts=$(echo "$out" | grep '^tasks' || true)
  case $rc in
    10) say "DONE. ${counts}" normal; exit 0 ;;
    20) say "FAILED. ${counts}. $(echo "$out" | grep '^last failure' || true)" critical; exit 1 ;;
    30) say "no job found, watch stopped" normal; exit 1 ;;
    2)  echo "$(date '+%Y-%m-%d %H:%M') ${NAME} ${BATCH}: status check failed, retrying" >> "$LOG" ;;
  esac
  sleep $((MIN * 60))
done
