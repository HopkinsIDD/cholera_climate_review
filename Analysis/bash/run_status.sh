#!/bin/bash
# Status of one batch on the cluster, in at most ten lines. Reads only: runs
# sacct and squeue (and tails a failed job's log) over ssh; never submits or
# cancels. The same script lives in uvira-modeling, cholera_climate_outbreaks_africa and
# cholera_climate_review;
# only the three settings in the "Repo settings" block differ.
#
# Usage:
#   Analysis/bash/run_status.sh <batch> [--since 30days]
#   Analysis/bash/run_status.sh            this project's pending and running jobs,
#                                          one line per job name (used by /pickup)
#
# A job belongs to <batch> when its working directory matches WORKDIR_RE and
#   - its name matches <batch> under NAME_RULE:
#       suffix: <batch> or *_<batch>   (uvira: prep_<batch>, compile_<batch>;
#               prod_run21_serobinom_N37 is a separate batch, not prod_run21)
#       token:  <batch> as a whole _-separated part of the name (cholera:
#               prod_run22_dur_..., pipe_sim_prod_run22, postprocess_cb_prod_run22_...)
#   - or its id is printed in logs/run_pipeline_<batch>_launch.log, or (when
#     FOLLOW_IDS=1) in the cluster stdout of a job already in the batch: the
#     relay chain. Ids are found with run_pipeline.sh's collect_ids pattern.
# Cancelled jobs are counted but never make the batch FAILED, since cancelling
# is done by hand. sacct omits jobs cancelled before they started unless their
# id is known, so the cancelled count can be low.
#
# Exit codes (Analysis/bash/watch_run.sh relies on them):
#   0  jobs still pending or running
#  10  done: every job finished, none failed
#  20  at least one job FAILED / TIMEOUT / OUT_OF_MEMORY / NODE_FAIL / ...
#  30  no job of this batch found in the window
#   2  usage or ssh error
#
# Environment:
#   RUN_STATUS_HOST       ssh target (default perezja@login1.yggdrasil.hpc.unige.ch)
#   RUN_STATUS_SACCT_FILE read job rows from this file instead of ssh (tests;
#                         cluster stdout is then not followed)
#   RUN_STATUS_LAUNCH_LOG launch log to seed job ids from
#                         (default logs/run_pipeline_<batch>_launch.log)

# --- Repo settings -------------------------------------------------------------
NAME_RULE=token
WORKDIR_RE='/cholera_climate_review'
FOLLOW_IDS=0
# --------------------------------------------------------------------------------

set -uo pipefail

HOST="${RUN_STATUS_HOST:-perezja@login1.yggdrasil.hpc.unige.ch}"
SINCE="30days"
BATCH=""
while [[ $# -gt 0 ]]; do
  case "$1" in
    --since) SINCE="$2"; shift 2 ;;
    -h|--help) sed -n '2,/^[^#]/p' "$0" | grep '^#' | sed 's/^# \?//'; exit 0 ;;
    *) BATCH="$1"; shift ;;
  esac
done
# Both values reach the remote command line, and the script may run outside
# the sandbox: accept only plain tokens.
if [[ ! "$SINCE" =~ ^[0-9]+(days|hours)$ ]]; then
  echo "run_status: --since must look like 30days or 12hours" >&2; exit 2
fi
if [[ -n "$BATCH" && ! "$BATCH" =~ ^[A-Za-z0-9_.-]{1,80}$ ]]; then
  echo "run_status: batch must match [A-Za-z0-9_.-]{1,80}" >&2; exit 2
fi
REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
SSH=(ssh -n -o BatchMode=yes -o ConnectTimeout=15 "$HOST")   # -n: never read our stdin
# Row: JobID|JobName|State|Elapsed|Timelimit|End|StdOut|WorkDir
FIELDS=JobID,JobName,State,Elapsed,Timelimit,End,StdOut,WorkDir
TMP=$(mktemp); trap 'rm -f "$TMP"' EXIT

# --- job rows ------------------------------------------------------------------
# Pending jobs come from squeue (one row per task); sacct's own PENDING rows are
# dropped so nothing is counted twice.
if [[ -n "${RUN_STATUS_SACCT_FILE:-}" ]]; then
  ROWS=$(cat "$RUN_STATUS_SACCT_FILE")
else
  ROWS=$("${SSH[@]}" "sacct -u \$USER -S now-${SINCE} -X -n -P -o ${FIELDS} | grep -v '|PENDING|';
          squeue -u \$USER -h -r -t PD -o '%i|%j|PENDING|0:00|%l|Unknown||%Z'") \
    || { echo "run_status: ssh/sacct to ${HOST} failed" >&2; exit 2; }
fi

# --- no batch: what is pending or running in this project, by job name ---------
if [[ -z "$BATCH" ]]; then
  printf '%s\n' "$ROWS" | awk -F'|' -v wd="$WORKDIR_RE" -v host="$HOST" '
    $8 !~ wd { next }
    { st = $3; sub(/ .*/, "", st) }
    st == "PENDING" { p[$2]++; seen[$2] = 1 }
    st == "RUNNING" { r[$2]++; seen[$2] = 1 }
    END {
      for (n in seen) { k++; line[k] = sprintf("  %-50s running %d, pending %d", n, r[n], p[n]) }
      if (!k) { printf "no job pending or running on %s\n", host; exit }
      printf "%d job name(s) pending or running on %s:\n", k, host
      for (i = 1; i <= k && i <= 8; i++) print line[i]
      if (k > 8) printf "  ... and %d more\n", k - 8
    }'
  exit 0
fi

# Same pattern as collect_ids() in analysis/bash/tools/run_pipeline.sh (cholera_climate_outbreaks_africa).
ID_RE='(Submitted batch job [0-9]+|^[A-Z_]*JOB_ID=[0-9]+|[Aa]rray job id: *[0-9]+|[Cc]ompile job id: *[0-9]+)'
ids_in() { grep -ohE "$ID_RE" "$@" 2>/dev/null | grep -oE '[0-9]+$' | sort -u | paste -sd: -; }
# A job's stdout path from sacct's StdOut pattern (%x name, %A array id, %a task, %j id).
expand_log() {  # jobid name pattern
  local A=${1%%_*} a=${1#*_} l
  [[ "$a" == "$1" ]] && a=""
  l=${3//%x/$2}; l=${l//%A/$A}; l=${l//%a/$a}; l=${l//%j/$1}; echo "$l"
}
select_rows() {  # ids (colon-joined)
  printf '%s\n' "$ROWS" | awk -F'|' -v b="$BATCH" -v ids="$1" -v rule="$NAME_RULE" -v wd="$WORKDIR_RE" '
    BEGIN { k = split(ids, a, ":"); for (i = 1; i <= k; i++) want[a[i]] = 1 }
    $8 !~ wd || seen[$1]++ { next }
    {
      n = $2; m = $1; sub(/_.*/, "", m)
      if (rule == "token") hit = index("_" n "_", "_" b "_") > 0
      else hit = (n == b || (length(n) > length(b) && substr(n, length(n) - length(b)) == "_" b))
      if (hit || (m in want)) print
    }'
}

LAUNCH_LOG="${RUN_STATUS_LAUNCH_LOG:-$REPO/logs/run_pipeline_${BATCH}_launch.log}"
IDS=$([[ -f "$LAUNCH_LOG" ]] && ids_in "$LAUNCH_LOG")
SEL=$(select_rows "$IDS")
if [[ "$FOLLOW_IDS" == 1 && -z "${RUN_STATUS_SACCT_FILE:-}" ]]; then
  # Follow the relay chain: ids printed by jobs already selected, up to 6 rounds.
  for _ in 1 2 3 4 5 6; do
    [[ -z "$SEL" ]] && break
    logs=$(printf '%s\n' "$SEL" | while IFS='|' read -r id name _ _ _ _ out _; do
             [[ -n "$out" ]] && expand_log "$id" "$name" "$out"; done | sort -u)
    [[ -z "$logs" ]] && break
    new=$("${SSH[@]}" "grep -ohE '$ID_RE' $(printf "'%s' " $logs) 2>/dev/null" \
            | grep -oE '[0-9]+$' | sort -u | paste -sd: -)
    all=$(printf '%s\n' ${IDS//:/ } ${new//:/ } | sort -u | paste -sd: -)
    [[ "$all" == "$IDS" ]] && break
    IDS=$all; SEL=$(select_rows "$IDS")
  done
fi
if [[ -n "$IDS" && -z "${RUN_STATUS_SACCT_FILE:-}" ]]; then
  # Known ids are asked for by id, which also returns jobs cancelled before start.
  ROWS+=$'\n'$("${SSH[@]}" "sacct -j ${IDS//:/,} -X -n -P -o ${FIELDS} | grep -v '|PENDING|'")
  SEL=$(select_rows "$IDS")
fi

[[ -z "$SEL" ]] && { echo "${BATCH}: no job found since now-${SINCE} on ${HOST}"; exit 30; }

# --- count tasks per state ------------------------------------------------------
# A pending array can still show as one row, 123_[4-9%2]: count its tasks from the range.
printf '%s\n' "$SEL" | awk -F'|' -v b="$BATCH" -v host="$HOST" '
  function ntasks(id,   r, parts, lh, k, i, c) {
    if (id !~ /\[/) return 1
    r = id; sub(/^[^[]*\[/, "", r); sub(/[%\]].*$/, "", r)
    c = 0; k = split(r, parts, ",")
    for (i = 1; i <= k; i++) {
      if (split(parts[i], lh, "-") == 2) c += lh[2] - lh[1] + 1; else c++
    }
    return c
  }
  function secs(t,   d, x, hms, k) {          # [D-]HH:MM:SS -> seconds
    d = 0; if (t ~ /-/) { split(t, x, "-"); d = x[1]; t = x[2] }
    k = split(t, hms, ":")
    if (k == 3) return d * 86400 + hms[1] * 3600 + hms[2] * 60 + hms[3]
    if (k == 2) return d * 86400 + hms[1] * 60 + hms[2]
    return 0
  }
  {
    st = $3; sub(/ .*/, "", st); k = ntasks($1); tot += k
    if (st == "PENDING" || st == "REQUEUED" || st == "SUSPENDED") pend += k
    else if (st == "RUNNING" || st == "CONFIGURING" || st == "COMPLETING") {
      run += k
      if (secs($4) > maxel) { maxel = secs($4); maxid = $1; maxe = $4; maxl = $5 }
    }
    else if (st == "COMPLETED") done += k
    else if (st == "CANCELLED") canc += k
    else {
      fail += k
      if ($6 > lastend) { lastend = $6; fid = $1; fst = $3; fname = $2; flog = $7 }
    }
  }
  END {
    printf "%s on %s, %s\n", b, host, strftime("%Y-%m-%d %H:%M")
    printf "tasks %d: pending %d, running %d, completed %d, failed %d, cancelled %d\n",
           tot, pend, run, done, fail, canc
    if (run) printf "longest running: %s at %s of %s (%.0f%% of walltime)\n",
                    maxid, maxe, maxl, 100 * maxel / (secs(maxl) > 0 ? secs(maxl) : 1)
    if (fail) printf "FAILFIELDS|%s|%s|%s|%s\n", fid, fst, fname, flog
    verdict = (pend + run) ? "RUNNING" : (fail ? "FAILED" : "DONE")
    if (fail && (pend + run)) verdict = "FAILED (others still running)"
    printf "verdict: %s\n", verdict
    exit (fail ? 20 : ((pend + run) ? 0 : 10))
  }' > "$TMP"
RC=$?

# --- last error line of the most recent failure (one extra ssh call) -----------
while IFS= read -r line; do
  if [[ "$line" == FAILFIELDS* ]]; then
    IFS='|' read -r _ fid fst fname flog <<< "$line"
    log=$(expand_log "$fid" "$fname" "$flog")
    echo "last failure: ${fid} ${fst}, log ${log}"
    if [[ -z "${RUN_STATUS_SACCT_FILE:-}" && -n "$log" ]]; then
      err=$("${SSH[@]}" "f='$log'; [ -f \"\$f\" ] || { echo '(log file no longer on the cluster)'; exit 0; }; e=\$(tail -n 200 \"\$f\" | grep -iE 'error|killed|oom|cancelled|time limit' | tail -n 1); [ -n \"\$e\" ] && echo \"\$e\" || tail -n 1 \"\$f\"" 2>/dev/null)
      [[ -n "$err" ]] && echo "  ${err:0:200}"
    fi
  else
    echo "$line"
  fi
done < "$TMP"
exit "$RC"
