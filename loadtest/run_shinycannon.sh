#!/usr/bin/env bash
# Replay the recorded session with many simulated users (shinycannon), while
# monitor.R logs memory and CPU. Run from the repo root in Git Bash, with the
# container from start_target.sh running and a recording from record.R.
#
# shinycannon is a Java program. It runs here in a Java container on the same
# Docker network as the app, so this PC needs no Java install.
#
# Settings (environment variables, all optional):
#   WORKERS    simulated users at once (default 1)
#   MINUTES    minutes to keep all users running, each user repeating the
#              session (default 5)
#   NAME       results folder name under loadtest/results (default sc_<WORKERS>)
#   RECORDING  recording to replay (default loadtest/recordings/recording.log)
#   RSCRIPT    path to Rscript (default the newest R in C:/Program Files/R)
#
# Example:
#   WORKERS=10 MINUTES=5 NAME=S2 bash loadtest/run_shinycannon.sh

set -euo pipefail

WORKERS="${WORKERS:-1}"
MINUTES="${MINUTES:-5}"
NAME="${NAME:-sc_$WORKERS}"
RECORDING="${RECORDING:-loadtest/recordings/recording.log}"
OUT="loadtest/results/$NAME"
RSCRIPT="${RSCRIPT:-$(ls -d "/c/Program Files/R/R-"*/bin/Rscript.exe | sort -V | tail -1)}"

[ -f loadtest/tools/shinycannon.jar ] || { echo "Missing loadtest/tools/shinycannon.jar (see loadtest/README.md)"; exit 1; }
[ -f "$RECORDING" ] || { echo "Missing $RECORDING. Run: Rscript loadtest/record.R"; exit 1; }

mkdir -p "$OUT"
rm -f "$OUT/STOP"

# start the monitor in the background, and stop it however this script ends
"$RSCRIPT" loadtest/monitor.R "$OUT" &
MON=$!
trap 'touch "$OUT/STOP"; wait $MON 2>/dev/null || true' EXIT

echo "Replaying $RECORDING with $WORKERS users for $MINUTES minutes"

# MSYS_NO_PATHCONV stops Git Bash rewriting the container paths
MSYS_NO_PATHCONV=1 docker run --rm \
  --network masswater-lt-net \
  --memory=1g \
  -v "$(pwd -W)/loadtest:/lt" -w /lt \
  eclipse-temurin:17-jre \
  java -Xmx768m -jar tools/shinycannon.jar \
    "${RECORDING#loadtest/}" http://masswater-lt:3838 \
    --workers "$WORKERS" \
    --loaded-duration-minutes "$MINUTES" \
    --output-dir "results/$NAME/shinycannon" \
    --overwrite-output 2>&1 | tee "$OUT/shinycannon_console.log"

echo "Done. Results in $OUT"
