#!/usr/bin/env bash
# Start the dashboard image as a load-test target, capped to the production
# server's memory and CPUs. Run from the repo root in Git Bash.
#
# Settings (environment variables, all optional):
#   IMAGE        image to test (default fawda123/masswater-dash:latest)
#   MEMORY       memory cap, matching the production server (default 1900m)
#   CPUS         CPU cap, matching `nproc` on the production server (default 1)
#   QC_WORKERS   background QC report workers (default 1, the app default)
#   PORT         host port for the app (default 3839)
#
# Shiny Server normally deletes an R process's log when the process exits,
# which hides why it crashed. The test container keeps those logs, using a
# copy of docker/shiny-server.conf with preserve_logs turned on.

set -euo pipefail

IMAGE="${IMAGE:-fawda123/masswater-dash:latest}"
MEMORY="${MEMORY:-1900m}"
CPUS="${CPUS:-1}"
QC_WORKERS="${QC_WORKERS:-1}"
PORT="${PORT:-3839}"
NAME=masswater-lt
NETWORK=masswater-lt-net

# private network so shinycannon (in its own container) can reach the app
docker network inspect "$NETWORK" >/dev/null 2>&1 || docker network create "$NETWORK" >/dev/null

# replace any earlier test container
docker rm -f "$NAME" >/dev/null 2>&1 || true

# keep R process logs after a crash
mkdir -p loadtest/results
{ echo "preserve_logs true;"; cat docker/shiny-server.conf; } > loadtest/results/shiny-server.conf

# MSYS_NO_PATHCONV stops Git Bash rewriting the container path
MSYS_NO_PATHCONV=1 docker run -d --name "$NAME" --network "$NETWORK" \
  -v "$(pwd -W)/loadtest/results/shiny-server.conf:/etc/shiny-server/shiny-server.conf:ro" \
  -p "$PORT":3838 \
  --memory="$MEMORY" --memory-swap="$MEMORY" --cpus="$CPUS" \
  -e MASSWATER_QC_WORKERS="$QC_WORKERS" \
  "$IMAGE" >/dev/null

echo "Started $NAME from $IMAGE (memory $MEMORY, cpus $CPUS, QC workers $QC_WORKERS)"
echo -n "Waiting for the app at http://localhost:$PORT "
for i in $(seq 1 60); do
  if curl -s -o /dev/null -w '%{http_code}' "http://localhost:$PORT/" | grep -q 200; then
    echo " ready"
    exit 0
  fi
  echo -n "."
  sleep 2
done
echo " not responding after 2 minutes, check: docker logs $NAME"
exit 1
