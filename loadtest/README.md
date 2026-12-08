# Load testing the dashboard

These scripts simulate a workshop with many people using the dashboard at
once. They run against a local copy of the production Docker image, capped to
the production server's memory and CPUs. Never point them at masswater.app.

Two tools cover different needs.

| | shinycannon | Browser swarm |
|---|---|---|
| Simulates | Many users replaying one recorded session | A few users driving real headless browsers |
| File uploads | Not supported, so the recording uses test mode | Real uploads of MassWateR's example files |
| Users on a 16 GB PC | 25 or more | 2 to 5, depending on free memory |
| Best for | Tab and plot lag and QC report queueing at workshop size | Concurrent uploads and end-to-end step timings |

## Files

| File | Purpose |
|---|---|
| `start_target.sh` | Starts the test container `masswater-lt` on port 3839, with capped memory and CPUs |
| `monitor.R` | Logs container memory and CPU, this PC's free memory and CPU, and Docker events |
| `swarm.R` | Runs simulated users in headless Edge, with one CSV of step timings per user |
| `record.R` | Records one test-mode session for shinycannon |
| `run_shinycannon.sh` | Replays the recording with many users, with the monitor running alongside |
| `summarize.R` | Summarizes every run and checks it against the pass criteria |

Outputs go to `loadtest/results/` and `loadtest/recordings/`. Both folders
and `loadtest/tools/` are ignored by git.

## Setup (once)

Run everything from the repo root in **Git Bash**. The shell scripts and the
commands below use bash syntax, which Command Prompt and PowerShell garble.
`R` is not on the PATH, so define a shortcut first:

```bash
alias Rscript="'$(ls -d "/c/Program Files/R/R-"*/bin/Rscript.exe | sort -V | tail -1)'"
```

You need:

- Docker Desktop, with the image `fawda123/masswater-dash:latest` already
  built (see `docker/DEPLOY.md`).
- These R packages: `shinyloadtest`, `chromote`, `callr`, `processx`, `ps`
  and MassWateR (for its example files).
- Microsoft Edge, which the swarm drives headless. Pass `--browser` to use
  another Chromium browser.
- The shinycannon jar. Java does not need to be installed, because the jar
  runs in a Java container.

```bash
mkdir -p loadtest/tools
curl -L -o loadtest/tools/shinycannon.jar \
  https://github.com/rstudio/shinycannon/releases/download/v1.1.3/shinycannon-1.1.3-dd43f6b.jar
docker pull eclipse-temurin:17-jre
```

## Running a load test

### 1. Start the target container

```bash
bash loadtest/start_target.sh
```

The defaults match the production server: 1900 MB of memory and 1 CPU. Set
`CPUS` to the output of `nproc` on the server if it has more. Other settings:
`MEMORY`, `QC_WORKERS` (background QC report workers, default 1), `IMAGE` and
`PORT`. For example, to compare two QC workers:

```bash
QC_WORKERS=2 bash loadtest/start_target.sh
```

Restart the container between scenarios so each one starts clean.

### 2. Record a session for shinycannon (once per app version)

```bash
Rscript loadtest/record.R
```

This drives one headless browser through the recording proxy in test mode.
The steps are: change the outlier parameter, prepare the QC report, open WQX
Results, then the Visualize Season, Date, Site and Map plots, and finally
change the parameter. The recording is saved to
`loadtest/recordings/recording.log`. Re-record whenever the app's inputs or
outputs change, because the replay must match what the app sends.

### 3. Run scenarios

| ID | Command | What it shows |
|---|---|---|
| S1 | `WORKERS=1 NAME=S1_cannon bash loadtest/run_shinycannon.sh` and `Rscript loadtest/swarm.R --users 1 --window 0 --out loadtest/results/S1_swarm` | Baseline timings for one user |
| S2 | `WORKERS=10 NAME=S2 bash loadtest/run_shinycannon.sh` | Lag at a medium room size |
| S3 | `WORKERS=25 NAME=S3 bash loadtest/run_shinycannon.sh` | The upper end of a workshop |
| S4 | `Rscript loadtest/swarm.R --users 5 --data upload --flow full --window 20 --out loadtest/results/S4` | People uploading the example files at once |
| S5 | `Rscript loadtest/swarm.R --users 5 --data test --flow qc_rush --window 10 --out loadtest/results/S5` | Everyone requesting the QC report at nearly the same time |
| S6 | S3's command with `WORKERS=20 NAME=S6` and S4's command with `--monitor FALSE --out loadtest/results/S6`, started together in two terminals | A realistic mixed workshop |

shinycannon runs each user through the recording repeatedly for `MINUTES`
(default 5) once all users have started.

### 4. Summarize

```bash
Rscript loadtest/summarize.R            # every run in loadtest/results
Rscript loadtest/summarize.R loadtest/results/S4
Rscript loadtest/summarize.R --report   # also writes shinycannon_report.html
```

A run **passes** when:

- No users disconnect or time out, no shinycannon sessions fail, and the
  container is not killed or restarted.
- The 95th percentile of each tab and plot step is 3 seconds or less. The map
  steps (`viz_map` and `viz_param`) are held to 15 seconds, because the map
  takes 5 to 9 seconds even for one user.
- Every QC report is ready within 3 minutes.
- Peak container memory stays under 80% of the cap.

A run is marked **invalid** when this PC fell under 500 MB of free memory.
The load generator then competes with the app, and the timings can't be
trusted. Close other programs and try again, or use fewer swarm users. The
limits are set at the top of `summarize.R`.

## Notes and caveats

- **This PC's limits.** Each swarm user costs about 0.3 to 0.4 GB of memory
  for its browser and R process. On a PC with about 3 GB free, 5 users ran
  out of memory and 2 users worked. With 5 GB or more free, 5 users work.
  Lower `--users` on a smaller PC. shinycannon is much lighter, so use it
  for the large user counts. To run more browsers, run the swarm from a second
  computer with `--url http://<this-pc>:3839`.
- **Step timings.** Each swarm step runs from the action (a click, a tab
  change or an upload) until the app is idle and the expected output is
  shown. The polling adds about 0.3 to 0.5 seconds to every step.
- **Cold starts.** Shiny Server stops the app's R process a few seconds after
  the last user leaves. The next user then waits 5 to 12 seconds for a fresh
  process, which shows up in the `connect` step.
- **Recording with Shiny Server.** shinyloadtest's recording proxy garbles
  Shiny Server's gzipped scripts, so the page loads without Shiny Server's
  client and the connection fails. `record.R` avoids this by running the
  swarm with `--record TRUE`, which makes the browser ask for uncompressed
  responses.
- **Crash logs.** Shiny Server normally deletes an R process's log when the
  process exits. The test container keeps them (`preserve_logs`), and
  `monitor.R` copies any crash lines into `monitor_events.txt`. To read a
  full log, run
  `MSYS_NO_PATHCONV=1 docker exec masswater-lt sh -c 'tail -50 /var/log/shiny-server/*.log'`.
- **QC report downloads.** The replay and the swarm count a report as done
  when its download button appears. Neither downloads the file.
- **The harness detects failures.** Restarting the container during a swarm
  (`docker restart masswater-lt`) is recorded as disconnected users and a
  container kill, and the run fails.
- **Uploads under load.** A swarm upload step ends only when the app shows
  "Data loaded" for that file. Under load the browser looks idle before the
  server has read the file. A swarm that moved on at that point opened tabs
  the app had not shown yet, which no person can do, and the app's later
  hide and show of those tabs left a blank page that never drew its plot.
- **Connecting under load.** The connect step allows 180 seconds. In S6 new
  users took about 2 minutes to load the page, and a shorter limit cut their
  runs short before any other step was timed.
