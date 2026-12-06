# Record one workshop session for shinycannon to replay.
#
# Starts shinyloadtest's recording proxy in front of the load-test container,
# then drives one headless browser through the proxy with swarm.R in test
# mode: outlier parameter change, QC report, WQX Results, and the Visualize
# Season, Date, Site and Map plots with a parameter change. shinycannon
# cannot replay file uploads, which is why the recording uses test mode.
#
# Usage (from the repo root, with the container from start_target.sh running):
#   Rscript loadtest/record.R [output_file]
#
# The default output file is loadtest/recordings/recording.log.

args <- commandArgs(TRUE)
out_file <- if (length(args)) args[1] else "loadtest/recordings/recording.log"
target <- "http://localhost:3839"
port <- 8600

dir.create(dirname(out_file), showWarnings = FALSE, recursive = TRUE)
unlink(out_file)

rec <- callr::r_bg(
  function(target, port, out_file) {
    shinyloadtest::record_session(
      target, port = port, output_file = out_file, open_browser = FALSE
    )
  },
  args = list(target = target, port = port, out_file = out_file),
  supervise = TRUE
)

# wait for the proxy to listen. A bare TCP check avoids an HTTP request,
# which the recorder would log as an extra page load.
ready <- FALSE
for (i in 1:30) {
  Sys.sleep(1)
  con <- try(suppressWarnings(
    socketConnection("127.0.0.1", port, open = "r+", timeout = 2)
  ), silent = TRUE)
  ready <- !inherits(con, "try-error")
  if (ready) close(con)
  if (ready || !rec$is_alive()) break
}
if (!ready) {
  rec$kill()
  stop("The recording proxy did not start.\n", rec$read_all_error())
}
cat("Recording proxy ready on port", port, "\n")

# drive one test-mode session through the proxy
swarm_out <- file.path(tempdir(), "record_swarm")
status <- system2(
  file.path(R.home("bin"), "Rscript"),
  c("loadtest/swarm.R", "--users", "1", "--data", "test", "--flow", "full",
    "--window", "0", "--monitor", "FALSE", "--record", "TRUE",
    "--url", sprintf("http://127.0.0.1:%d", port), "--out", swarm_out)
)
steps <- utils::read.csv(file.path(swarm_out, "swarm_user01.csv"))
print(steps[, c("step", "secs", "status")], row.names = FALSE)

# the recorder stops by itself once the browser session closes
rec$wait(timeout = 30000)
if (rec$is_alive()) rec$kill()

if (!file.exists(out_file) || any(steps$status != "ok")) {
  stop("Recording failed or a step did not finish. Check the steps above.")
}
cat("Recording saved to", out_file, "\n")
