# Log memory and CPU of the load-test container and of this PC during a run.
#
# Usage (from the repo root):
#   Rscript loadtest/monitor.R <out_dir> [interval_sec] [max_minutes]
#
# Writes <out_dir>/monitor.csv every interval until the file <out_dir>/STOP
# exists or max_minutes pass, then writes <out_dir>/monitor_events.txt with the
# container state and any signs of the R process being killed. Host columns
# flag runs where this PC itself was short of memory or CPU, which would make
# the app look slower than it is.

args <- commandArgs(TRUE)
out_dir <- args[1]
interval <- if (length(args) > 1) as.numeric(args[2]) else 2
max_min <- if (length(args) > 2) as.numeric(args[3]) else 60
container <- "masswater-lt"

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
csv <- file.path(out_dir, "monitor.csv")
stop_file <- file.path(out_dir, "STOP")
unlink(stop_file)

# docker reports sizes like 331.5MiB or 1.855GiB
to_mib <- function(x) {
  num <- as.numeric(sub("[A-Za-z]+$", "", x))
  unit <- sub("^[0-9.]+", "", x)
  num * switch(unit, B = 1 / 1024^2, KiB = 1 / 1024, kB = 1 / 1024,
    MiB = 1, MB = 1, GiB = 1024, GB = 1024, NA)
}

host_cpu <- function() {
  t <- ps::ps_system_cpu_times()
  c(busy = sum(t[names(t) != "idle"]), total = sum(t))
}

# Follow Docker's events for the container, to catch it being killed,
# stopped or restarted during the run. Docker reports "kill" as soon as a
# restart begins, while the container itself can look healthy for a few more
# seconds.
events_file <- file.path(out_dir, "docker_events.txt")
events <- processx::process$new(
  "docker",
  c("events", "--filter", paste0("container=", container),
    "--format", "{{.Action}}"),
  stdout = events_file, stderr = NULL
)

writeLines("time,container_mem_mib,container_mem_limit_mib,container_cpu_pct,host_free_mem_mib,host_cpu_pct", csv)

prev <- host_cpu()
t_end <- Sys.time() + max_min * 60

while (!file.exists(stop_file) && Sys.time() < t_end) {
  t0 <- Sys.time()
  st <- suppressWarnings(system2(
    "docker",
    c("stats", "--no-stream", "--format", "'{{.MemUsage}}|{{.CPUPerc}}'", container),
    stdout = TRUE, stderr = FALSE
  ))
  mem <- lim <- cpu <- NA
  if (length(st) == 1 && grepl("\\|", st)) {
    parts <- strsplit(gsub("'", "", st), "\\|")[[1]]
    use <- trimws(strsplit(parts[1], "/")[[1]])
    mem <- to_mib(use[1])
    lim <- to_mib(use[2])
    cpu <- as.numeric(sub("%", "", parts[2]))
  }

  now <- host_cpu()
  hcpu <- 100 * (now[["busy"]] - prev[["busy"]]) / (now[["total"]] - prev[["total"]])
  prev <- now
  hfree <- ps::ps_system_memory()[["avail"]] / 1024^2

  cat(
    format(Sys.time(), "%Y-%m-%d %H:%M:%OS2"),
    round(mem, 1), round(lim, 1), cpu, round(hfree), round(hcpu, 1),
    sep = ",", file = csv, append = TRUE
  )
  cat("\n", file = csv, append = TRUE)

  # docker stats itself takes a second or two
  Sys.sleep(max(0, interval - as.numeric(Sys.time() - t0, units = "secs")))
}

# container state and signs of a killed R process. If the container is
# stopped or mid-restart, give it up to 30 s to come back first.
Sys.sleep(2)
events$kill()
actions <- if (file.exists(events_file)) readLines(events_file, warn = FALSE) else character()
actions <- grep("^(kill|die|oom|stop|restart|start)$", actions, value = TRUE)
for (i in 1:15) {
  running <- suppressWarnings(system2("docker",
    c("inspect", "--format", "{{.State.Running}}", container),
    stdout = TRUE, stderr = FALSE))
  if (identical(running, "true")) break
  Sys.sleep(2)
}
state <- system2(
  "docker",
  c("inspect", "--format",
    "Running={{.State.Running}};OOMKilled={{.State.OOMKilled}};RestartCount={{.RestartCount}};StartedAt={{.State.StartedAt}}",
    container),
  stdout = TRUE, stderr = TRUE
)
logs <- suppressWarnings(system2(
  "docker",
  c("exec", container, "sh", "-c",
    shQuote("grep -ih -E 'exited unexpectedly|killed|out of memory|connections are in use|Execution halted' /var/log/shiny-server/*.log 2>/dev/null | tail -n 20")),
  stdout = TRUE, stderr = TRUE
))
restarted <- length(actions) > 0
writeLines(
  c(paste("Container:", gsub(";", "  ", state),
    paste0(" RestartedDuringRun=", restarted)),
    paste("Docker events during the run:",
      if (length(actions)) paste(unique(actions), collapse = ", ") else "(none)"),
    "Shiny Server log lines mentioning a killed or crashed R process:",
    if (length(logs)) logs else "(none)"),
  file.path(out_dir, "monitor_events.txt")
)
