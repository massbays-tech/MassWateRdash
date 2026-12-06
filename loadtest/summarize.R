# Summarize load-test results and check them against the pass criteria.
#
# Usage (from the repo root):
#   Rscript loadtest/summarize.R [results folders...] [--report]
#
# With no folders, every folder under loadtest/results is summarized. Each
# folder can hold swarm results (swarm_user*.csv), shinycannon results
# (a shinycannon/ subfolder), and the monitor log (monitor.csv and
# monitor_events.txt). The summary prints to the console and is saved to
# loadtest/results/summary.csv. With --report, shinyloadtest's HTML report
# comparing the shinycannon runs is written to
# loadtest/results/shinycannon_report.html.
#
# Pass criteria (edit below to adjust):
#   - no disconnects, timeouts, failed sessions, killed R processes or restarts
#   - 95% of tab and plot steps finish within step_p95_max seconds, except
#     the map steps (map_steps), which are slow even for one user and are held
#     to map_p95_max seconds
#   - every QC report is ready within qc_max seconds
#   - peak container memory stays under mem_frac_max of its cap
# A run is flagged as invalid when this PC itself ran short of memory
# (free memory under host_free_min MiB), because Windows then starts paging
# and the load generator may have slowed down the app.

step_p95_max <- 3
map_steps <- c("viz_map", "viz_param")
map_p95_max <- 15
qc_max <- 180
mem_frac_max <- 0.8
host_free_min <- 500

args <- commandArgs(TRUE)
make_report <- "--report" %in% args
dirs <- setdiff(args, "--report")
if (!length(dirs)) {
  dirs <- list.dirs("loadtest/results", recursive = FALSE)
}

p95 <- function(x) unname(stats::quantile(x, 0.95, na.rm = TRUE))
fmt <- function(x, d = 1) formatC(x, format = "f", digits = d)

# Swarm step timings. Tab and plot steps are held to step_p95_max. Connect,
# uploads and the QC report have their own expectations.
summarize_swarm <- function(dir) {
  files <- list.files(dir, "^swarm_user\\d+\\.csv$", full.names = TRUE)
  if (!length(files)) return(NULL)
  d <- do.call(rbind, lapply(files, utils::read.csv))
  steps <- unique(d$step)
  tab <- do.call(rbind, lapply(steps, function(s) {
    x <- d[d$step == s, ]
    ok <- x$status == "ok"
    data.frame(
      step = s, n = nrow(x), failed = sum(!ok),
      median_s = stats::median(x$secs[ok]), p95_s = p95(x$secs[ok]),
      max_s = max(x$secs)
    )
  }))
  list(
    data = d, steps = tab, users = length(files),
    # a user finished if their last step ran and was ok
    finished = sum(tapply(seq_len(nrow(d)), d$user, function(i) {
      last <- d[max(i), ]
      last$status == "ok" && last$step %in% c("viz_param", "qc_report")
    }))
  )
}

# shinycannon sessions: durations, failures and slowest server responses
summarize_cannon <- function(dir) {
  sc <- file.path(dir, "shinycannon")
  if (!dir.exists(sc)) return(NULL)
  files <- list.files(file.path(sc, "sessions"), "\\.csv$", full.names = TRUE)
  done <- vapply(files, function(f) {
    any(grepl("PLAYBACK_DONE", readLines(f, warn = FALSE), fixed = TRUE))
  }, logical(1))
  runs <- suppressMessages(shinyloadtest::load_runs(run = sc))
  rec_dur <- attr(runs, "recording_duration")
  m <- runs[runs$maintenance, ]
  dur <- tapply(m$end, m$session_id, max) - tapply(m$start, m$session_id, min)
  # WS_RECV time is how long the app took to answer an input
  recv <- m[m$event == "WS_RECV", ]
  slow <- stats::aggregate(time ~ label, recv, function(t) c(median = stats::median(t), p95 = p95(t)))
  slow <- data.frame(label = slow$label, median_s = slow$time[, "median"], p95_s = slow$time[, "p95"])
  qc <- slow[grepl("masswater-qc-download", slow$label), ]
  slow <- utils::head(slow[order(-slow$p95_s), ], 5)

  # Why sessions failed, from the console log. shinycannon expects the app's
  # messages in the recorded order, and under load the app can send two
  # messages the other way around. A real browser handles that, so those
  # failures are replay mismatches, not app failures. A mismatch that
  # carries the "unexpectedly exited" alert is an app crash.
  log_file <- file.path(dir, "shinycannon_console.log")
  fails <- if (file.exists(log_file)) {
    grep("Playback failed", readLines(log_file, warn = FALSE), value = TRUE)
  } else character()
  mismatch <- sum(grepl("Objects don't have same keys", fails, fixed = TRUE) &
    !grepl("unexpectedly exited", fails, fixed = TRUE))
  list(
    sessions = length(files),
    failed = max(0, sum(!done) - mismatch), mismatch = mismatch,
    qc_median_s = if (nrow(qc)) qc$median_s[1] else NA,
    qc_p95_s = if (nrow(qc)) qc$p95_s[1] else NA,
    workers = length(unique(runs$user_id)),
    recording_s = rec_dur,
    session_median_s = stats::median(dur), session_p95_s = p95(dur),
    slow = slow
  )
}

summarize_monitor <- function(dir) {
  f <- file.path(dir, "monitor.csv")
  if (!file.exists(f)) return(NULL)
  m <- utils::read.csv(f)
  ev_file <- file.path(dir, "monitor_events.txt")
  ev <- if (file.exists(ev_file)) readLines(ev_file) else character()
  state <- ev[grepl("^Container:", ev)]
  log_start <- grep("^Shiny Server log lines", ev)
  killed_lines <- if (length(log_start)) setdiff(ev[-seq_len(log_start)], "(none)") else character()
  restarts <- as.numeric(sub(".*RestartCount=(\\d+).*", "\\1", state))
  list(
    peak_mem_mib = max(m$container_mem_mib, na.rm = TRUE),
    cap_mib = stats::median(m$container_mem_limit_mib, na.rm = TRUE),
    peak_cpu_pct = max(m$container_cpu_pct, na.rm = TRUE),
    min_host_free_mib = min(m$host_free_mem_mib, na.rm = TRUE),
    mean_host_cpu_pct = mean(m$host_cpu_pct, na.rm = TRUE),
    oom = any(grepl("OOMKilled=true", state)),
    restarted = any(grepl("RestartedDuringRun=TRUE", state)),
    running = !length(state) || any(grepl("Running=true", state)),
    restarts = if (length(restarts) && !is.na(restarts)) restarts else 0,
    # the container was restarted or stopped while the monitor ran
    gaps = sum(is.na(m$container_mem_mib)),
    killed = killed_lines
  )
}

rows <- list()
for (dir in dirs) {
  sw <- summarize_swarm(dir)
  sc <- summarize_cannon(dir)
  mo <- summarize_monitor(dir)
  if (is.null(sw) && is.null(sc) && is.null(mo)) next

  cat("\n==========", basename(dir), "==========\n")
  problems <- character()
  invalid <- character()

  if (!is.null(sw)) {
    cat(sprintf("\nSwarm: %d users, %d finished every step\n", sw$users, sw$finished))
    print(transform(sw$steps,
      median_s = fmt(median_s), p95_s = fmt(p95_s), max_s = fmt(max_s)),
      row.names = FALSE)
    bad <- sw$data[sw$data$status != "ok", ]
    if (nrow(bad)) {
      problems <- c(problems, sprintf("swarm: %d steps %s",
        nrow(bad), paste(unique(bad$status), collapse = "/")))
    }
    timed <- sw$steps[grepl("^(tab_|viz_|outlier_|wqx_)", sw$steps$step), ]
    limit <- ifelse(timed$step %in% map_steps, map_p95_max, step_p95_max)
    slow <- timed[!is.na(timed$p95_s) & timed$p95_s > limit, ]
    if (nrow(slow)) {
      problems <- c(problems, sprintf("swarm: p95 over the limit for %s",
        paste(slow$step, collapse = ", ")))
    }
    qc <- sw$data[sw$data$step == "qc_report" & sw$data$status == "ok", ]
    if (nrow(qc) && max(qc$secs) > qc_max) {
      problems <- c(problems, sprintf("swarm: slowest QC report %ss (limit %ss)",
        fmt(max(qc$secs), 0), qc_max))
    }
  }

  if (!is.null(sc)) {
    cat(sprintf(
      "\nshinycannon: %d workers, %d sessions, %d failed, %d replay mismatches\n  session time median %ss, p95 %ss (recording %ss)\n",
      sc$workers, sc$sessions, sc$failed, sc$mismatch, fmt(sc$session_median_s),
      fmt(sc$session_p95_s), fmt(sc$recording_s)
    ))
    cat("  Slowest app responses:\n")
    print(transform(sc$slow, median_s = fmt(median_s, 2), p95_s = fmt(p95_s, 2)),
      row.names = FALSE)
    if (sc$failed) {
      problems <- c(problems, sprintf("shinycannon: %d failed sessions", sc$failed))
    }
    if (!is.na(sc$qc_p95_s) && sc$qc_p95_s > qc_max) {
      problems <- c(problems, sprintf("shinycannon: QC report p95 %ss (limit %ss)",
        fmt(sc$qc_p95_s, 0), qc_max))
    }
  }

  if (!is.null(mo)) {
    frac <- mo$peak_mem_mib / mo$cap_mib
    cat(sprintf(
      "\nContainer: peak memory %s of %s MiB (%s%%), peak CPU %s%%\nThis PC: lowest free memory %s MiB, mean CPU %s%%\n",
      fmt(mo$peak_mem_mib, 0), fmt(mo$cap_mib, 0), fmt(100 * frac, 0),
      fmt(mo$peak_cpu_pct, 0), fmt(mo$min_host_free_mib, 0),
      fmt(mo$mean_host_cpu_pct, 0)
    ))
    if (frac > mem_frac_max) {
      problems <- c(problems, sprintf("memory peaked at %s%% of the cap", fmt(100 * frac, 0)))
    }
    if (mo$oom || mo$restarted || mo$restarts > 0 || !mo$running || mo$gaps > 0) {
      problems <- c(problems, "container was killed, restarted or unreachable")
    }
    if (length(mo$killed)) {
      problems <- c(problems, "Shiny Server logged a killed or crashed R process")
      cat("Log lines:\n", paste(" ", mo$killed, collapse = "\n"), "\n")
    }
    if (mo$min_host_free_mib < host_free_min) {
      invalid <- c(invalid, sprintf("this PC fell to %s MiB free", fmt(mo$min_host_free_mib, 0)))
    }
  }

  verdict <- if (length(invalid)) "INVALID" else if (length(problems)) "FAIL" else "PASS"
  cat("\nResult:", verdict, "\n")
  for (p in c(problems, invalid)) cat("  -", p, "\n")

  num <- function(x) if (is.null(x)) NA else x
  timed_p95 <- if (!is.null(sw)) {
    s <- sw$steps[grepl("^(tab_|viz_|outlier_|wqx_)", sw$steps$step) & !sw$steps$step %in% map_steps, ]
    if (any(!is.na(s$p95_s))) max(s$p95_s, na.rm = TRUE) else NA
  } else NA
  qc_max_s <- if (!is.null(sw) && any(sw$data$step == "qc_report")) {
    max(sw$data$secs[sw$data$step == "qc_report"])
  } else NA
  rows[[length(rows) + 1]] <- data.frame(
    scenario = basename(dir), result = verdict,
    swarm_users = num(sw$users), swarm_failed_steps = num(if (!is.null(sw)) sum(sw$data$status != "ok")),
    swarm_worst_step_p95_s = timed_p95, swarm_qc_max_s = qc_max_s,
    cannon_workers = num(sc$workers), cannon_sessions = num(sc$sessions),
    cannon_failed = num(sc$failed), cannon_mismatch = num(sc$mismatch),
    cannon_qc_p95_s = num(sc$qc_p95_s), cannon_session_p95_s = num(sc$session_p95_s),
    recording_s = num(sc$recording_s),
    peak_mem_mib = num(mo$peak_mem_mib), cap_mib = num(mo$cap_mib),
    min_host_free_mib = num(mo$min_host_free_mib),
    notes = paste(c(problems, invalid), collapse = "; ")
  )
}

if (length(rows)) {
  out <- do.call(rbind, rows)
  utils::write.csv(out, "loadtest/results/summary.csv", row.names = FALSE)
  cat("\nSaved loadtest/results/summary.csv\n")
}

if (make_report) {
  # keep the report from leaving an Rplots.pdf behind
  grDevices::pdf(NULL)
  sc_dirs <- file.path(dirs, "shinycannon")
  sc_dirs <- sc_dirs[dir.exists(sc_dirs)]
  if (length(sc_dirs)) {
    # the report needs pandoc 2.2 or later, which RStudio bundles
    rs_pandoc <- "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools"
    if (!nzchar(Sys.getenv("RSTUDIO_PANDOC")) && dir.exists(rs_pandoc)) {
      Sys.setenv(RSTUDIO_PANDOC = rs_pandoc)
    }
    runs <- do.call(shinyloadtest::load_runs,
      stats::setNames(as.list(sc_dirs), basename(dirname(sc_dirs))))
    shinyloadtest::shinyloadtest_report(runs,
      "loadtest/results/shinycannon_report.html", self_contained = TRUE,
      open_browser = FALSE)
    cat("Saved loadtest/results/shinycannon_report.html\n")
  }
}
