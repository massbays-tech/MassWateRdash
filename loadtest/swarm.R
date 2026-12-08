# Simulate several users at once with real headless browsers.
#
# Each simulated user runs in its own background R process with its own
# headless browser, works through the dashboard like a workshop attendee, and
# writes one row per step with its timing. Unlike shinycannon, this does real
# file uploads. Each user costs about 0.3 to 0.4 GB of this PC's memory, so
# keep --users small (5 or fewer on a 16 GB PC).
#
# Usage (from the repo root):
#   Rscript loadtest/swarm.R --users 5 --data upload --flow full --window 60 \
#     --out loadtest/results/S4
#
# Options:
#   --users   number of simulated users (default 3)
#   --data    "upload" to upload MassWateR's example files, "test" for test mode
#   --flow    "full" to visit every tab and request a QC report,
#             "qc_rush" to go straight to the QC report
#   --window  seconds over which users arrive, spread evenly (default 60)
#   --url     app URL (default http://localhost:3839)
#   --out     output folder for the step timings and the monitor log
#   --monitor TRUE to run loadtest/monitor.R during the swarm (default TRUE)
#   --browser path to a Chromium browser (default: Edge)
#   --record  TRUE when driving shinyloadtest's recorder (see record.R). The
#             browser then asks for uncompressed responses, because the
#             recorder garbles Shiny Server's gzipped scripts.

library(callr)

opt <- list(
  users = 3, data = "upload", flow = "full", window = 60,
  url = "http://localhost:3839", out = "loadtest/results/swarm",
  monitor = TRUE, record = FALSE,
  browser = "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe"
)
args <- commandArgs(TRUE)
for (i in seq(1, length(args), by = 2)) {
  key <- sub("^--", "", args[i])
  if (!key %in% names(opt)) stop("Unknown option: ", args[i])
  opt[[key]] <- utils::type.convert(args[i + 1], as.is = TRUE)
}
dir.create(opt$out, showWarnings = FALSE, recursive = TRUE)

# One simulated user. Runs in a separate R process, so it must be
# self-contained.
user_session <- function(user, url, data, flow, delay, out_csv, browser,
                         files_dir, record = FALSE) {
  Sys.setenv(CHROMOTE_CHROME = browser)
  Sys.sleep(delay)

  b <- chromote::ChromoteSession$new(width = 1500, height = 900)
  on.exit(try(b$close(), silent = TRUE), add = TRUE)
  if (isTRUE(record)) {
    b$Network$enable()
    b$Network$setExtraHTTPHeaders(headers = list(`Accept-Encoding` = "identity"))
  }

  js <- function(x) {
    out <- try(
      b$Runtime$evaluate(x, returnByValue = TRUE, timeout_ = 30)$result$value,
      silent = TRUE
    )
    if (inherits(out, "try-error")) NULL else out
  }
  disconnected <- function() {
    # Shiny's own overlay, or Shiny Server's reconnect dialog
    isTRUE(js("document.getElementById('shiny-disconnected-overlay') !== null || $('#ss-connect-dialog:visible').length > 0"))
  }
  idle <- function() {
    isTRUE(js(paste(
      "!document.documentElement.classList.contains('shiny-busy') &&",
      "$('.recalculating:visible').length === 0"
    )))
  }

  rows <- list()
  log_step <- function(step, start, status, end = Sys.time()) {
    rows[[length(rows) + 1]] <<- data.frame(
      user = user, step = step,
      start = format(start, "%Y-%m-%d %H:%M:%OS3"),
      end = format(end, "%Y-%m-%d %H:%M:%OS3"),
      secs = round(as.numeric(end - start, units = "secs"), 2),
      status = status
    )
    utils::write.csv(do.call(rbind, rows), out_csv, row.names = FALSE)
    status
  }

  # Wait until cond (JS) is true and the app stays idle for settle seconds.
  # The step ends when the app first went idle, so the settle time is not
  # counted. Help and validation modals are closed as they appear.
  wait_for <- function(step, start, cond = "true", timeout = 120, settle = 0.5) {
    Sys.sleep(0.3)
    t_end <- Sys.time() + timeout
    calm_since <- NULL
    while (Sys.time() < t_end) {
      if (disconnected()) {
        return(log_step(step, start, "disconnected"))
      }
      close_modal()
      if (idle() && isTRUE(js(cond))) {
        if (is.null(calm_since)) calm_since <- Sys.time()
        if (as.numeric(Sys.time() - calm_since, units = "secs") >= settle) {
          return(log_step(step, start, "ok", end = calm_since))
        }
      } else {
        calm_since <- NULL
      }
      Sys.sleep(0.2)
    }
    log_step(step, start, "timeout")
  }

  close_modal <- function() {
    js("$('.modal.show .modal-footer .btn').click(); 'ok'")
  }
  show_tab <- function(value) {
    js(sprintf("$('a[data-value=\"%s\"]').tab('show'); 'ok'", value))
  }
  # sub-tabs inside the active page, matched by their label
  show_subtab <- function(label) {
    js(sprintf(
      "$('.tab-pane.active a.nav-link').filter((i, e) => $(e).text().trim() === '%s').first().tab('show'); 'ok'",
      label
    ))
  }
  # choose the next option in a selectize input
  next_option <- function(id) {
    js(sprintf(
      "var s = $('#%s')[0].selectize; var o = Object.keys(s.options); s.setValue(o[(o.indexOf(s.getValue()) + 1) %% o.length]); 'ok'",
      id
    ))
  }
  has_plot <- function(id) sprintf("$('#%s img').length > 0", id)
  ok <- function(status) identical(status, "ok")

  # connect
  t <- Sys.time()
  b$Page$navigate(url, wait_ = FALSE)
  if (!ok(wait_for("connect", t,
    "window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected()",
    timeout = 180))) {
    return(invisible(NULL))
  }

  # data
  show_tab("upload")
  close_modal()
  if (data == "upload") {
    files <- c(
      resdat = "ExampleResults.xlsx",
      accdat = "ExampleDQOAccuracy.xlsx",
      frecomdat = "ExampleDQOFrequencyCompleteness.xlsx",
      sitdat = "ExampleSites.xlsx",
      wqxdat = "ExampleWQX.xlsx",
      censdat = "ExampleCensored.xlsx"
    )
    doc <- b$DOM$getDocument()
    for (id in names(files)) {
      t <- Sys.time()
      node <- b$DOM$querySelector(doc$root$nodeId, paste0("#upload-", id))
      b$DOM$setFileInputFiles(
        files = list(file.path(files_dir, files[[id]])), nodeId = node$nodeId
      )
      # Under load the browser looks idle before the server has read the
      # file, so wait for the app to report it loaded. Moving on early lets
      # the swarm open tabs the app has not shown yet, which no person can do.
      loaded <- sprintf(
        "$('#upload-%s_status').text().indexOf('Data loaded') >= 0", id
      )
      if (!ok(wait_for(paste0("upload_", id), t, loaded, settle = 1))) {
        return(invisible(NULL))
      }
      close_modal()
    }
  } else {
    t <- Sys.time()
    js("$('#upload-tester').prop('checked', true).trigger('change'); 'ok'")
    if (!ok(wait_for("test_mode", t,
      "$('a[data-value=\"visualize\"]').is(':visible')", settle = 1))) {
      return(invisible(NULL))
    }
    close_modal()
  }

  # QC report, requested straight away in a QC rush
  request_report <- function() {
    show_tab("qc")
    close_modal()
    show_subtab("Report")
    t <- Sys.time()
    js("$('#qc-prepare_qc').click(); 'ok'")
    wait_for("qc_report", t, "$('#qc-qc_ready').is(':visible')", timeout = 900)
  }

  if (flow == "qc_rush") {
    request_report()
    return(invisible(NULL))
  }

  # outlier
  t <- Sys.time()
  show_tab("outlier")
  close_modal()
  if (!ok(wait_for("tab_outlier", t, has_plot("outlier-outlier_plot")))) {
    return(invisible(NULL))
  }
  t <- Sys.time()
  next_option("outlier-param")
  if (!ok(wait_for("outlier_param", t, has_plot("outlier-outlier_plot")))) {
    return(invisible(NULL))
  }

  # QC tables and report
  t <- Sys.time()
  show_tab("qc")
  close_modal()
  if (!ok(wait_for("tab_qc", t))) {
    return(invisible(NULL))
  }
  if (!ok(request_report())) {
    return(invisible(NULL))
  }

  # WQX
  t <- Sys.time()
  show_tab("wqx")
  close_modal()
  if (!ok(wait_for("tab_wqx", t))) {
    return(invisible(NULL))
  }
  t <- Sys.time()
  show_subtab("Results")
  if (!ok(wait_for("wqx_results", t))) {
    return(invisible(NULL))
  }

  # visualize
  t <- Sys.time()
  show_tab("visualize")
  close_modal()
  if (!ok(wait_for("tab_visualize", t, has_plot("visualize-season_plot")))) {
    return(invisible(NULL))
  }
  for (sub in c("Date", "Site", "Map")) {
    t <- Sys.time()
    show_subtab(sub)
    plot_id <- paste0("visualize-", tolower(sub), "_plot")
    if (!ok(wait_for(paste0("viz_", tolower(sub)), t, has_plot(plot_id),
      timeout = 180))) {
      return(invisible(NULL))
    }
  }
  t <- Sys.time()
  next_option("visualize-param")
  wait_for("viz_param", t, has_plot("visualize-map_plot"), timeout = 180)

  invisible(NULL)
}

files_dir <- system.file("extdata", package = "MassWateR")
if (opt$data == "upload" && !nzchar(files_dir)) {
  stop("MassWateR is not installed, so its example files are unavailable.")
}

# monitor container and host while the swarm runs
mon <- NULL
if (isTRUE(opt$monitor)) {
  mon <- processx::process$new(
    file.path(R.home("bin"), "Rscript"),
    c("loadtest/monitor.R", opt$out),
    supervise = TRUE
  )
}

delays <- if (opt$users > 1) {
  seq(0, opt$window, length.out = opt$users)
} else {
  0
}
cat(sprintf(
  "Starting %d users (%s data, %s flow) over %ds against %s\n",
  opt$users, opt$data, opt$flow, opt$window, opt$url
))

procs <- lapply(seq_len(opt$users), function(i) {
  callr::r_bg(
    user_session,
    args = list(
      user = i, url = opt$url, data = opt$data, flow = opt$flow,
      delay = delays[i],
      out_csv = file.path(opt$out, sprintf("swarm_user%02d.csv", i)),
      browser = opt$browser, files_dir = files_dir, record = opt$record
    ),
    supervise = TRUE
  )
})

for (p in procs) p$wait()
for (i in seq_along(procs)) {
  err <- try(procs[[i]]$get_result(), silent = TRUE)
  if (inherits(err, "try-error")) {
    cat(sprintf("User %d stopped with an error: %s\n", i,
      conditionMessage(attr(err, "condition"))))
  }
}

if (!is.null(mon)) {
  file.create(file.path(opt$out, "STOP"))
  mon$wait(timeout = 30000)
}
cat("Done. Results in", opt$out, "\n")
