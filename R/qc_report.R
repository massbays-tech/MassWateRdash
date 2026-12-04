# A bounded report pool keeps heavy renders off the Shiny process. The queue
# carries private paths, so waiting jobs do not retain another copy of each table.
dispatch_qc_report <- function(directory, savesheet) {
  profile <- "masswater_qc"
  if (identical(mirai::status(.compute = profile)$daemons, 0L)) {
    setting <- Sys.getenv("MASSWATER_QC_WORKERS", "1")
    workers <- suppressWarnings(as.integer(setting))
    if (!grepl("^[1-9][0-9]*$", setting) || is.na(workers)) {
      stop("MASSWATER_QC_WORKERS must be a positive integer.")
    }
    mirai::daemons(workers, .compute = profile)
    shiny::onStop(function() mirai::daemons(0L, .compute = profile), session = NULL)
  }

  mirai::mirai({
    problem <- function(code, stage, condition) {
      list(ok = FALSE, code = code, stage = stage, condition = condition)
    }
    render <- function() {
      code <- "MWR-QC-READ"
      stage <- "Read private report input snapshot"
      tryCatch({
        inputs <- file.path(job_dir, "inputs.rds")
        data <- readRDS(inputs)
        unlink(inputs)
        code <- "MWR-QC-RENDER"
        stage <- "Generate QC report with MassWateR"
        MassWateR::qcMWRreview(
          fset = data, output_dir = job_dir, output_file = "qcreport.docx",
          savesheet = include_sheet
        )
        doc <- file.path(job_dir, "qcreport.docx")
        if (!file.exists(doc) || file.size(doc) == 0) {
          return(problem("MWR-QC-DOCX", "Verify Word output", "Word file missing or empty"))
        }
        if (include_sheet) {
          sheet <- file.path(job_dir, "qcreport.xlsx")
          if (!file.exists(sheet) || file.size(sheet) == 0) {
            return(problem("MWR-QC-XLSX", "Verify spreadsheet output", "Excel file missing or empty"))
          }
          code <- "MWR-QC-ZIP"
          stage <- "Package Word and Excel files"
          status <- utils::zip(file.path(job_dir, "qcreport.zip"), c(doc, sheet), flags = "-qj")
          if (status != 0L) return(problem(code, stage, paste("ZIP exit status", status)))
          unlink(c(doc, sheet))
        }
        list(ok = TRUE)
      }, error = function(e) {
        # Package errors may quote workbook values. Include only the condition
        # type and function name from the call, never its arguments.
        call <- conditionCall(e)
        origin <- if (is.call(call) && is.symbol(call[[1L]])) as.character(call[[1L]]) else NULL
        problem(code, stage, paste(c(class(e)[1L], origin), collapse = " in "))
      })
    }
    render()
  }, job_dir = directory, include_sheet = savesheet, .compute = profile)
}

qc_report_server <- function(input, output, session, fsetls) {
  phase <- shiny::reactiveVal("idle")
  error_details <- shiny::reactiveVal(NULL)
  directory <- NULL
  task <- NULL
  filename <- NULL

  reset <- function() {
    previous_dir <- directory
    directory <<- NULL
    if (!is.null(task)) mirai::stop_mirai(task)
    task <<- NULL
    if (!is.null(previous_dir)) unlink(previous_dir, recursive = TRUE)
    filename <<- NULL
    phase("idle")
  }
  session$onSessionEnded(reset)
  shiny::observeEvent(list(fsetls(), input$qc_savesheet), reset(), ignoreInit = TRUE, priority = 100)

  fail <- function(code, stage, condition) {
    # Keep the report separate from the retry message shown to the user.
    reset()
    error_details(paste(
      code, paste("Operation:", stage), paste("Condition:", condition),
      paste("Dashboard", utils::packageVersion("MassWateRdash"), Sys.getenv("MASSWATER_BUILD", "")),
      paste("MassWateR", utils::packageVersion("MassWateR")),
      paste("Shiny", utils::packageVersion("shiny")), sep = "\n"
    ))
    phase("error")
  }

  shiny::observeEvent(input$prepare_qc, {
    if (!phase() %in% c("idle", "error")) return()
    data <- fsetls()
    shiny::req(data$res, data$acc, data$frecom)
    include_sheet <- isTRUE(input$qc_savesheet)
    job_dir <- tempfile("masswater_qc_")
    if (!dir.create(job_dir, mode = "0700")) {
      fail("MWR-QC-DIRECTORY", "Create private report directory", "Directory creation failed")
      return()
    }
    directory <<- job_dir
    filename <<- if (include_sheet) "qcreport.zip" else "qcreport.docx"
    phase("working")
    code <- "MWR-QC-SNAPSHOT"
    stage <- "Write report inputs"
    tryCatch({
      saveRDS(data[c("res", "acc", "frecom", "cens")], file.path(job_dir, "inputs.rds"), compress = FALSE)
      code <- "MWR-QC-DISPATCH"
      stage <- "Start report worker"
      task <<- dispatch_qc_report(job_dir, include_sheet)
      promises::then(promises::as.promise(task), function(result) {
        if (!identical(directory, job_dir)) return()
        task <<- NULL
        if (!is.list(result)) {
          fail("MWR-QC-RESULT", "Collect report worker result", "Worker returned an unexpected result type")
          return()
        }
        if (!isTRUE(result$ok)) {
          fail(result$code, result$stage, result$condition)
          return()
        }
        phase("ready")
        session$sendCustomMessage("masswater-qc-download", session$ns("dl_qc"))
      }, onRejected = function(e) {
        if (identical(directory, job_dir)) {
          task <<- NULL
          fail("MWR-QC-WORKER", "Complete background report", class(e)[1L])
        }
      })
    }, error = function(e) fail(code, stage, class(e)[1L]))
    invisible(NULL)
  })

  shiny::observe({
    state <- phase()
    label <- if (state == "working") "Preparing report..." else "Download quality control report"
    shinyjs::html("prepare_label", html = label)
    shinyjs::toggle("prepare_qc", condition = state != "ready")
    shinyjs::toggle("qc_ready", condition = state == "ready")
    shinyjs::toggleState("prepare_qc", condition = state != "working")
    shinyjs::toggleState("qc_savesheet", condition = state != "working")
  })
  output$qc_status <- shiny::renderUI({
    switch(phase(),
      working = tags$p("Your download will start automatically. You can keep using the dashboard."),
      ready = tags$p("Your report is ready. You can download it again."),
      error = htmltools::tagList(
        tags$p("Your report couldn't be prepared. Try the download again."),
        tags$details(
          tags$summary("Details"),
          tags$textarea(
            readonly = "readonly", rows = 5, class = "form-control",
            `aria-label` = "QC report diagnostic details", onfocus = "this.select()",
            error_details()
          )
        )
      ),
      NULL
    )
  })
  output$dl_qc <- shiny::downloadHandler(
    filename = function() filename,
    content = function(file) {
      shiny::req(identical(phase(), "ready"))
      if (!file.copy(file.path(directory, filename), file, overwrite = TRUE)) {
        fail("MWR-QC-DELIVER", "Deliver prepared report", "Could not copy the file to the download response")
        shiny::req(FALSE)
      }
    }
  )
  shiny::outputOptions(output, "dl_qc", suspendWhenHidden = FALSE)
}
