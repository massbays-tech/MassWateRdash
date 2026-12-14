testServer(
  mod_qc_server,
  # Add here your module params
  args = list(),
  {
    ns <- session$ns
    expect_true(
      inherits(ns, "function")
    )
    expect_true(
      grepl(id, ns(""))
    )
    expect_true(
      grepl("test", ns("test"))
    )
    # Here are some examples of tests you can
    # run on your module
    # - Testing the setting of inputs
    # session$setInputs(x = 1)
    # expect_true(input$x == 1)
    # - If ever your input updates a reactiveValues
    # - Note that this reactiveValues must be passed
    # - to the testServer function via args = list()
    # expect_true(r$x == 1)
    # - Testing output
    # expect_true(inherits(output$tbl$html, "html"))
  }
)

test_that("module ui works", {
  ui <- mod_qc_ui(id = "test")
  expect_s3_class(ui, "shiny.tag.list")
  # Check that formals have not been removed
  fmls <- formals(mod_qc_ui)
  for (i in c("id")) {
    expect_true(i %in% names(fmls))
  }
})

test_that("a pending or ready report is reused and a changed option invalidates it", {
  jobs <- character()
  complete <- NULL
  testthat::local_mocked_bindings(dispatch_qc_report = function(directory, savesheet) {
    jobs <<- c(jobs, directory)
    promises::promise(function(resolve, reject) complete <<- resolve)
  })
  shiny::testServer(function(input, output, session) {
    data <- shiny::reactive(list(res = data.frame(x = 1), acc = 1, frecom = 1))
    qc_report_server(input, output, session, data)
  }, {
    session$setInputs(qc_savesheet = FALSE)
    session$setInputs(prepare_qc = 1)
    session$setInputs(prepare_qc = 2)
    expect_length(jobs, 1)
    expect_true(file.exists(file.path(jobs[1], "inputs.rds")))

    complete(list(ok = TRUE))
    later::run_now()
    session$flushReact()
    session$setInputs(prepare_qc = 3)
    expect_length(jobs, 1)
    expect_match(output$qc_status$html, "Your report is ready", fixed = TRUE)

    session$setInputs(qc_savesheet = TRUE)
    expect_false(dir.exists(jobs[1]))
    session$setInputs(prepare_qc = 4)
    expect_length(jobs, 2)
    complete(list(ok = FALSE, code = "MWR-QC-ZIP", stage = "Package Word and Excel files",
                  condition = "ZIP exit status 14"))
    later::run_now()
    session$flushReact()
    expect_match(output$qc_status$html, "MWR-QC-ZIP", fixed = TRUE)
    expect_false(dir.exists(jobs[2]))
  })
})
