testServer(
  mod_upload_repair_server,
  # Add here your module params
  args = list(
    dat_name = "resdat",
    val_log = validationLog$new(),
    val_dat = uploadDat$new()
  ),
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
  ui <- mod_upload_repair_ui(id = "test", dat_name = "resdat")
  expect_s3_class(ui, "shiny.tag.list")
  # Check that formals have not been removed
  fmls <- formals(mod_upload_repair_ui)
  for (i in c("id")) {
    expect_true(i %in% names(fmls))
  }
})
