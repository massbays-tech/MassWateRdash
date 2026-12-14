testServer(
  mod_upload_server,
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
  ui <- mod_upload_ui(id = "test")
  expect_s3_class(ui, "shiny.tag.list")
  # Check that formals have not been removed
  fmls <- formals(mod_upload_ui)
  for (i in c("id")) {
    expect_true(i %in% names(fmls))
  }
})

test_that("results review downloads after a format conversion (issue #16)", {
  testServer(mod_upload_server, args = list(active_tab = reactive("upload")), {
    # the format converter sets the results data without filling input$resdat
    session$setInputs(tester = FALSE)
    review_src(tst$resdat)
    expect_null(input$resdat)

    review <- readxl::read_excel(suppressMessages(output$dl_resview))
    expect_setequal(review$`Characteristic Name`, tst$resdat$`Characteristic Name`)
  })
})
