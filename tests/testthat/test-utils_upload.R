test_that("fl_upload works", {
  # Define var
  val_log <- validationLog$new()
  val_visible <- editVisible$new()
  val_dat <- uploadDat$new()
  df_sitdat <- system.file(
    "extdata",
    "ExampleSites.xlsx",
    package = "MassWateR"
  )

  # Test
  fl_upload(
    file = df_sitdat,
    read_function = readMWRsites,
    data_name = "sitdat",
    val_log = val_log,
    val_visible = val_visible,
    val_dat = val_dat
  )

  expect_equal(
    val_log$msg,
    paste0(
      "Running checks on site metadata...\n\n\tChecking column names... OK",
      "\n\tChecking all required columns are present... OK",
      "\n\tChecking for missing latitude or longitude values... OK",
      "\n\tChecking for non-numeric values in latitude... OK",
      "\n\tChecking for non-numeric values in longitude... OK",
      "\n\tChecking for positive values in longitude... OK",
      "\n\tChecking for missing entries for Monitoring Location ID... OK",
      "\n\nAll checks passed!"
    )
  )
  expect_equal(val_log$msg, val_dat$msg)
  expect_false(val_visible$resdat)
  expect_false(val_visible$accdat)
  expect_false(val_visible$frecomdat)
  expect_false(val_visible$sitdat)
  expect_false(val_visible$wqxdat)
  expect_false(val_visible$censdat)
  expect_equal(data.frame(val_dat$dat, check.names = FALSE), tst$sitdat)
  expect_equal(val_dat$raw_dat, NULL)
})


test_that("from_format_upload works", {
  # Define var
  val_log <- validationLog$new()
  val_visible <- editVisible$new()
  val_dat <- uploadDat$new()
  
  val_dat$temp_dat <- tst$sitdat

  # Test
  from_format_upload(
    data_name = "sitdat",
    val_log = val_log,
    val_visible = val_visible,
    val_dat = val_dat
  )

  expect_equal(
    val_log$msg,
    paste0(
      "Running checks on site metadata...\n\n\tChecking column names... OK",
      "\n\tChecking all required columns are present... OK",
      "\n\tChecking for missing latitude or longitude values... OK",
      "\n\tChecking for non-numeric values in latitude... OK",
      "\n\tChecking for non-numeric values in longitude... OK",
      "\n\tChecking for positive values in longitude... OK",
      "\n\tChecking for missing entries for Monitoring Location ID... OK",
      "\n\nAll checks passed!"
    )
  )
  expect_equal(val_log$msg, val_dat$msg)
  expect_false(val_visible$sitdat)
  expect_equal(val_dat$dat, tst$sitdat)
  expect_equal(val_dat$raw_dat, NULL)
})

test_that("detect_wrong_file works", {
  dat_results <- data.frame(
    "Activity Type" = NA,
    "Characteristic Name" = NA,
    "Result Value" = NA,
    check.names = FALSE
  )

  dat_nonsense <- data.frame(
    "foo" = NA,
    "bar" = NA
  )

  expect_null(
    detect_wrong_file(raw_df = NULL, data_name = "resdat")
  )
  expect_null(
    detect_wrong_file(raw_df = dat_results, data_name = "resdat")
  )
  expect_equal(
    detect_wrong_file(raw_df = dat_nonsense, data_name = "resdat"),
    "Error: Did you upload the wrong file? The column names do not match the expected format."
  )
  expect_equal(
    detect_wrong_file(raw_df = dat_results, data_name = "sitdat"),
    "Error: Did you upload the wrong file? This looks like it may be Results data."
  )
})

test_that("fl_status works", {
  expect_equal(
    fl_status(TRUE, NULL, NULL),
    HTML("<span style='color:#00A4CF'>Using test data</span>")
  )
  expect_equal(
    fl_status(FALSE, NULL, NULL),
    HTML("No file uploaded")
  )
  expect_equal(
    fl_status(FALSE, "foo", NULL),
    HTML("<span style='color:#f54242'>Error loading</span>")
  )
  expect_equal(
    fl_status(FALSE, NULL, "bar"),
    HTML("<span style='color:#64C147'>Loaded from format converter</span>")
  )
  expect_equal(
    fl_status(FALSE, "foo", "bar"),
    HTML("<span style='color:#64C147'>Data loaded</span>")
  )
})

test_that("format_log works", {
  expect_equal(
    format_log("foo\nbar"),
    div(HTML("foo<br>bar"))
  )

  # Check R6
  val_log <- validationLog$new()
  val_log$msg <- "foo\nbar"

  expect_equal(
    format_log(val_log$msg),
    div(HTML("foo<br>bar"))
  )
})

test_that("write_frecom_xlsx writes a file readMWRfrecom can read", {
  frecompth <- system.file(
    "extdata/ExampleDQOFrequencyCompleteness.xlsx",
    package = "MassWateR"
  )
  frecomdat <- MassWateR::readMWRfrecom(frecompth, runchk = FALSE)

  pth <- tempfile(fileext = ".xlsx")
  write_frecom_xlsx(frecomdat, pth)

  # Use suppressWarnings else get 38 warnings for coercing text to numeric
  out <- suppressWarnings(suppressMessages(MassWateR::readMWRfrecom(pth)))
  expect_equal(
    as.data.frame(out),
    as.data.frame(frecomdat),
    ignore_attr = TRUE
  )
})

test_that("results upload matches the package reader and keeps the failed input for repairs", {
  workbook <- system.file("extdata", "ExampleResults.xlsx", package = "MassWateR")
  expect_identical(suppressMessages(read_upload_results(workbook)),
    suppressMessages(MassWateR::readMWRresults(workbook)))

  invalid <- tempfile(fileext = ".xlsx")
  on.exit(unlink(invalid))
  original <- data.frame(
    `Result Value` = 1, `Activity Type` = "Sample-Routine", `Activity Start Date` = as.Date("2026-12-01"),
    check.names = FALSE
  )
  writexl::write_xlsx(original, invalid)
  parsed <- read_results_cells(invalid)
  reads <- 0L
  testthat::local_mocked_bindings(read_results_cells = function(path) {
    reads <<- reads + 1L
    parsed
  })
  result <- uploadDat$new()
  visibility <- editVisible$new()
  fl_upload(invalid, read_upload_results, "resdat", validationLog$new(), visibility, result)
  expect_identical(reads, 1L)
  expect_null(result$dat)
  expect_true(visibility$resdat)
  expect_equal(result$raw_dat, dplyr::mutate(parsed, dplyr::across(dplyr::everything(), as.character)))
})

test_that("write_results_review works from a file path or a data frame", {
  workbook <- system.file("extdata", "ExampleResults.xlsx", package = "MassWateR")
  from_path <- tempfile(fileext = ".xlsx")
  from_df <- tempfile(fileext = ".xlsx")
  on.exit(unlink(c(from_path, from_df)))

  suppressMessages(write_results_review(workbook, from_path))
  path_review <- readxl::read_excel(from_path)
  expect_true("Characteristic Name" %in% names(path_review))

  # a data frame, as the format converter returns, gives the same review as
  # the file it came from (issue #16)
  df <- readxl::read_excel(workbook, na = c("NA", "na", ""), guess_max = 1e5)
  suppressMessages(write_results_review(df, from_df))
  expect_equal(readxl::read_excel(from_df), path_review)
})

test_that("check_param works", {
  df <- data.frame(
    bad_param = c("pH", "DO", "hewwo", "Ortho P"),
    good_param = c("pH", "DO", "POP", "Ortho P")
  )
  
  expect_equal(
    check_param(df, "good_param"),
    df
  )
  
  expect_error(
    check_param(df, "bad_param"),
    regexp = paste0(
      "Checking bad_param formats...",
      "\n\tbad_param not included in approved parameters: hewwo in row"
    )
  )
})
