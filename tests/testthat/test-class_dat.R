test_that("uploadDat works", {
  val_dat <- uploadDat$new()
  
  df_test <- data.frame(
    foo = c("A", "B", "C"),
    bar = c(1, 2, 3)
  )
  
  # Test - default values
  expect_null(val_dat$temp_dat)
  expect_null(val_dat$raw_dat)
  expect_null(val_dat$dat)
  expect_equal(val_dat$msg, "")
  
  # Test - assigned values
  val_dat$temp_dat <- df_test
  expect_equal(val_dat$temp_dat, df_test)
  val_dat$raw_dat <- df_test
  expect_equal(val_dat$raw_dat, df_test)
  val_dat$dat <- df_test
  expect_equal(val_dat$dat, df_test)
  val_dat$msg <- "hewwo"
  expect_equal(val_dat$msg, "hewwo")
})

test_that("formatDat initiation works", {
  val_dat <- formatDat$new()
  
  test_list <- c("A", "B", "C")
  names(test_list) <- c("foo", "bar", "foofy")
  
  meta_test_list <- list(
    "superb" = test_list,
    "owl" = test_list
  )
  
  # Test - default values
  expect_null(val_dat$resdat)
  expect_null(val_dat$sitdat)
  expect_false(val_dat$is_wide)
  expect_equal(val_dat$date_format, "m/d/Y")
  
  # Test - assigned values
  val_dat$resdat <- meta_test_list
  expect_equal(val_dat$resdat, meta_test_list)
  val_dat$sitdat <- test_list
  expect_equal(val_dat$sitdat, test_list)
  val_dat$is_wide <- TRUE
  expect_true(val_dat$is_wide)
  val_dat$date_format <- "Y/m/d H:M"
  expect_equal(val_dat$date_format, "Y/m/d H:M")
})
