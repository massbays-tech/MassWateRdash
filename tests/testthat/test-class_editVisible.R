test_that("ignore_par, update_ignore_par work", {
  val <- editVisible$new()
  expect_null(val$par_list)
  
  val$ignore_par <- c("foo", "foo")
  expect_equal(val$ignore_par, c("foo", "foo"))
  
  val$update_ignore_par(c("bar", "foofy", "bar"))
  expect_equal(val$ignore_par, c("foo", "bar", "foofy"))
})
