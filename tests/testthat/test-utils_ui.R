test_that("dropdown works", {
  # Test default settings
  picker1 <- shinyWidgets::pickerInput(
    "foo",
    label = "Title",
    choices = c("a", "b", "c"),
    selected = c("a", "b", "c"),
    options = list(
      `actions-box` = TRUE,
      `selected-text-format` = "count > 1",
      `max-options` = NULL,
      container = "body"
    ),
    multiple = TRUE
  )

  expect_equal(
    dropdown(
      id = "foo",
      label = "Title",
      choices = c("c", "a", "b")
    ),
    picker1
  )

  # Test - named variables, single selection, decreasing
  choices <- c("Struthio casuarius", "Arctictis binturong", "Orycteropus afer")
  names(choices) <- c("Cassowary", "Binturong", "Aardvark")

  picker2 <- shinyWidgets::pickerInput(
    "foo",
    label = "Title",
    choices = choices,
    selected = "Struthio casuarius",
    options = list(
      `actions-box` = FALSE,
      `selected-text-format` = "count > 1",
      `max-options` = NULL,
      container = "body"
    ),
    multiple = FALSE
  )

  expect_equal(
    dropdown(
      id = "foo",
      label = "Title",
      choices = c(
        "Arctictis binturong", "Orycteropus afer", "Struthio casuarius"
      ),
      choice_names = c("Binturong", "Aardvark", "Cassowary"),
      decreasing = TRUE,
      multiple = FALSE
    ),
    picker2
  )

  # Test - not sorted, max options
  picker3 <- shinyWidgets::pickerInput(
    "foo",
    label = "Title",
    choices = c("c", "a", "b"),
    selected = "c",
    options = list(
      `actions-box` = FALSE,
      `selected-text-format` = "count > 1",
      `max-options` = 2,
      container = "body"
    ),
    multiple = TRUE
  )

  expect_equal(
    dropdown(
      id = "foo",
      label = "Title",
      choices = c("c", "a", "b"),
      sorted = FALSE,
      max_options = 2
    ),
    picker3
  )
})

test_that("dl_btn works", {
  expect_snapshot(
    dl_btn("foo", "Download")
  )
  expect_snapshot(
    dl_btn("foo", "Download", block = FALSE, size = "sm")
  )

  # Check error handling
  expect_equal(
    dl_btn("foo", "Download"),
    dl_btn("foo", "Download", size = "foofy")
  )
})

test_that("help_markdown renders every help page without warnings and keeps image links (issue #26)", {
  pths <- c(
    app_sys("app/www/overview.md"),
    list.files(app_sys("app/www/help"), pattern = "\\.md$", full.names = TRUE)
  )
  expect_length(pths, 6)

  for (pth in pths) {
    expect_no_warning(help_markdown(pth))
  }

  # the workflow diagram is served from the toimg resource path, not embedded
  html <- as.character(help_markdown(app_sys("app/www/help/upload.md")))
  expect_match(html, 'src="toimg/help/workflow.png"', fixed = TRUE)
  expect_no_match(html, "data:image", fixed = TRUE)
})
