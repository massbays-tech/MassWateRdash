uploadDat <- R6::R6Class(
  "uploadDat",
  public = list(
    raw_dat = NULL,
    dat = NULL,
    msg = "",
    initialize = function(raw_dat = NULL, dat = NULL, msg = "") {
      self$raw_dat <- raw_dat
      self$dat <- dat
      self$msg <- msg
    }
  )
)

formatDat <- R6::R6Class(
  "formatDat",
  public = list(
    in_format = "masswater",
    custom_format = NULL,
    raw_dat = NULL,
    dat = NULL,
    msg = "",
    initialize = function(
      in_format = "masswater", custom_format = NULL, raw_dat = NULL, dat = NULL
    ) {
      self$in_format <- in_format
      self$custom_format <- custom_format
      self$raw_dat <- raw_dat
      self$dat <- dat
    }
  )
)
