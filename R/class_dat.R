uploadDat <- R6::R6Class(
  "uploadDat",
  public = list(
    temp_dat = NULL,
    raw_dat = NULL,
    dat = NULL,
    msg = "",
    initialize = function(
      temp_dat = NULL, raw_dat = NULL, dat = NULL, msg = ""
    ) {
      self$temp_dat <- temp_dat
      self$raw_dat <- raw_dat
      self$dat <- dat
      self$msg <- msg
    }
  )
)

formatDat <- R6::R6Class(
  "formatDat",
  public = list(
    resdat = NULL,
    sitdat = NULL,
    is_wide = FALSE,
    date_format = "m/d/Y",
    initialize = function(
      resdat = NULL, sitdat = NULL, is_wide = FALSE, date_format = "m/d/Y"
    ) {
      self$resdat <- resdat
      self$sitdat <- sitdat
      self$is_wide <- is_wide
      self$date_format <- date_format
    }
  )
)

extraParam <- R6::R6Class(
  "extraParam",
  public = list(
    par_list = NULL,
    initialize = function(par_list = NULL) {
      self$par_list <- NULL
    }
  )
)