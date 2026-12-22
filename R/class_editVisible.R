editVisible <- R6::R6Class(
  "editVisible",
  public = list(
    resdat = FALSE,
    accdat = FALSE,
    frecomdat = FALSE,
    sitdat = FALSE,
    wqxdat = FALSE,
    censdat = FALSE,
    ignore_par = NULL,
    update_ignore_par = function(par) {
      self$ignore_par <- unique(c(self$ignore_par, par))
    },
    initialize = function(
      resdat = FALSE, accdat = FALSE, frecomdat = FALSE, sitdat = FALSE,
      wqxdat = FALSE, censdat = FALSE, ignore_par = NULL
    ) {
      self$resdat <- resdat
      self$accdat <- accdat
      self$frecomdat <- frecomdat
      self$sitdat <- sitdat
      self$wqxdat <- wqxdat
      self$censdat <- censdat
      self$ignore_par <- ignore_par
    }
  )
)
