detect_wrong_file <- function(raw_df, data_name) {
  if (is.null(raw_df)) {
    return(NULL)
  }
  cols <- names(raw_df)
  if (any(file_signatures[[data_name]] %in% cols)) {
    return(NULL)
  }
  matches <- sapply(file_signatures, function(sigs) sum(sigs %in% cols))
  best_count <- max(matches)
  if (best_count == 0) {
    return(
      "Error: Did you upload the wrong file? The column names do not match the expected format."
    )
  }
  best <- names(which.max(matches))
  paste0(
    "Error: Did you upload the wrong file? This looks like it may be ",
    file_labels[[best]], "."
  )
}

# Raw read functions for each file type - mirrors the Excel import step of readMWR* without checks
read_results_cells <- function(path) {
  suppressWarnings(readxl::read_excel(path, na = c("NA", "na", ""), guess_max = Inf))
}

# raw_read_fns -----
raw_read_fns <- list(
  resdat = function(path) {
    dplyr::mutate(read_results_cells(path), dplyr::across(dplyr::everything(), as.character))
  },
  accdat = function(path) {
    dat <- readxl::read_excel(path, na = c("NA", ""), col_types = "text")
    if ("Value Range" %in% names(dat)) {
      dat <- dplyr::mutate(
        dat, dplyr::across(-c(`Value Range`), ~ dplyr::na_if(.x, "na"))
      )
    }
    dat
  },
  frecomdat = function(path) {
    suppressMessages(
      readxl::read_excel(path,
        skip = 1, na = c("NA", "na", ""), col_types = "text"
      )
    ) |>
      dplyr::rename(`% Completeness` = `...7`)
  },
  sitdat = function(path) readxl::read_excel(path, na = c("NA", "na", "")),
  wqxdat = function(path) {
    suppressWarnings(readxl::read_excel(path,
      na = c("NA", "na", ""), col_types = "text"
    ))
  },
  censdat = function(path) readxl::read_excel(path, na = c("NA", "na", ""))
)

# Match the import types used by MassWateR::readMWRresults(). Keep the input
# available to the repair editor if validation fails, without opening Excel again.
read_upload_results <- function(path) {
  raw <- NULL
  tryCatch({
    raw <- read_results_cells(path) |>
      dplyr::mutate(dplyr::across(!dplyr::where(lubridate::is.POSIXct), as.character))
    formMWRresults(checkMWRresults(raw))
  }, error = function(e) {
    if (!is.null(raw)) {
      e$repair_data <- dplyr::mutate(raw, dplyr::across(dplyr::where(lubridate::is.POSIXct), as.character))
    }
    class(e) <- c("masswater_results_input_error", class(e))
    stop(e)
  })
}

# Retry functions: run check + format on an edited data frame from the repair editor
# retry_fns ----
retry_fns <- list(
  resdat = function(df, ignore_par) {
    if (
      "Activity Start Date" %in% names(df) &&
        !lubridate::is.POSIXct(df$`Activity Start Date`)
    ) {
      df$`Activity Start Date` <- as.POSIXct(
        as.character(df$`Activity Start Date`)
      )
    }
    formMWRresults(checkMWRresults(df, warn = TRUE)) |>
      check_param("Characteristic Name", ignore_par)
  },
  accdat = function(df, ignore_par) {
    formMWRacc(checkMWRacc(df, warn = TRUE)) |>
      check_param("Parameter", ignore_par)
  },
  frecomdat = function(df, ignore_par) {
    formMWRfrecom(checkMWRfrecom(df, warn = TRUE)) |>
      check_param("Parameter", ignore_par)
  },
  sitdat = function(df, ignore_par = NULL) checkMWRsites(df),
  wqxdat = function(df, ignore_par) {
    formMWRwqx(checkMWRwqx(df, warn = TRUE)) |>
      check_param("Parameter", ignore_par)
  },
  censdat = function(df, ignore_par) {
    formMWRcens(checkMWRcens(df, warn = TRUE)) |>
      check_param("Parameter", ignore_par)
  }
)

# upload_fns ----
upload_fns <- list(
  resdat = function(df, ignore_par) {
    read_upload_results(df) |>
      check_param("Characteristic Name", ignore_par)
  },
  accdat = function(df, ignore_par) {
    readMWRacc(df) |>
      check_param("Parameter", ignore_par)
  },
  frecomdat = function(df, ignore_par) {
    readMWRfrecom(df) |>
      check_param("Parameter", ignore_par)
  },
  sitdat = function(df, ignore_par = NULL) readMWRsites(df),
  wqxdat = function(df, ignore_par) {
    readMWRwqx(df) |>
      check_param("Parameter", ignore_par)
  },
  censdat = function(df, ignore_par) {
    readMWRcens(df) |>
      check_param("Parameter", ignore_par)
  }
)

#' File upload
#'
#' @description `fl_upload()` ...
#'
#' @param file Input file
#' @param read_function Read function
#' @param data_name String. Data name.
#' @param val_log R6 class. Must contain function catch_msg and variables msg,
#' edit_dat.
#' @param val_visible R6 class. Contains `TRUE` and `FALSE` values on whether to
#' show/hide the edit modal.
#' @param val_dat R6 class. Must contain variables raw_dat, dat.
#'
#' @noRd
fl_upload <- function(
  file, data_name, val_log, val_visible, val_dat
) {
  req(file)

  val_log$msg <- ""
  val_dat$raw_dat <- NULL
  val_visible[[data_name]] <- FALSE

  dat_path <- if (is.character(file)) file else file$datapath # for testing

  result <- tryCatch(
    {
      val_log$catch_msg(
        upload_fns[[data_name]](dat_path, val_visible$ignore_par)
      )
    },
    error = function(e) {
      raw <- if (inherits(e, "masswater_results_input_error")) {
        e$repair_data
      } else {
        tryCatch(raw_read_fns[[data_name]](dat_path), error = function(e2) NULL)
      }
      wrong_file_msg <- detect_wrong_file(raw, data_name)
      if (!is.null(wrong_file_msg)) {
        val_log$msg <- wrong_file_msg
      } else {
        val_log$msg <- paste0("Error in ", data_name, ": ", e$message)
        val_dat$raw_dat <- raw
        val_visible[[data_name]] <- !is.null(raw)
      }
      NULL
    }
  )

  val_dat$dat <- result
  val_dat$msg <- val_log$msg
}

#' Results review spreadsheet
#'
#' @description `write_results_review()` writes a spreadsheet of the unique
#' values in each results column, using [MassWateR::readMWRresultsview()].
#'
#' @param src Path to a results xlsx file, or a results data frame such as the
#' output of the format converter. A data frame is first written to a temporary
#' xlsx, because `readMWRresultsview()` only reads from a file.
#' @param file String. Path of the xlsx file to write.
#'
#' @noRd
write_results_review <- function(src, file) {
  tmp_dir <- tempfile("resultsview_")
  dir.create(tmp_dir)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  respth <- src
  if (is.data.frame(src)) {
    respth <- file.path(tmp_dir, "results.xlsx")
    writexl::write_xlsx(src, respth)
  }

  # readMWRresultsview() always writes a .csv regardless of the extension in
  # output_file, so re-save it as a real .xlsx
  readMWRresultsview(
    respth = respth,
    output_dir = tmp_dir,
    output_file = "resultsview.csv"
  )

  dat <- utils::read.csv(
    file.path(tmp_dir, "resultsview.csv"),
    check.names = FALSE
  )
  writexl::write_xlsx(dat, path = file)
}

#' From format upload
#'
#' @description `from_format_upload()` ...
#'
#' @param df Dataframe
#' @param retry_fn Function
#' @param data_name String. Data name.
#' @param val_log R6 class. Must contain function catch_msg and variables msg,
#' edit_dat.
#' @param val_visible R6 class. `TRUE` and `FALSE` values indicate whether to 
#' show/hide the edits for each var
#' @param val_dat R6 class. Must contain variables `raw_dat`, `dat`
#'
#' @noRd
from_format_upload <- function(data_name, val_log, val_visible, val_dat) {
  val_log$msg <- ""
  val_dat$raw_dat <- NULL
  val_visible[[data_name]] <- FALSE
  
  df <- val_dat$temp_dat
  ignore_par <- if (data_name == "sitdat") NULL else val_visible$ignore_par

  result <- tryCatch(
    {
      val_log$catch_msg(retry_fns[[data_name]](df, ignore_par))
    },
    error = function(e) {
      val_log$msg <- paste0("Error processing ", data_name, ": ", e$message)
      val_dat$raw_dat <- val_dat$temp_dat
      val_visible[[data_name]] <- TRUE
      NULL
    }
  )

  val_dat$dat <- result
  val_dat$msg <- val_log$msg
}

#' File status
#'
#' @description `fl_status` is a helper function to print file upload status in
#' cards.
#'
#' @param tester Boolean. If using test data, set to `TRUE`.
#' @param file_input Input data. Set to `NULL` if no data uploaded.
#' @param data_state String or dataframe. Set to `NULL` if error uploading data.
#'
#' @return HTML message
#'
#' @noRd
fl_status <- function(tester, file_input, data_state) {
  msg <- if (tester) {
    "<span style='color:#00A4CF'>Using test data</span>"
  } else if (is.null(file_input) && is.null(data_state)) {
    "No file uploaded"
  } else if (is.null(data_state)) {
    "<span style='color:#f54242'>Error loading</span>"
  } else if (is.null(file_input)) {
    "<span style='color:#64C147'>Loaded from format converter</span>"
  } else {
    "<span style='color:#64C147'>Data loaded</span>"
  }

  HTML(msg)
}

#' Format validation log
#'
#' @description `format_log()` formats a validation log as an HTML format.
#'
#' @param msg String. Input message.
#'
#' @return HTML message
#'
#' @noRd
format_log <- function(msg) {
  if (nchar(trimws(msg)) == 0) {
    return(NULL)
  }
  msg <- gsub("\033\\[[0-9;]*[mGKHFABCDJK]", "", msg) # strip ANSI codes
  lines <- strsplit(msg, "\n")[[1]]
  lines <- lines[nchar(trimws(lines)) > 0]
  div(HTML(paste(lines, collapse = "<br>")))
}

#' Write frequency and completeness data to Excel
#'
#' @description `write_frecom_xlsx()` writes the DQO frequency and completeness
#' data in the layout of the MassWateR template, so the file can be uploaded
#' again. The template has a two-row header, with "Frequency %" and
#' "Completeness %" above the column names and no name for the completeness
#' column. A plain export would flatten this and fail `readMWRfrecom()`.
#'
#' @param frecomdat Dataframe. Frequency and completeness data as returned by
#' `MassWateR::readMWRfrecom()`.
#' @param path String. Path to the output .xlsx file.
#'
#' @return The path to the file, invisibly.
#'
#' @noRd
write_frecom_xlsx <- function(frecomdat, path) {
  ncl <- ncol(frecomdat)
  cmp <- which(names(frecomdat) == "% Completeness")

  hdr1 <- rep(NA_character_, ncl)
  hdr1[2] <- "Frequency %"
  hdr1[cmp] <- "Completeness %"

  hdr2 <- names(frecomdat)
  hdr2[cmp] <- NA_character_

  body <- as.data.frame(
    lapply(frecomdat, function(x) ifelse(is.na(x), NA_character_, as.character(x)))
  )
  out <- rbind(hdr1, hdr2, as.matrix(body))
  out <- as.data.frame(out)

  writexl::write_xlsx(out, path, col_names = FALSE)
  invisible(path)
}

#' Check parameter names
#'
#' @description `check_param()` checks if the parameters in a target column are
#' accepted by MassWateR.
#'
#' @param .data Dataframe.
#' @param col_name String. Column name.
#' @param ignore_par String or list. Parameters to exclude from check. Default
#' value `NULL`.
#'
#' @return Either dataframe or error message.
#'
#' @noRd
check_param <- function(.data, col_name, ignore_par = NULL) {
  in_par <- unique(.data[[col_name]])
  ok_par <- c(mwr_param, ignore_par)
  bad_par <- setdiff(in_par, ok_par)
  bad_par <- bad_par[!is.na(bad_par)]
  
  if (length(bad_par) > 0) {
    rws <- which(.data[[col_name]] %in% bad_par)

    stop(
      "\tChecking ", col_name, " formats...\n\t", col_name, 
      " not included in approved parameters: ", paste(bad_par, collapse = "; "), 
      " in row(s) ", paste(rws, collapse = ", "),
      call. = FALSE
    )
  }

  .data
}
