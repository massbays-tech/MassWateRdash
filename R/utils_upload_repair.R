#' Check for column errors
#'
#' @description `is_column_error()` checks if the validation message contains
#' any warnings for missing or misnamed columns.
#'
#' @param msg String. Validation message.
#'
#' @return Boolean. If any column name warning(s) detected, returns `TRUE`,
#' else returns `FALSE`.
#'
#' @noRd
is_column_error <- function(msg) {
  if (is.null(msg) || nchar(trimws(msg)) == 0) {
    return(FALSE)
  }
  grepl("correct the column names|Missing the following columns", msg)
}

#' Parse problem rows
#'
#' @description `parse_problem_rows()` parses the listed row indices from a
#' validation message.
#'
#' @param msg String. Validation message.
#'
#' @return List or integer containing row numbers.
#'
#' @noRd
parse_problem_rows <- function(msg) {
  if (is.null(msg) || nchar(trimws(msg)) == 0) {
    return(integer(0))
  }
  msg <- gsub("\033\\[[0-9;]*[mGKHFABCDJK]", "", msg)
  hits <- regmatches(
    msg, gregexpr("row\\(s\\):?\\s+([0-9, ]+)", msg, perl = TRUE)
  )[[1]]
  if (length(hits) == 0) {
    return(integer(0))
  }
  nums <- gsub("row\\(s\\):?\\s+", "", hits)
  rows <- suppressWarnings(as.integer(unlist(strsplit(nums, "[, ]+"))))
  rows <- unique(rows[!is.na(rows)])

  # Very long messages get truncated - check if final number was truncated
  len_rows <- length(rows)
  if (len_rows > 1 && rows[len_rows] < rows[len_rows - 1]) {
    rows <- rows[1:len_rows - 1]
  }

  sort(rows)
}

# Parse column indices and a column->row cell map from a validation message.
# col_indices: 1-based positions flagged via "(column N)" — for header highlighting.
# cell_map:    named list col_name -> row_indices for cell-level highlighting.
#   Pattern A: "ColName (row(s) N, M)" explicit pairing (frecomdat/accdat style).
#   Pattern B: a known column name appears in the same line as "row(s) N".
parse_error_locations <- function(msg, col_names = NULL) {
  empty <- list(col_indices = integer(0), cell_map = list())
  if (is.null(msg) || nchar(trimws(msg)) == 0) {
    return(empty)
  }
  msg <- gsub("\033\\[[0-9;]*[mGKHFABCDJK]", "", msg)

  col_idx_hits <- regmatches(
    msg, gregexpr("\\(column (\\d+)\\)", msg, perl = TRUE)
  )[[1]]
  col_indices <- suppressWarnings(
    as.integer(gsub("[^0-9]", "", col_idx_hits))
  ) |>
    unique() |>
    sort()
  col_indices <- col_indices[!is.na(col_indices)]

  cell_map <- list()

  for (ln in strsplit(msg, "\n")[[1]]) {
    if (!grepl("row\\(s\\)", ln)) {
      next
    }

    pA <- regmatches(
      ln,
      gregexpr("([^,\n]+?)\\s+\\(row\\(s\\):?\\s+[\\d, ]+\\)", ln, perl = TRUE)
    )[[1]]
    if (length(pA) > 0) {
      for (hit in pA) {
        col_nm <- trimws(sub("\\s*\\(row\\(s\\).*", "", hit))
        rows_str <- regmatches(
          hit, regexpr("row\\(s\\):?\\s+[\\d, ]+", hit, perl = TRUE)
        )
        rows <- sort(unique(suppressWarnings(as.integer(
          unlist(strsplit(gsub("row\\(s\\):?\\s+", "", rows_str), "[, ]+"))
        ))))
        rows <- rows[!is.na(rows)]
        if (nchar(col_nm) > 0 && length(rows) > 0) {
          cell_map[[col_nm]] <- sort(unique(c(cell_map[[col_nm]], rows)))
        }
      }
      next
    }

    if (!is.null(col_names)) {
      rows_str <- regmatches(
        ln, gregexpr("row\\(s\\):?\\s+[\\d, ]+", ln, perl = TRUE)
      )[[1]]
      rows <- sort(unique(suppressWarnings(as.integer(
        unlist(strsplit(gsub("row\\(s\\):?\\s+", "", rows_str), "[, ]+"))
      ))))
      rows <- rows[!is.na(rows)]
      if (length(rows) > 0) {
        for (cn in col_names) {
          if (grepl(cn, ln, fixed = TRUE)) {
            cell_map[[cn]] <- sort(unique(c(cell_map[[cn]], rows)))
          }
        }
      }
    }
  }

  list(col_indices = col_indices, cell_map = cell_map)
}

# Parse repeat errors
parse_repeat_errors <- function(dat, locs) {
  target_col <- names(locs$cell_map)[1]
  new_col <- paste("Invalid", target_col)

  par_list <- c("Parameter", "Characteristic Name")
  col_list <- c(
    par_list, "uom", "Activity Depth/Height Unit", "Result Unit", 
    "Activity Type"
  )

  if (is.null(target_col) || !target_col %in% col_list) {
    return(NULL)
  }

  problem_rows <- locs$cell_map[[target_col]]
  chk <- target_col %in% par_list & length(problem_rows) > 0

  if (length(problem_rows) < 10 && !chk) {
    return(NULL)
  }

  dat <- dat[problem_rows, , drop = FALSE]
  ndat <- dat |>
    dplyr::filter(!is.na(.data[[target_col]])) |>
    dplyr::count(.data[[target_col]])

  if (max(ndat$n) < 5 && !chk) return(NULL)
  
  if (!chk) ndat <- dplyr::filter(ndat, .data$n > 1)

  ndat |>
    dplyr::rename(!!new_col := !!target_col, "Row Count" = "n") |>
    dplyr::mutate("Replace With" = NA, .before = "Row Count") |>
    dplyr::mutate("Accept" = FALSE, .before = "Replace With")
}

#' Generate list of suggested variables
#'
#' @description `list_vars()` generates a list of suggested variables for the
#' various dropdowns used in `mod_upload_repair_row`.
#'
#' @param var_suggest List or string. Suggested variable names.
#' @param var_other List or string. Variables actually present in column.
#' Default value `NA`. `NA` values excluded from final list.
#'
#' @return List of variables suggested by MassWateR and/or already present in
#' the target column.
#'
#' @noRd
list_vars <- function(var_suggest, var_other = NA) {
  x <- c(" ", var_suggest, sort(var_other))
  unique(x)
}

#' Update column names
#'
#' @description `update_hot_col()` parses an edited table containing column
#' names and updates the column names for `raw_dat`.
#'
#' @param .data Dataframe. Edited table containing updated column names.
#' @param raw_dat Dataframe containing raw data. This is the table that will be
#' updated.
#'
#' @return Updated data frame with new column names.
#'
#' @noRd
update_hot_col <- function(.data, raw_dat) {
  df_col <- .data |>
    dplyr::filter(
      .data[["Delete Column"]] == TRUE | .data[["New Column Name"]] != " "
    )

  if (nrow(df_col) == 0) {
    return(raw_dat)
  }

  df_del <- df_col |>
    dplyr::filter(.data[["Delete Column"]] == TRUE) |>
    dplyr::pull(.data[["Invalid Column Name"]])

  if (length(df_del) > 0) {
    raw_dat <- dplyr::select(raw_dat, !dplyr::any_of(df_del))
  }

  df_rename <- dplyr::filter(df_col, .data[["Delete Column"]] == FALSE)

  if (nrow(df_rename) == 0) {
    return(raw_dat)
  }

  wqformat::rename_col(
    raw_dat,
    df_rename[["Invalid Column Name"]],
    df_rename[["New Column Name"]]
  )
}

#' Update Variables
#'
#' @description `update_hot_var()` parses an edited table containing variable
#' name substitutions and updates the variables in `raw_dat`.
#'
#' @param .data Dataframe. Edited table containing replacement variables. Must
#' include the columns "Delete Rows", "Invalid [...]", and "Replace With".
#' @param raw_dat Dataframe containing raw data. This is the table that will be
#' updated.
#' @param val_visible R6 class. 
#'
#' @return Updated dataframe. Updated variables are either updated or removed.
#' If no changes can be made, returns `NULL`.
#'
#' @noRd
update_hot_var <- function(.data, raw_dat, val_visible) {
  # Define variables
  dat_var <- as.data.frame(.data) # Bug fix
  old_col <- colnames(dat_var)[1]
  target_col <- gsub("Invalid ", "", old_col)
  
  accept_var <- dplyr::filter(dat_var, .data$Accept == TRUE)
  
  if (nrow(accept_var) > 0) {
    accept_var <- accept_var[, old_col]
    val_visible$update_ignore_par(accept_var)
  }
  
  dat_var <- dat_var |>  
    dplyr::filter(.data[["Replace With"]] != " ", .data$Accept == FALSE)

  if (nrow(dat_var) == 0) {
    return(raw_dat)
  }

  old_var <- dat_var[, old_col]
  new_var <- dat_var[, "Replace With"]

  wqformat::update_var(raw_dat, target_col, old_var, new_var)
}

#' Update Rows
#'
#' @description `update_hot_rows()` parses an edited table containing substitute
#' rows and update `raw_dat`.
#'
#' @param .data Dataframe.
#'
#' @return Updated dataframe.
#'
#' @noRd
update_hot_rows <- function(.data) {
  dat <- .data |>
    dplyr::select(!dplyr::any_of(c("ID", "bad_row")))

  # Drop blank rows
  dat[!apply(is.na(dat) | dat == "" | dat == FALSE, 1, all), ]
}

# Handle retry after user edits in the repair editor
# .data -- edited_df from previous function, but pipeable
handle_retry <- function(.data, data_name, val_log, val_visible, val_dat) {
  val_log$msg <- ""
  edited_df <- .data
  ignore_par <- if (data_name == "sitdat") NULL else val_visible$ignore_par

  # Persist edits into raw_data_states so they survive a failed retry and the
  # re-rendered table reflects the user's work on the next round of checks
  val_dat$raw_dat <- edited_df

  result <- tryCatch(
    {
      val_log$catch_msg(retry_fns[[data_name]](edited_df, ignore_par))
    },
    error = function(e) {
      val_log$msg <- paste0("Error in ", data_name, ": ", e$message)
      NULL
    }
  )

  val_dat$dat <- result
  val_dat$msg <- val_log$msg

  if (!is.null(result)) {
    val_visible[[data_name]] <- FALSE
    val_dat$raw_dat <- NULL
  }
}
