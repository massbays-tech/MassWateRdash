#' Parse custom format
#'
#' @description `parse_format()` uploads a sheet from a custom conversion
#' excel table. It runs the sheet through a few checks and converts the data to
#' a named list.
#'
#' @param .data Input excel file
#' @param sheet_name String or numeric. Name or position of excel sheet. 
#'
#' @return Named list. List is composed of old variables, with the new variables 
#' as names. If no valid entries found, returns `NULL`.
#'
#' @noRd
parse_format <- function(.data, sheet_name) {
  msg <- paste0("\tGenerating conversion table for ", sheet_name, "... ")
  dat <- readxl::read_excel(
    .data,
    sheet = sheet_name,
    col_types = "text",
    na = c("NA", "na", "")
  ) |>
    dplyr::select("MassWateR", "Custom") |>
    dplyr::filter(
      !is.na(.data$MassWateR),
      !is.na(.data$Custom)
    )
  
  if (nrow(dat) == 0) {
    message(msg, "no data")
    return(NULL)
  }
  
  message(msg, "ok")
  out <- dat$Custom
  names(out) <- dat$MassWateR
  
  out
}

#' Rename variables in column
#'
#' @description `try_rename()` is a helper function for `convert_results()`
#' that renames the variables in a column.
#'
#' @param .data Input dataframe
#' @param col_name Column name.
#' @param var_names Named vector. Vector should consist of old variable names,
#' with vector names set to equivalent new variable name.
#'
#' @return Updated dataframe. If `var_names` is `NA` or `NULL`, the original
#' dataframe is returned.
#'
#' @noRd
try_rename <- function(.data, col_name, var_names) {
  if (is.null(var_names)) {
    return(.data)
  }
  
  message("\tRenamed ", col_name, " variables")
  
  new_var <- names(var_names)
  old_var <- unname(var_names)
  
  .data |>
    wqformat::update_var(col_name, old_var, new_var)
}

#' Upload custom result format
#'
#' @description `custom_result_format()` reads all of the sheets in an excel
#' file containing custom conversion tables for result data. 
#'
#' @param .data Uploaded excel file
#'
#' @return List of column and variable name substitutions.
#'
#' @noRd
custom_result_format <- function(.data) {
  req(.data)
  
  in_dat <- .data$datapath

  message("Uploading custom result format...\n")
  col_result <- parse_format(in_dat, "Column Names")
  var_parameter <- parse_format(in_dat, "Parameters")
  var_unit <- parse_format(in_dat, "Units")
  var_qualifier <- parse_format(in_dat, "Qualifiers")
  var_activity <- parse_format(in_dat, "Activity Types")

  # Check - allow custom result format?
  all_val <- c(
    col_result, var_parameter, var_unit, var_qualifier, var_activity
  )
  if (is.null(all_val)) {
    stop("Blank file")
  }

  message("\nDone")
  list(
    col_name = col_result,
    param = var_parameter,
    param_unit = var_unit,
    qualifier = var_qualifier,
    activity = var_activity
  )
}

#' Upload custom site format
#'
#' @description `custom_site_format()` reads in an excel file containing a 
#' custom lookup table for site column names. 
#'
#' @param .data Uploaded excel file
#'
#' @return List of column name substitutions. 
#'
#' @noRd
custom_site_format <- function(.data) {
  in_dat <- .data$datapath

  message("Uploading custom site format...\n")
  site_col <- parse_format(in_dat, "Column Names")

  # Check - allow custom result format?
  if (is.null(site_col)) {
    stop("Blank file")
  }

  message("\nDone")
  site_col
}

#' Upload custom format
#'
#' @description `upload_custom_format()` 
#'
#' @param file Input file
#' @param read_function Function used to process data.
#' @param data_name String. Data name. Options: `resdat`, `sitdat`.
#' @param val_log R6 class. Pre-initialized R6 class `validationLog`.
#' @param val_format R6 class. Pre-initialized R6 class `formatDat`
#'
#' @return Updated R6 variables in `val_log` and `val_dat`.
#'
#' @noRd
upload_custom_format <- function(
    file, read_function, data_name, val_log, val_format
  ) {
  val_log$msg <- "Uploading custom format..."
  
  result <- tryCatch(
    {
      val_log$catch_msg(read_function(file))
    },
    error = function(e) {
      val_log$msg <- paste("Error:", e$message)
      NULL
    }
  )
  
  val_format[[data_name]] <- result
}

#' Convert custom results to MassWateR format
#'
#' @description `format_custom_results()` converts input data from a custom
#' format to MassWateR by renaming columns and key variables.
#'
#' @param .data Dataframe
#' @param var_list List containing the following variables: col_name, param,
#' param_unit, qualifier, activity. Each variable is a named list containing old
#' and new variable names.
#' @param date_format String. Date format. Uses the same formatting as
#' [lubridate::parse_date_time()]. Default value "m/d/Y".
#' @param is_wide Boolean. If dataset is wide (eg parameters are spread across
#' multiple columns), set to `TRUE`. Default `FALSE`.
#'
#' @return Updated dataframe that has been formatted for MassWateR
#'
#' @noRd
format_custom_results <- function(
    .data, var_list, date_format = "m/d/Y", is_wide = FALSE
) {
  dat <- .data
  
  mwr_col <- c(
    "Monitoring Location ID", "Activity Type", "Activity Start Date",
    "Activity Start Time", "Activity Depth/Height Measure",
    "Activity Depth/Height Unit", "Activity Relative Depth Name",
    "Characteristic Name", "Result Value", "Result Unit",
    "Quantitation Limit", "QC Reference Value", "Result Measure Qualifier",
    "Result Attribute", "Sample Collection Method ID", "Project ID",
    "Local Record ID", "Result Comment"
  )
  
  message("Reformatting data...")
  
  # Update columns
  col_names <- var_list$col_name
  if (!is.null(col_names)) {
    message("\tRenaming columns")
    dat <- dat |>
      wqformat::rename_col(col_names, names(col_names))
  }
  
  if (is_wide) {
    message("\tPivoting table to long")
    pivot_col <- setdiff(colnames(dat), mwr_col)
    
    dat <- wqformat::wide_param_to_long(
      dat,
      col_list = pivot_col,
      param_col = "Characteristic Name",
      result_col = "Result Value",
      unit_col = "Result Unit"
    )
  }
  
  missing_col <- setdiff(mwr_col, colnames(dat))
  if (length(missing_col) > 0) {
    dat[missing_col] <- NA
    message("\tAdded ", length(missing_col), " missing columns")
  }
  
  # Update variables
  dat |>
    try_rename("Characteristic Name", var_list$param) |>
    try_rename("Result Unit", var_list$param_unit) |>
    try_rename("Result Measure Qualifier", var_list$qualifier) |>
    try_rename("Activity Type", var_list$activity) |>
    wqformat::format_mwr_results(date_format)
}

#' Upload non-MassWateR result data
#'
#' @description `results_to_mwr()` uploads an excel file containing
#' result data and formats it for MassWateR.
#'
#' @param dat Path to excel file
#' @param in_format String. Way the input data is formatted.
#' @param val_format R6 class. Pre-initialize R6 class `formatDat`.
#'
#' @return Dataframe that has been formatted for MassWateR
#'
#' @noRd
results_to_mwr <- function(dat, in_format, val_format) {
  dat_path <- if (is.character(dat)) dat else dat$datapath # for testing
  
  dat <- readxl::read_excel(dat_path, na = c("NA", "na", "")) |>
    dplyr::mutate_if(function(x) !lubridate::is.POSIXct(x), as.character)
  
  message("Uploading result data... ok\n")

  # Drop blank rows
  dat <- dat[!apply(is.na(dat), 1, all), ]
  
  # Define variables
  custom_format <- val_format$resdat
  date_format <- val_format$date_format
  is_wide <- val_format$is_wide
  
  if (in_format == "masswater") {
    dat <- wqformat::format_mwr_results(dat, date_format)
  } else if (in_format == "custom") {
    dat <- format_custom_results(dat, custom_format, date_format, is_wide)
  } else {
    dat <- wqformat::format_results(dat, in_format, "masswater", date_format)
  }

  dat
}

#' Upload non-MassWateR site metadata
#'
#' @description `upload_custom_sites()` uploads an excel file containing site
#' metadata and formats it for MassWateR.
#'
#' @param dat Path to excel file
#' @param in_format String. Way the input data is formatted.
#' @param val_format R6 class. Pre-initialize R6 class `formatDat`.
#'
#' @return Dataframe that has been formatted for MassWateR
#'
#' @noRd
sites_to_mwr <- function(dat, in_format, val_format) {
  dat_path <- if (is.character(dat)) dat else dat$datapath # for testing
  
  dat <- readxl::read_excel(dat_path, na = c("NA", "na", "")) |>
    dplyr::mutate_if(function(x) !lubridate::is.POSIXct(x), as.character)

  message("Uploading site metadata... ok\n")

  # Drop blank rows
  dat <- dat[!apply(is.na(dat), 1, all), ]
  
  # Define variables
  custom_format <- val_format$sitdat

  # Convert format
  if (in_format == "custom") {
    dat <- wqformat::rename_col(dat, custom_format, names(custom_format))
    message("Renaming columns... ok\n\nDone")
  } else if (!in_format %in% c("masswater", "ri_dem")) {
    dat <- wqformat::format_sites(dat, in_format, "masswater")
  }

  dat
}

#' Upload non-MassWateR data
#'
#' @description `upload_custom_dat()` 
#'
#' @param file Input file
#' @param read_function Function used to process data.
#' @param data_name String. Data name.
#' @param val_log R6 class. Pre-initialized R6 class `validationLog`.
#' @param val_dat R6 class. Pre-initialized R6 class `uploadDat`
#' @param val_format R6 class. Pre-initialize R6 class `formatDat`.
#'
#' @return Updated R6 variables in `val_log` and `val_dat`.
#'
#' @noRd
upload_custom_dat <- function(
    file, in_format, read_function, val_log, val_dat, val_format
  ) {
  val_log$msg <- ""
  val_dat$raw_dat <- NULL
  
  result <- tryCatch(
    {
      val_log$catch_msg(read_function(file, in_format, val_format))
    },
    error = function(e) {
      val_log$msg <- paste("Error:", e$message)
      NULL
    }
  )
  
  val_dat$temp_dat <- result
}