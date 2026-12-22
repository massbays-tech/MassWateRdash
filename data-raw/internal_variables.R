# Distinct columns unique to each file type - used to detect wrong-file uploads
file_signatures <- list(
  resdat = c("Activity Type", "Characteristic Name", "Result Value"),
  accdat = c("Value Range", "MDL"),
  frecomdat = c("% Completeness"),
  sitdat = c("Monitoring Location Latitude", "Monitoring Location Longitude"),
  wqxdat = c("Sampling Method Context", "Analytical Method Context"),
  censdat = c("Parameter", "Missed and Censored Records")
)

file_labels <- c(
  resdat = "Results data",
  accdat = "DQO Accuracy data",
  frecomdat = "DQO Frequency & Completeness data",
  sitdat = "Site data",
  wqxdat = "WQX metadata",
  censdat = "Censored data"
)

file_columns <- list(
  resdat = c(
    "Monitoring Location ID", "Activity Type", "Activity Start Date",
    "Activity Start Time", "Activity Depth/Height Measure",
    "Activity Depth/Height Unit", "Activity Relative Depth Name",
    "Characteristic Name", "Result Value", "Result Unit", "Quantitation Limit",
    "QC Reference Value	Result Measure Qualifier", "Result Attribute",
    "Sample Collection Method ID", "Project ID", "Local Record ID",
    "Result Comment"
  ),
  accdat = c(
    "Parameter", "uom", "MDL", "UQL", "Value Range", "Field Duplicate",
    "Lab Duplicate", "Field Blank", "Lab Blank", "Spike/Check Accuracy"
  ),
  frecomdat = c(
    "Parameter", "Field Duplicate", "Lab Duplicate", "Field Blank", "Lab Blank",
    "Spike/Check Accuracy", "% Completeness"
  ),
  sitdat = c(
    "Monitoring Location ID", "Monitoring Location Name",
    "Monitoring Location Latitude", "Monitoring Location Longitude",
    "Location Group"
  ),
  wqxdat = c(
    "Parameter", "Sampling Method Context", "Method Speciation",
    "Result Sample Fraction", "Analytical Method", "Analytical Method Context"
  ),
  censdat = c("Parameter", "Missed and Censored Records")
)

# Accepted variables
library(MassWateR)

mwr_activity <- c(
  "Field Msr/Obs", "Sample-Routine", "Quality Control Sample-Field Blank",
  "Quality Control Sample-Lab Duplicate", "Quality Control Sample-Lab Blank",
  "Quality Control Sample-Lab Spike", "Quality Control-Meter Lab Duplicate",
  "Quality Control-Meter Lab Blank", "Quality Control-Calibration Check"
)
mwr_param <- sort(unique(c(
  unlist(MassWateR::paramsMWR$`Simple Parameter`), 
  unlist(MassWateR::paramsMWR$`WQX Parameter`)
)))
mwr_unit <- strsplit(MassWateR::paramsMWR$`Units of measure`, ",") |>
  unlist() |>
  trimws() |>
  unique() |>
  sort()
mwr_unit <- c(mwr_unit, "% recovery")

# Approximate area covered by the MassWateRdata water feature layers, built by
# nhd_coverage.R
nhd_coverage <- readRDS("data-raw/nhd_coverage.rds")

usethis::use_data(
  file_signatures,
  file_labels,
  file_columns,
  mwr_activity,
  mwr_param,
  mwr_unit,
  nhd_coverage,
  overwrite = TRUE,
  internal = TRUE
)
