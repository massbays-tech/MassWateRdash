#' wqformat UI
#'
#' @description A shiny Module.
#'
#' @param id String. Namespace ID for module.
#'
#' @noRd
mod_upload_format_ui <- function(id) {
  ns <- NS(id)

  tagList(
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 350,
        # * Format ----
        h2("Input Format"),
        dropdown(
          ns("in_format"),
          label = "Select Input Format",
          choices = c(
            "masswater", "ma_brc", "me_focb", "me_dep", "ri_dem",
            "ri_ww", "wqdashboard", "wqx", "custom"
          ),
          choice_names = c(
            "MassWateR", "Blackstone River Coalition", "Friends of Casco Bay",
            "Maine DEP", "RI DEM", "Watershed Watch (URI)",
            "WQdashboard", "WQX", "Custom Format"
          ),
          sorted = FALSE,
          multiple = FALSE
        ),
        dropdown(
          ns("date_format"),
          label = "Select Date Format",
          choices = c("Y/m/d", "y/m/d", "m/d/Y", "m/d/y", "d/m/Y", "d/m/y"),
          choice_names = c(
            "yyyy/mm/dd", "yy/mm/dd", "mm/dd/yyyy", "mm/dd/yy", "dd/mm/yyyy",
            "dd/mm/yy"
          ),
          sorted = FALSE,
          multiple = FALSE
        ),
        checkboxInput(ns("is_datetime"), "Date column includes time"),
        # * Results ----
        h2("Results Data"),
        conditionalPanel(
          condition = paste0('output["', ns("show_custom"), '"] == "show"'),
          fileInput(
            ns("result_custom"),
            "Upload Custom Result Format (.xlsx)",
            accept = ".xlsx"
          ),
          checkboxInput(ns("is_wide"), "Wide format")
        ),
        tabsetPanel(
          id = ns("res_tab"),
          type = "hidden",
          tabPanelBody(
            "show_upload",
            fileInput(
              ns("result_upload"),
              "Upload Results Data (.xlsx)",
              accept = ".xlsx"
            )
          ),
          tabPanelBody(
            "hide_upload",
            "Please upload Custom Result Format"
          )
        ),
        # * Sites ----
        h2("Site Metadata"),
        conditionalPanel(
          condition = paste0('output["', ns("show_custom"), '"] == "show"'),
          fileInput(
            ns("site_custom"),
            "Upload Custom Site Format (.xlsx)",
            accept = ".xlsx"
          )
        ),
        tabsetPanel(
          id = ns("sit_tab"),
          type = "hidden",
          tabPanelBody(
            "show_upload",
            fileInput(
              ns("site_upload"),
              "Upload Site Metadata (.xlsx)",
              accept = ".xlsx"
            )
          ),
          tabPanelBody(
            "hide_upload",
            "Please upload Custom Site Format"
          )
        )
      ),
      # Upload status ----
      bslib::layout_columns(
        fill = FALSE,
        bslib::value_box(
          title = "Results Data",
          value = htmlOutput(ns("result_status"))
        ),
        bslib::value_box(
          title = "Custom Result Format",
          value = htmlOutput(ns("custom_result_status"))
        ),
        bslib::value_box(
          title = "Site Metadata",
          value = htmlOutput(ns("site_status"))
        ),
        bslib::value_box(
          title = "Custom Site Format",
          value = htmlOutput(ns("custom_site_status"))
        )
      ),
      # Validation text ----
      bslib::card(
        bslib::card_header("Data Validation Messages"),
        uiOutput(ns("validation_messages"), placeholder = FALSE)
      )
    )
  )
}

#' wqformat server
#'
#' @description A shiny module.
#'
#' @param id String. Namespace ID for module.
#'
#' @noRd
mod_upload_format_server <- function(
  id, val_log, val_visible, val_res, val_sit
) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Set R6 classes, gargoyle ----
    local_log <- validationLog$new()
    val_format <- formatDat$new()

    gargoyle::init("format_dat")

    # Toggle UI ----
    output$show_custom <- renderText({
      req(input$in_format)

      if (input$in_format == "custom") {
        "show"
      } else {
        "hide"
      }
    })
    outputOptions(output, "show_custom", suspendWhenHidden = FALSE)

    observe({
      req(input$in_format)

      if (input$in_format == "custom" & is.null(val_format$resdat)) {
        updateTabsetPanel(inputId = "res_tab", selected = "hide_upload")
      } else {
        updateTabsetPanel(inputId = "res_tab", selected = "show_upload")
      }

      if (input$in_format == "custom" & is.null(val_format$sitdat)) {
        updateTabsetPanel(inputId = "sit_tab", selected = "hide_upload")
      } else {
        updateTabsetPanel(inputId = "sit_tab", selected = "show_upload")
      }
    }) |>
      bindEvent(input$in_format, gargoyle::watch("format_dat"))

    observe({
      req(input$in_format)

      if (input$in_format == "ma_brc") {
        updateCheckboxInput(session, "is_datetime", value = TRUE)
      } else if (input$in_format != "custom") {
        updateCheckboxInput(session, "is_datetime", value = FALSE)
      }
    }) |>
      bindEvent(input$in_format)

    # Update R6 values ----
    observe({
      req(input$date_format)

      val_format$date_format <- if (isTruthy(input$is_datetime)) {
        paste(input$date_format, "H:M")
      } else {
        input$date_format
      }

      gargoyle::trigger("format_dat")
    }) |>
      bindEvent(input$date_format, input$is_datetime)

    observe({
      val_format$is_wide <- input$is_wide

      gargoyle::trigger("format_dat")
    }) |>
      bindEvent(input$is_wide)

    # Upload result data -----
    # * Custom format ----
    observe({
      req(input$result_custom)

      upload_custom_format(
        file = input$result_custom,
        read_function = custom_result_format,
        data_name = "resdat",
        val_log = local_log,
        val_format = val_format
      )
      gargoyle::trigger("format_dat")
    }) |>
      bindEvent(input$result_custom)

    # * Result Data ----
    observe({
      req(input$in_format)
      req(input$result_upload)

      gargoyle::watch("format_dat")
      upload_custom_dat(
        file = input$result_upload,
        in_format = input$in_format,
        read_function = results_to_mwr,
        val_log = local_log,
        val_dat = val_res,
        val_format = val_format
      )
      gargoyle::trigger("format_dat")
    }) |>
      bindEvent(input$result_upload)

    # * MassWateR checks ----
    observe({
      req(val_res$temp_dat)

      from_format_upload(
        retry_fn = retry_fns$resdat,
        data_name = "resdat",
        val_log = val_log,
        val_visible = val_visible,
        val_dat = val_res
      )
      gargoyle::trigger("data_upload")

      showNotification(
        "Results data loaded from format converter",
        type = "message",
        duration = 4
      )
    }) |>
      bindEvent(gargoyle::watch("format_dat"))

    # Upload site data -----
    # * Custom format ----
    observe({
      req(input$site_custom)

      upload_custom_format(
        file = input$site_custom,
        read_function = custom_site_format,
        data_name = "sitdat",
        val_log = local_log,
        val_format = val_format
      )
      gargoyle::trigger("format_dat")
    }) |>
      bindEvent(input$site_custom)

    # * Site Metadata ----
    observe({
      req(input$in_format)
      req(input$site_upload)

      gargoyle::watch("format_dat")
      upload_custom_dat(
        file = input$site_upload,
        in_format = input$in_format,
        read_function = sites_to_mwr,
        val_log = local_log,
        val_dat = val_sit,
        val_format = val_format
      )
      gargoyle::trigger("format_dat")
    }) |>
      bindEvent(input$site_upload)

    # * MassWateR checks ----
    observe({
      req(val_sit$temp_dat)

      from_format_upload(
        retry_fn = retry_fns$sitdat,
        data_name = "sitdat",
        val_log = val_log,
        val_visible = val_visible,
        val_dat = val_sit
      )
      gargoyle::trigger("data_upload")

      showNotification(
        "Sites data loaded from format converter",
        type = "message",
        duration = 4
      )
    }) |>
      bindEvent(gargoyle::watch("format_dat"))

    # Validation messages ----
    output$validation_messages <- renderUI({
      format_log(local_log$msg)
    }) |>
      bindEvent(gargoyle::watch("format_dat"))

    # Data status ----
    output$result_status <- renderUI({
      gargoyle::watch("format_dat")

      fl_status(
        tester = FALSE,
        file_input = input$result_upload,
        data_state = val_res$temp_dat
      )
    })

    output$custom_result_status <- renderUI({
      if (input$in_format == "custom") {
        gargoyle::watch("format_dat")

        fl_status(
          tester = FALSE,
          file_input = input$result_custom,
          data_state = val_format$resdat
        )
      } else {
        HTML("<span style='color:#9c9c9c'>N/A</span>")
      }
    })

    output$site_status <- renderUI({
      gargoyle::watch("format_dat")

      fl_status(
        tester = FALSE,
        file_input = input$site_upload,
        data_state = val_sit$temp_dat
      )
    })

    output$custom_site_status <- renderUI({
      if (input$in_format == "custom") {
        gargoyle::watch("format_dat")

        fl_status(
          tester = FALSE,
          file_input = input$site_custom,
          data_state = val_format$sitdat
        )
      } else {
        HTML("<span style='color:#9c9c9c'>N/A</span>")
      }
    })
  })
}
