#' upload UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_upload_ui <- function(id) {
  ns <- NS(id)

  tagList(
    bslib::page_sidebar(
      sidebar = bslib::sidebar(
        title = div(
          style = "display: flex; justify-content: space-between; align-items: center; gap: 12px;",
          span(style = "white-space: nowrap; flex-shrink: 0;", "Upload Data Files"),
          uiOutput(ns("download_data_btn")),
          help_btn(ns("show_help"))
        ),
        width = 500,
        actionButton(
          ns("show_format_modal"),
          "Convert from another format",
          icon = icon("right-left"),
          width = "100%",
          class = "mb-3",
          style = "background-color: #64C147; border-color: #64C147; color: white;"
        ),
        fileInput(
          ns("resdat"),
          "Upload Results Data (.xlsx)",
          accept = ".xlsx"
        ),
        fileInput(
          ns("accdat"),
          "Upload DQO Accuracy Data (.xlsx)",
          accept = ".xlsx"
        ),
        fileInput(
          ns("frecomdat"),
          "Upload DQO Frequency & Completeness Data (.xlsx)",
          accept = ".xlsx"
        ),
        fileInput(
          ns("sitdat"),
          "Upload Site Data (.xlsx)",
          accept = ".xlsx"
        ),
        fileInput(
          ns("wqxdat"),
          "Upload WQX Meta Data (.xlsx)",
          accept = ".xlsx"
        ),
        fileInput(
          ns("censdat"),
          "Upload Censored Data (.xlsx) (optional)",
          accept = ".xlsx"
        ),
        shinyWidgets::materialSwitch(ns("tester"), "Test mode", FALSE)
      ),
      bslib::layout_column_wrap(
        width = "200px",
        heights_equal = "row",
        fill = FALSE,
        bslib::value_box(
          title = "Results Data",
          value = htmlOutput(ns("resdat_status")),
          uiOutput(ns("resview_btn"))
        ),
        bslib::value_box(
          title = "Accuracy Data",
          value = htmlOutput(ns("accdat_status"))
        ),
        bslib::value_box(
          title = "Frequency & Completeness Data",
          value = htmlOutput(ns("frecomdat_status"))
        ),
        bslib::value_box(
          title = "Sites Data",
          value = htmlOutput(ns("sitdat_status"))
        ),
        bslib::value_box(
          title = "WQX Data",
          value = htmlOutput(ns("wqxdat_status"))
        ),
        bslib::value_box(
          title = "Censored Data",
          value = htmlOutput(ns("censdat_status"))
        )
      ),
      bslib::card(
        bslib::card_header("Data Validation Messages"),
        min_height = 250,
        uiOutput(ns("validation_messages")),
        mod_upload_repair_ui(ns("resdat_editor"), "resdat"),
        mod_upload_repair_ui(ns("accdat_editor"), "accdat"),
        mod_upload_repair_ui(ns("frecomdat_editor"), "frecomdat"),
        mod_upload_repair_ui(ns("sitdat_editor"), "sitdat"),
        mod_upload_repair_ui(ns("wqxdat_editor"), "wqxdat"),
        mod_upload_repair_ui(ns("censdat_editor"), "censdat")
      )
    )
  )
}

#' upload Server Functions
#'
#' @noRd
mod_upload_server <- function(id, active_tab) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Set R6 classes, gargoyle ----
    val_log <- validationLog$new()
    val_visible <- editVisible$new()
    val_res <- uploadDat$new()
    val_acc <- uploadDat$new()
    val_frecom <- uploadDat$new()
    val_sit <- uploadDat$new()
    val_wqx <- uploadDat$new()
    val_cens <- uploadDat$new()

    gargoyle::init("data_upload")

    # Help modal ----
    mod_tab_help_server(
      "help",
      tab_value = "upload",
      active_tab = active_tab,
      force_show = reactive(input$show_help),
      title = "Upload & Validate",
      body_ui = shiny::includeMarkdown(app_sys("app/www/help/upload.md"))
    )

    # Modules ----
    wqf <- mod_upload_format_server("reformat")
    mod_upload_repair_server(
      "resdat_editor",
      dat_name = "resdat",
      val_log = val_log,
      val_visible = val_visible,
      val_dat = val_res
    )
    mod_upload_repair_server(
      "accdat_editor",
      dat_name = "accdat",
      val_log = val_log,
      val_visible = val_visible,
      val_dat = val_acc
    )
    mod_upload_repair_server(
      "frecomdat_editor",
      dat_name = "frecomdat",
      val_log = val_log,
      val_visible = val_visible,
      val_dat = val_frecom
    )
    mod_upload_repair_server(
      "sitdat_editor",
      dat_name = "sitdat",
      val_log = val_log,
      val_visible = val_visible,
      val_dat = val_sit
    )
    mod_upload_repair_server(
      "wqxdat_editor",
      dat_name = "wqxdat",
      val_log = val_log,
      val_visible = val_visible,
      val_dat = val_wqx
    )
    mod_upload_repair_server(
      "censdat_editor",
      dat_name = "censdat",
      val_log = val_log,
      val_visible = val_visible,
      val_dat = val_cens
    )

    # Format data ----
    observe({
      req(wqf$dat_results())

      from_format_upload(
        wqf$dat_results(),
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
      bindEvent(wqf$dat_results())

    observe({
      req(wqf$dat_sites())

      from_format_upload(
        wqf$dat_sites(),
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
      bindEvent(wqf$dat_sites())

    observe({
      showModal(
        modalDialog(
          title = "Convert from Another Format",
          mod_upload_format_ui(ns("reformat"), in_modal = TRUE),
          size = "xl",
          footer = modalButton("Close"),
          easyClose = TRUE
        )
      )
    }) |>
      bindEvent(input$show_format_modal)

    # Upload & validate -----
    observe({
      fl_upload(
        input$resdat, read_upload_results, "resdat", val_log, val_visible, val_res
      )
      gargoyle::trigger("data_upload")
    }) |>
      bindEvent(input$resdat)

    observe({
      fl_upload(
        input$accdat, readMWRacc, "accdat", val_log, val_visible, val_acc
      )
      gargoyle::trigger("data_upload")
    }) |>
      bindEvent(input$accdat)

    observe({
      fl_upload(
        input$frecomdat, readMWRfrecom, "frecomdat", val_log, val_visible,
        val_frecom
      )
      gargoyle::trigger("data_upload")
    }) |>
      bindEvent(input$frecomdat)

    observe({
      fl_upload(
        input$sitdat, readMWRsites, "sitdat", val_log, val_visible, val_sit
      )
      gargoyle::trigger("data_upload")
    }) |>
      bindEvent(input$sitdat)

    observe({
      fl_upload(
        input$wqxdat, readMWRwqx, "wqxdat", val_log, val_visible, val_wqx
      )
      gargoyle::trigger("data_upload")
    }) |>
      bindEvent(input$wqxdat)

    observe({
      fl_upload(
        input$censdat, readMWRcens, "censdat", val_log, val_visible, val_cens
      )
      gargoyle::trigger("data_upload")
    }) |>
      bindEvent(input$censdat)

    # Validation messages -----
    output$validation_messages <- renderUI({
      gargoyle::watch("data_upload")
      format_log(val_log$msg)
    })

    # Data Status ----
    output$resdat_status <- renderUI({
      gargoyle::watch("data_upload")
      fl_status(input$tester, input$resdat, val_res$dat)
    })

    output$accdat_status <- renderUI({
      gargoyle::watch("data_upload")
      fl_status(input$tester, input$accdat, val_acc$dat)
    })

    output$frecomdat_status <- renderUI({
      gargoyle::watch("data_upload")
      fl_status(input$tester, input$frecomdat, val_frecom$dat)
    })

    output$sitdat_status <- renderUI({
      gargoyle::watch("data_upload")
      fl_status(input$tester, input$sitdat, val_sit$dat)
    })

    output$wqxdat_status <- renderUI({
      gargoyle::watch("data_upload")
      fl_status(input$tester, input$wqxdat, val_wqx$dat)
    })

    output$censdat_status <- renderUI({
      gargoyle::watch("data_upload")
      fl_status(input$tester, input$censdat, val_cens$dat)
    })

    # Bundle data ----
    fsetls <- reactive({
      if (input$tester) {
        resdat <- readMWRresults(
          system.file(
            "extdata",
            "ExampleResults.xlsx",
            package = "MassWateR"
          ),
          runchk = FALSE
        )
        accdat <- readMWRacc(
          system.file(
            "extdata",
            "ExampleDQOAccuracy.xlsx",
            package = "MassWateR"
          ),
          runchk = FALSE
        )
        frecomdat <- readMWRfrecom(
          system.file(
            "extdata",
            "ExampleDQOFrequencyCompleteness.xlsx",
            package = "MassWateR"
          ),
          runchk = FALSE
        )
        sitdat <- readMWRsites(
          system.file(
            "extdata",
            "ExampleSites.xlsx",
            package = "MassWateR"
          ),
          runchk = FALSE
        )
        wqxdat <- readMWRwqx(
          system.file(
            "extdata",
            "ExampleWQX.xlsx",
            package = "MassWateR"
          ),
          runchk = FALSE
        )
        censdat <- readMWRcens(
          system.file(
            "extdata",
            "ExampleCensored.xlsx",
            package = "MassWateR"
          ),
          runchk = FALSE
        )
      } else {
        resdat <- val_res$dat
        accdat <- val_acc$dat
        frecomdat <- val_frecom$dat
        sitdat <- val_sit$dat
        wqxdat <- val_wqx$dat
        censdat <- val_cens$dat
      }

      list(
        res = resdat,
        acc = accdat,
        frecom = frecomdat,
        sit = sitdat,
        wqx = wqxdat,
        cens = censdat
      )
    }) |>
      bindEvent(input$tester, gargoyle::watch("data_upload"))

    # Download data ----
    output$download_data_btn <- renderUI({
      any_loaded <- isTRUE(input$tester) || any(lengths(fsetls()) > 0L)
      if (!any_loaded) {
        return(NULL)
      }
      dl_btn(ns("download_data"), "Download data", block = FALSE, size = "sm")
    })

    output$download_data <- downloadHandler(
      filename = function() {
        paste0("MassWateR_data_", format(Sys.time(), "%Y%m%d"), ".zip")
      },
      content = function(file) {
        fls <- fsetls()
        file_map <- list(
          "results.xlsx" = fls$res,
          "accuracy.xlsx" = fls$acc,
          "frequency_completeness.xlsx" = fls$frecom,
          "sites.xlsx" = fls$sit,
          "wqx_metadata.xlsx" = fls$wqx,
          "censored.xlsx" = fls$cens
        )
        tmp_dir <- tempfile(pattern = "masswater_dl_")
        dir.create(tmp_dir)
        on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)
        for (nm in names(file_map)) {
          df <- file_map[[nm]]
          if (is.null(df)) {
            next
          }
          if (nm == "frequency_completeness.xlsx") {
            write_frecom_xlsx(df, file.path(tmp_dir, nm))
          } else {
            writexl::write_xlsx(df, file.path(tmp_dir, nm))
          }
        }
        utils::zip(file, list.files(tmp_dir, full.names = TRUE), flags = "-qj")
      }
    )

    # Results summary view ----
    output$resview_btn <- renderUI({
      gargoyle::watch("data_upload")

      any_loaded <- isTRUE(input$tester) || !is.null(val_res$dat)
      if (!any_loaded) {
        return(NULL)
      }
      dl_btn(ns("dl_resview"), "Review Results values", block = TRUE, size = "xs") |>
        htmltools::tagAppendAttributes(
          title = "Download a spreadsheet of unique values in each results column"
        )
    })

    review_file <- tempfile("masswater_results_review_", fileext = ".xlsx")
    review_source <- NULL
    session$onSessionEnded(function() unlink(review_file))

    output$dl_resview <- downloadHandler(
      filename = function() {
        "resultsview.xlsx"
      },
      content = function(file) {
        respth <- if (isTRUE(input$tester)) {
          system.file("extdata", "ExampleResults.xlsx", package = "MassWateR")
        } else {
          input$resdat$datapath
        }

        if (!is.null(review_source) && identical(respth, review_source) &&
            file.exists(review_file) && file.copy(review_file, file, overwrite = TRUE)) {
          return(invisible(NULL))
        }

        # readMWRresultsview() always writes a .csv regardless of the
        # extension in output_file, so re-save it as a real .xlsx
        tmp_dir <- tempfile("resultsview_")
        dir.create(tmp_dir)
        on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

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
        # A cache write can fail without losing the completed download.
        review_source <<- NULL
        if (file.copy(file, review_file, overwrite = TRUE)) review_source <<- respth
      }
    )

    # Module output ----
    return(
      reactive({
        fsetls()
      })
    )
  })
}
