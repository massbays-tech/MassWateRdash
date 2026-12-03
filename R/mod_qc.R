#' qc UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_qc_ui <- function(id) {
  ns <- NS(id)
  tagList(
    bslib::navset_card_underline(
      title = help_btn(ns("show_help")),
      full_screen = T,
      bslib::nav_panel(
        "DQO tables",
        bslib::navset_pill(
          bslib::nav_panel(
            "Frequency & Completeness",
            reactable::reactableOutput(ns("frecomdat_table"))
          ),
          bslib::nav_panel(
            "Accuracy",
            reactable::reactableOutput(ns("accdat_table"))
          )
        )
      ),
      bslib::nav_panel(
        "Frequency",
        bslib::navset_pill(
          bslib::nav_panel(
            "Percent",
            reactable::reactableOutput(ns("tabfreper"))
          ),
          bslib::nav_panel(
            "Summary",
            reactable::reactableOutput(ns("tabfresum"))
          )
        )
      ),
      bslib::nav_panel(
        "Accuracy",
        bslib::navset_pill(
          bslib::nav_panel(
            "Percent",
            reactable::reactableOutput(ns("tabaccper"))
          ),
          bslib::nav_panel(
            "Summary",
            reactable::reactableOutput(ns("tabaccsum"))
          )
        )
      ),
      bslib::nav_panel(
        "Completeness",
        reactable::reactableOutput(ns("tabcom"))
      ),
      bslib::nav_panel(
        "Raw Data",
        bslib::navset_pill(
          bslib::nav_panel(
            "Field Duplicates",
            reactable::reactableOutput(ns("indflddup"))
          ),
          bslib::nav_panel(
            "Lab Duplicates",
            reactable::reactableOutput(ns("indlabdup"))
          ),
          bslib::nav_panel(
            "Field Blanks",
            reactable::reactableOutput(ns("indfldblk"))
          ),
          bslib::nav_panel(
            "Lab Blanks",
            reactable::reactableOutput(ns("indlabblk"))
          ),
          bslib::nav_panel(
            "Lab Spikes / Instrument Checks",
            reactable::reactableOutput(ns("indlabins"))
          )
        )
      ),
      bslib::nav_panel(
        "Report",
        shiny::singleton(tags$head(
          tags$style(HTML("
            .qc-report-action .bttn {
              background-color: #397c2c !important;
              border-color: #397c2c !important;
              color: white !important;
            }
            .qc-report-action p { margin: .5rem 0 0; }
          ")),
          tags$script(HTML(
            "Shiny.addCustomMessageHandler('masswater-qc-download', function(id) {
               const link = document.getElementById(id);
               if (link && link.getAttribute('href')) link.click();
             });"
          ))
        )),
        div(
          class = "qc-report-action",
          shinyWidgets::actionBttn(
            ns("prepare_qc"), span(id = ns("prepare_label"), "Download quality control report"),
            icon = icon("download"), style = "simple", block = TRUE
          ),
          shinyjs::hidden(div(
            id = ns("qc_ready"),
            shinyWidgets::downloadBttn(ns("dl_qc"), "Download quality control report", style = "simple", block = TRUE)
          )),
          div(role = "status", `aria-live` = "polite", uiOutput(ns("qc_status")))
        ),
        div(
          style = "display: flex; justify-content: center;
                   max-width: 100%; white-space: normal; margin-top: 10px;",
          checkboxInput(
            ns("qc_savesheet"),
            "Also include a spreadsheet (.xlsx) of the report tables",
            value = FALSE
          )
        )
      )
    )
  )
}

#' qc Server Functions
#'
#' @noRd
mod_qc_server <- function(id, fsetls, active_tab) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Help modal ----
    mod_tab_help_server(
      "help",
      tab_value = "qc",
      active_tab = active_tab,
      force_show = reactive(input$show_help),
      title = "QC Reporting",
      body_ui = shiny::includeMarkdown(app_sys("app/www/help/qc.md"))
    )

    # dqo table frecomdat
    output$frecomdat_table <- reactable::renderReactable({
      req(fsetls()$frecom)

      frecomdat_reactable(fsetls()$frecom)
    })

    # dqo table accdat
    output$accdat_table <- reactable::renderReactable({
      req(fsetls()$acc)

      accdat_reactable(fsetls()$acc)
    })

    # frequency table percent
    output$tabfreper <- reactable::renderReactable({
      req(fsetls()$res, fsetls()$acc, fsetls()$frecom)

      tabMWRfre(
        res = fsetls()$res,
        acc = fsetls()$acc,
        frecom = fsetls()$frecom,
        type = "percent",
        warn = F
      ) |>
        flextable_to_reactable(pagination = FALSE)
    })

    # frequency summary table
    output$tabfresum <- reactable::renderReactable({
      req(fsetls()$res, fsetls()$acc, fsetls()$frecom)

      tabMWRfre(
        res = fsetls()$res,
        acc = fsetls()$acc,
        frecom = fsetls()$frecom,
        type = "summary",
        warn = F
      ) |>
        flextable_to_reactable(group_by = "Type")
    })

    # accuracy table percent
    output$tabaccper <- reactable::renderReactable({
      req(fsetls()$res, fsetls()$acc, fsetls()$frecom)

      tabMWRacc(
        res = fsetls()$res,
        acc = fsetls()$acc,
        frecom = fsetls()$frecom,
        type = "percent",
        warn = F
      ) |>
        flextable_to_reactable(pagination = FALSE)
    })

    # accuracy table summary
    output$tabaccsum <- reactable::renderReactable({
      req(fsetls()$res, fsetls()$acc, fsetls()$frecom)

      tabMWRacc(
        res = fsetls()$res,
        acc = fsetls()$acc,
        frecom = fsetls()$frecom,
        type = "summary",
        warn = F
      ) |>
        flextable_to_reactable(group_by = "Type")
    })

    # completeness table
    output$tabcom <- reactable::renderReactable({
      req(fsetls()$res, fsetls()$frecom)

      tabMWRcom(
        res = fsetls()$res,
        frecom = fsetls()$frecom,
        cens = fsetls()$cens,
        warn = F,
        parameterwd = 1.15
      ) |>
        flextable_to_reactable(pagination = FALSE)
    })

    # individual field duplicates
    output$indflddup <- reactable::renderReactable({
      req(fsetls()$res, fsetls()$acc, fsetls()$frecom)

      tabMWRacc(
        res = fsetls()$res,
        acc = fsetls()$acc,
        frecom = fsetls()$frecom,
        type = "individual",
        accchk = "Field Duplicates",
        warn = F,
        caption = F
      ) |>
        flextable_to_reactable(group_by = "Parameter", pagination = FALSE)
    })

    # individual lab duplicates
    output$indlabdup <- reactable::renderReactable({
      req(fsetls()$res, fsetls()$acc, fsetls()$frecom)

      tabMWRacc(
        res = fsetls()$res,
        acc = fsetls()$acc,
        frecom = fsetls()$frecom,
        type = "individual",
        accchk = "Lab Duplicates",
        warn = F,
        caption = F
      ) |>
        flextable_to_reactable(group_by = "Parameter", pagination = FALSE)
    })

    # individual field blanks
    output$indfldblk <- reactable::renderReactable({
      req(fsetls()$res, fsetls()$acc, fsetls()$frecom)

      tabMWRacc(
        res = fsetls()$res,
        acc = fsetls()$acc,
        frecom = fsetls()$frecom,
        type = "individual",
        accchk = "Field Blanks",
        warn = F,
        caption = F
      ) |>
        flextable_to_reactable(group_by = "Parameter", pagination = FALSE)
    })

    # individual lab blanks
    output$indlabblk <- reactable::renderReactable({
      req(fsetls()$res, fsetls()$acc, fsetls()$frecom)

      tabMWRacc(
        res = fsetls()$res,
        acc = fsetls()$acc,
        frecom = fsetls()$frecom,
        type = "individual",
        accchk = "Lab Blanks",
        warn = F,
        caption = F
      ) |>
        flextable_to_reactable(group_by = "Parameter", pagination = FALSE)
    })

    # individual lab spikes/instrument checks
    output$indlabins <- reactable::renderReactable({
      req(fsetls()$res, fsetls()$acc, fsetls()$frecom)

      tabMWRacc(
        res = fsetls()$res,
        acc = fsetls()$acc,
        frecom = fsetls()$frecom,
        type = "individual",
        accchk = "Lab Spikes / Instrument Checks",
        warn = F,
        caption = F
      ) |>
        flextable_to_reactable(group_by = "Parameter", pagination = FALSE)
    })

    # Download ----
    qc_report_server(input, output, session, fsetls)
  })
}
