pair_app_csv_safe <- function(x) {
  out <- as.data.frame(x, stringsAsFactors = FALSE)
  for (column in names(out)) {
    if (is.character(out[[column]])) {
      out[[column]] <- ifelse(grepl("^[=+@-]", out[[column]]), paste0("'", out[[column]]), out[[column]])
    }
  }
  out
}

mod_report_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h3("Result presentation"),
    shiny::p("The report presents engine output only. It does not issue an overall audit verdict, quality score, or automatic validity/reliability/fairness label."),
    shiny::tableOutput(ns("result_identity")), shiny::tableOutput(ns("result_estimates")),
    shiny::h4("Acceptance"), shiny::tableOutput(ns("result_acceptance")),
    shiny::h4("Issues"), shiny::tableOutput(ns("result_issues")),
    shiny::h4("Assumptions"), shiny::tableOutput(ns("result_assumptions")),
    shiny::h4("Interpretation limits"), shiny::verbatimTextOutput(ns("result_limits")),
    shiny::downloadButton(ns("download_estimates"), "Download sanitized estimates")
  )
}

mod_report_server <- function(id, result) {
  shiny::moduleServer(id, function(input, output, session) {
    pair_app_render_result(output, result)
    output$download_estimates <- shiny::downloadHandler(
      filename = function() "pair-sanitized-estimates.csv",
      content = function(path) {
        value <- result(); shiny::req(value)
        payload <- pair_app_download_payload(value)
        data <- pair_app_csv_safe(payload$estimates)
        utils::write.csv(data, path, row.names = FALSE, na = "")
      }
    )
  })
}
