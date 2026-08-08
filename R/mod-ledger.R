# Ledger presentation is deliberately a read-only view over pair_result
# accessors. It cannot combine scores or derive an audit verdict.
mod_ledger_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h3("Evidence ledger"),
    shiny::p("This ledger lists available engine results. It does not calculate an overall audit verdict or quality score."),
    shiny::tableOutput(ns("ledger"))
  )
}

mod_ledger_server <- function(id, result) {
  shiny::moduleServer(id, function(input, output, session) {
    payload <- shiny::reactive({
      value <- result()
      if (is.null(value)) return(NULL)
      pair_app_result_payload(value)
    })
    output$ledger <- shiny::renderTable({
      value <- payload()
      if (is.null(value)) return(NULL)
      value$identity
    }, striped = TRUE, bordered = TRUE)
    list(payload = payload)
  })
}
