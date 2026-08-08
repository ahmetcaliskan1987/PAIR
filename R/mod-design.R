mod_design_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h3("Design review"),
    shiny::p("Design construction uses the complete context and canonical data. Blocked modules cannot be dispatched."),
    shiny::actionButton(ns("review_design"), "Run design review"),
    shiny::tableOutput(ns("inventory")), shiny::tableOutput(ns("eligibility")), shiny::tableOutput(ns("blocked")),
    shiny::tableOutput(ns("design_issues")), shiny::verbatimTextOutput(ns("design_status"))
  )
}

mod_design_server <- function(id, context, data) {
  shiny::moduleServer(id, function(input, output, session) {
    design <- shiny::reactiveVal(NULL)
    notices <- shiny::reactiveVal(pair_app_notice_table(list()))
    shiny::observeEvent(input$review_design, {
      shiny::req(context(), data())
      captured <- pair_app_capture(audit_design(data(), context = context(), strict = TRUE), "design")
      design(captured$value); notices(pair_app_notice_table(captured$notices))
    })
    output$inventory <- shiny::renderTable(if (is.null(design())) NULL else as.data.frame(design()$inventory), striped = TRUE)
    output$eligibility <- shiny::renderTable(if (is.null(design())) NULL else design()$eligible_modules, striped = TRUE)
    output$blocked <- shiny::renderTable(if (is.null(design())) NULL else design()$blocked_modules, striped = TRUE)
    output$design_issues <- shiny::renderTable(notices(), striped = TRUE)
    output$design_status <- shiny::renderText(if (is.null(design())) "No validated design." else paste("Validated design:", design()$design_id))
    list(design = shiny::reactive(design()), issues = shiny::reactive(notices()))
  })
}
