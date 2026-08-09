pair_app_read_table <- function(upload, table, scale = NULL) {
  if (is.null(upload) || is.null(upload$datapath)) return(NULL)
  # Read every CSV field as character first: this preserves "001" identifiers.
  out <- utils::read.csv(upload$datapath, colClasses = "character", check.names = FALSE,
    stringsAsFactors = FALSE, na.strings = c("", "NA"), strip.white = FALSE)
  if (identical(table, "ratings") && !is.null(scale) && scale$type == "continuous" && "score" %in% names(out)) {
    score <- suppressWarnings(as.double(out$score))
    if (any(!is.na(out$score) & is.na(score))) {
      pair_abort("scale_value_mismatch", "Continuous uploaded scores must be finite numeric values.", table = "ratings", column = "score")
    }
    out$score <- score
  }
  for (column in intersect(c("temperature", "top_p"), names(out))) {
    value <- suppressWarnings(as.double(out[[column]]))
    if (any(!is.na(out[[column]]) & is.na(value))) pair_abort("schema_type_mismatch", "Uploaded numeric configuration fields must be numeric.", table = table, column = column)
    out[[column]] <- value
  }
  out
}

pair_app_uploaded_bundle <- function(input, scale) {
  tables <- lapply(.pair_canonical_table_order, function(table) {
    pair_app_read_table(input[[paste0("upload_", table)]], table, scale)
  })
  names(tables) <- .pair_canonical_table_order
  if (any(vapply(tables[c("responses", "ratings", "scoring_configs")], is.null, logical(1)))) {
    pair_abort("schema_missing_table", "Upload responses, ratings, and scoring_configs canonical tables before validation.")
  }
  do.call(pair_data, tables)
}

mod_data_ui <- function(id) {
  ns <- shiny::NS(id)
  required <- c("responses", "ratings", "scoring_configs")
  optional <- setdiff(.pair_canonical_table_order, required)
  shiny::tagList(
    shiny::h3("Canonical data intake"),
    shiny::p("Upload UTF-8 CSV tables. IDs are read as character values so leading zeroes are preserved. No R code or arbitrary expressions are accepted."),
    lapply(required, function(table) shiny::fileInput(ns(paste0("upload_", table)), paste0(table, " (required)"), accept = ".csv")),
    shiny::h4("Optional canonical tables"),
    lapply(optional, function(table) shiny::fileInput(ns(paste0("upload_", table)), table, accept = ".csv")),
    shiny::actionButton(ns("validate_data"), "Canonicalize data"),
    shiny::tableOutput(ns("data_issues")), shiny::verbatimTextOutput(ns("data_status"))
  )
}

mod_data_server <- function(id, context) {
  shiny::moduleServer(id, function(input, output, session) {
    canonical_data <- shiny::reactiveVal(NULL)
    notices <- shiny::reactiveVal(pair_app_notice_table(list()))
    shiny::observeEvent(input$validate_data, {
      shiny::req(context())
      captured <- pair_app_capture(pair_app_uploaded_bundle(input, context()$scale), "canonical_data")
      canonical_data(captured$value); notices(pair_app_notice_table(captured$notices))
    })
    output$data_issues <- shiny::renderTable(notices(), striped = TRUE)
    output$data_status <- shiny::renderText({
      value <- canonical_data()
      if (is.null(value)) "Canonical data have not been validated."
      else paste("Canonical fingerprint:", value$fingerprint)
    })
    list(data = shiny::reactive(canonical_data()), issues = shiny::reactive(notices()))
  })
}
