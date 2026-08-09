# Shiny presentation boundary.  This file deliberately contains no metric,
# inference, acceptance, or disclosure-control calculations.

pair_shiny_backend_available <- function() {
  requireNamespace("shiny", quietly = TRUE)
}

pair_require_shiny <- function() {
  if (!pair_shiny_backend_available()) {
    pair_abort(
      "backend_not_available",
      "The optional Shiny presentation backend is not installed.",
      backend = "shiny", install_hint = "Install the Suggested package `shiny` to use run_app()."
    )
  }
  invisible(TRUE)
}

pair_app_condition <- function(condition, stage = "shiny") {
  list(
    severity = if (inherits(condition, "pair_error")) "error" else "warning",
    code = if (!is.null(condition$code)) condition$code else "analysis_contract_violation",
    stage = stage,
    message = conditionMessage(condition),
    hint = if (!is.null(condition$install_hint)) condition$install_hint else NA_character_
  )
}

pair_app_capture <- function(expr, stage = "shiny") {
  notices <- list()
  value <- tryCatch(
    withCallingHandlers(
      expr,
      pair_warning = function(warning) {
        notices[[length(notices) + 1L]] <<- pair_app_condition(warning, stage)
        invokeRestart("muffleWarning")
      },
      warning = function(warning) {
        notices[[length(notices) + 1L]] <<- list(
          severity = "warning", code = "untyped_warning", stage = stage,
          message = conditionMessage(warning), hint = NA_character_
        )
        invokeRestart("muffleWarning")
      }
    ),
    error = function(error) {
      notices[[length(notices) + 1L]] <<- pair_app_condition(error, stage)
      NULL
    }
  )
  list(value = value, notices = notices)
}

pair_app_notice_table <- function(notices) {
  if (!length(notices)) {
    return(tibble::tibble(severity = character(), code = character(), stage = character(), message = character(), hint = character()))
  }
  tibble::as_tibble(do.call(rbind, lapply(notices, as.data.frame, stringsAsFactors = FALSE)))
}

pair_app_safe_table <- function(x) {
  if (!is.data.frame(x)) return(NULL)
  out <- tibble::as_tibble(x)
  # A suppressed result is a hard presentation boundary.  The engine is the
  # authoritative redactor; the UI additionally refuses diagnostics/artifacts
  # that cannot be proved independent of suppressed quantities.
  if ("status" %in% names(out) && any(out$status == "suppressed", na.rm = TRUE)) {
    sensitive <- names(out)[vapply(out, is.numeric, logical(1))]
    out[out$status == "suppressed", sensitive] <- NA
  }
  out
}

pair_app_result_payload <- function(result) {
  stopifnot(inherits(result, "pair_result"))
  suppressed <- any(estimates(result)$status == "suppressed")
  list(
    identity = tibble::tibble(
      analysis = result$analysis,
      analysis_id = result$analysis_id,
      status = result$status,
      reason_code = result$reason_code,
      design_id = result$design$design_id,
      data_fingerprint = result$design$data_fingerprint
    ),
    estimates = pair_app_safe_table(estimates(result)),
    issues = pair_app_safe_table(issues(result)),
    acceptance = pair_app_safe_table(acceptance(result)),
    assumptions = if (suppressed) NULL else pair_app_safe_table(diagnostics(result)$assumptions),
    diagnostics = if (suppressed) NULL else diagnostics(result),
    interpretation_limits = result$evidence_claim$interpretation_limits,
    privacy_protected = suppressed
  )
}

pair_app_download_payload <- function(result) {
  payload <- pair_app_result_payload(result)
  # Never export diagnostics/artifacts from this presentation route: they may
  # carry a keyed value that is not safe for a browser download.
  list(
    identity = payload$identity,
    estimates = payload$estimates,
    issues = payload$issues,
    acceptance = payload$acceptance,
    interpretation_limits = payload$interpretation_limits
  )
}

pair_app_render_result <- function(output, result) {
  output$result_identity <- shiny::renderTable({
    value <- result()
    if (is.null(value)) return(NULL)
    pair_app_result_payload(value)$identity
  }, striped = TRUE, bordered = TRUE)
  output$result_estimates <- shiny::renderTable({
    value <- result()
    if (is.null(value)) return(NULL)
    pair_app_result_payload(value)$estimates
  }, striped = TRUE, bordered = TRUE)
  output$result_issues <- shiny::renderTable({
    value <- result()
    if (is.null(value)) return(NULL)
    pair_app_result_payload(value)$issues
  }, striped = TRUE, bordered = TRUE)
  output$result_acceptance <- shiny::renderTable({
    value <- result()
    if (is.null(value)) return(NULL)
    pair_app_result_payload(value)$acceptance
  }, striped = TRUE, bordered = TRUE)
  output$result_assumptions <- shiny::renderTable({
    value <- result()
    if (is.null(value)) return(NULL)
    pair_app_result_payload(value)$assumptions
  }, striped = TRUE, bordered = TRUE)
  output$result_limits <- shiny::renderText({
    value <- result()
    if (is.null(value)) return(NULL)
    payload <- pair_app_result_payload(value)
    prefix <- if (payload$privacy_protected) {
      "Privacy suppression is active. Diagnostics and downloads that could disclose protected values are not shown. "
    } else ""
    paste0(prefix, payload$interpretation_limits)
  })
}

pair_app_ui <- function() {
  pair_require_shiny()
  shiny::fluidPage(
    shiny::tags$head(
      shiny::tags$title("PAIR psychometric audit"),
      shiny::tags$script(shiny::HTML(
        "document.addEventListener('keydown', function(e) {\n          if ((e.key === 'Enter' || e.key === ' ') && e.target.getAttribute('role') === 'tab') {\n            e.preventDefault(); e.target.click();\n          }\n        });"
      ))
    ),
    shiny::titlePanel("PAIR psychometric audit"),
    shiny::p(
      "This local interactive presentation calls the validated PAIR engine. ",
      "It is not an anonymisation service or a legal disclosure guarantee."
    ),
    shiny::tabsetPanel(
      shiny::tabPanel("1. Context", mod_context_ui("context")),
      shiny::tabPanel("2. Data", mod_data_ui("data")),
      shiny::tabPanel("3. Design", mod_design_ui("design")),
      shiny::tabPanel("4. Evidence", mod_evidence_ui("evidence")),
      shiny::tabPanel("5. Ledger", mod_ledger_ui("ledger")),
      shiny::tabPanel("6. Report", mod_report_ui("report"))
    )
  )
}

pair_app_server <- function(input, output, session) {
  context_state <- mod_context_server("context")
  data_state <- mod_data_server("data", context_state$context)
  design_state <- mod_design_server("design", context_state$context, data_state$data)
  evidence_state <- mod_evidence_server("evidence", design_state$design)
  ledger_state <- mod_ledger_server("ledger", evidence_state$result)
  mod_report_server("report", evidence_state$result)
  invisible(list(context = context_state, data = data_state, design = design_state, evidence = evidence_state, ledger = ledger_state))
}

#' Launch the local PAIR Shiny presentation
#'
#' The presentation layer requires a complete [audit_context()] and delegates
#' all validation, design construction, scoring, inference, acceptance, and
#' privacy suppression to existing PAIR engine APIs.
#'
#' @param host Interface on which to serve the local application.
#' @param port Optional local TCP port.
#' @param launch.browser Whether Shiny should open a browser.
#' @return Starts a local Shiny application invisibly.
#' @examples
#' if (interactive()) run_app()
#' @export
run_app <- function(host = "127.0.0.1", port = NULL, launch.browser = interactive()) {
  pair_require_shiny()
  shiny::shinyApp(ui = pair_app_ui(), server = pair_app_server) |>
    shiny::runApp(host = host, port = port, launch.browser = launch.browser)
}
