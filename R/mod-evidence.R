pair_app_metrics <- function(value) {
  selected <- pair_app_split(value)
  if (is.null(selected)) "auto" else selected
}

pair_app_inference <- function(input) {
  pair_inference(method = input$inference_method, reps = as.integer(input$inference_reps), keep_draws = FALSE)
}

pair_app_dispatch <- function(design, input) {
  module <- input$module
  eligible <- design$eligible_modules$module[design$eligible_modules$eligible]
  if (!module %in% eligible) {
    blocked <- design$blocked_modules[design$blocked_modules$module == module, , drop = FALSE]
    pair_abort("analysis_contract_violation", "The selected module is blocked by the validated design.", module = module,
      reason_code = if (nrow(blocked)) blocked$reason_code[[1L]] else "module_not_eligible")
  }
  inference <- pair_app_inference(input)
  target <- input$target; comparator <- input$comparator
  switch(
    module,
    agreement = score_agreement(design, target, comparator, metrics = pair_app_metrics(input$metrics),
      unit = input$unit, inference = inference),
    differences = score_differences(design, target, comparator, metrics = pair_app_metrics(input$metrics),
      diagnostics = if (identical(input$diagnostics, "auto")) "auto" else "none", unit = input$unit, inference = inference),
    stability = score_stability(design, target, mode = input$stability_mode,
      vary = pair_app_split(input$stability_vary, required = TRUE),
      hold_constant = pair_app_split(input$stability_hold), unit = input$unit, inference = inference),
    robustness = score_robustness(design, target, condition_ids = pair_app_split(input$condition_ids),
      weighting = input$robustness_weighting, by = if (identical(input$robustness_by, "none")) NULL else input$robustness_by,
      metrics = pair_app_metrics(input$metrics), inference = inference),
    relations = score_relations(design, target, criteria = pair_app_split(input$criteria, required = TRUE),
      comparator = if (nzchar(comparator)) comparator else NULL, contrast = isTRUE(input$relations_contrast), inference = inference),
    groups = group_diagnostics(design, target, comparator, groups = pair_app_split(input$groups, required = TRUE),
      evidence = input$group_evidence, inference = inference),
    decisions = decision_concordance(design, target, comparator, inference = inference),
    generalizability = score_gstudy(design, target, object = "person_id",
      random_facets = pair_app_split(input$random_facets, required = TRUE), template = input$gstudy_template,
      decision = input$gstudy_decision, inference = inference),
    pair_contract_error("Unknown presentation module.", "module")
  )
}

mod_evidence_ui <- function(id, fixed_module = NULL) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h3("Analysis selection"),
    shiny::p("Only modules eligible in the validated design may be executed. The G-study path is experimental."),
    shiny::selectInput(ns("module"), "Eligible module", choices = if (is.null(fixed_module)) character() else fixed_module, selected = fixed_module),
    shiny::selectInput(ns("target"), "Target scoring configuration", choices = character()),
    shiny::selectInput(ns("comparator"), "Comparator scoring configuration", choices = character()),
    shiny::textInput(ns("metrics"), "Metrics (comma-separated, or empty for auto)"),
    shiny::selectInput(ns("unit"), "Unit", c("response", "person")),
    shiny::selectInput(ns("diagnostics"), "Differences diagnostics", c("auto", "none")),
    shiny::h4("Stability"), shiny::selectInput(ns("stability_mode"), "Mode", c("repeatability", "reproducibility")), shiny::textInput(ns("stability_vary"), "Varied facet names"), shiny::textInput(ns("stability_hold"), "Held-constant facet names (optional)"),
    shiny::h4("Robustness"), shiny::textInput(ns("condition_ids"), "Condition IDs (optional; blank uses the validated manifest)"), shiny::selectInput(ns("robustness_weighting"), "Weighting", c("per_original", "per_pair")), shiny::selectInput(ns("robustness_by"), "Report by", c("perturbation_type", "none")),
    shiny::h4("Relations and groups"), shiny::textInput(ns("criteria"), "Declared criterion IDs"), shiny::checkboxInput(ns("relations_contrast"), "Include target/comparator contrast", TRUE), shiny::textInput(ns("groups"), "Declared group variables"), shiny::selectInput(ns("group_evidence"), "Group evidence", c("auto", "agreement", "differences", "failures", "decisions")),
    shiny::h4("Experimental G-study"), shiny::textInput(ns("random_facets"), "Declared random facets"), shiny::selectInput(ns("gstudy_template"), "Template", c("auto", "one_facet", "two_facet", "person_item_condition")), shiny::selectInput(ns("gstudy_decision"), "Coefficient", c("both", "relative", "absolute")),
    shiny::h4("Inference"), shiny::selectInput(ns("inference_method"), "Inference method", c("auto", "cluster_bootstrap", "parametric_bootstrap", "analytic", "none"), selected = "auto"), shiny::numericInput(ns("inference_reps"), "Bootstrap repetitions", value = 2000, min = 1, step = 1),
    shiny::actionButton(ns("run_analysis"), "Run validated engine analysis"), shiny::tableOutput(ns("analysis_issues")), shiny::verbatimTextOutput(ns("analysis_status"))
  )
}

mod_evidence_server <- function(id, design, fixed_module = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    result <- shiny::reactiveVal(NULL)
    notices <- shiny::reactiveVal(pair_app_notice_table(list()))
    shiny::observe({
      value <- design()
      if (is.null(value)) return()
      eligible <- value$eligible_modules$module[value$eligible_modules$eligible]
      labels <- ifelse(eligible == "generalizability", "generalizability (experimental M5)", eligible)
      selectable <- if (is.null(fixed_module)) eligible else intersect(eligible, fixed_module)
      if (!length(selectable)) selectable <- fixed_module
      select_labels <- labels[match(selectable, eligible)]
      shiny::updateSelectInput(session, "module", choices = stats::setNames(selectable, select_labels), selected = selectable[[1L]])
      configs <- value$pair_data$scoring_configs$scoring_config_id
      shiny::updateSelectInput(session, "target", choices = configs, selected = configs[[1L]])
      comparator_choices <- stats::setNames(c("", configs), c("Select comparator", configs))
      shiny::updateSelectInput(session, "comparator", choices = comparator_choices, selected = if (length(configs) > 1L) configs[[2L]] else "")
    })
    shiny::observeEvent(input$run_analysis, {
      shiny::req(design())
      captured <- pair_app_capture(pair_app_dispatch(design(), input), "evidence")
      result(captured$value); notices(pair_app_notice_table(captured$notices))
    })
    output$analysis_issues <- shiny::renderTable(notices(), striped = TRUE)
    output$analysis_status <- shiny::renderText({
      value <- result()
      if (is.null(value)) "No engine result is available."
      else paste("Engine result:", value$status, "|", value$analysis_id)
    })
    list(result = shiny::reactive(result()), issues = shiny::reactive(notices()))
  })
}

# Named module adapters retain the architecture's module boundary while sharing
# one presentation-only dispatch implementation.
mod_evidence_agreement_ui <- function(id) mod_evidence_ui(id, "agreement")
mod_evidence_agreement_server <- function(id, design) mod_evidence_server(id, design, "agreement")
mod_evidence_differences_ui <- function(id) mod_evidence_ui(id, "differences")
mod_evidence_differences_server <- function(id, design) mod_evidence_server(id, design, "differences")
mod_evidence_stability_ui <- function(id) mod_evidence_ui(id, "stability")
mod_evidence_stability_server <- function(id, design) mod_evidence_server(id, design, "stability")
mod_evidence_robustness_ui <- function(id) mod_evidence_ui(id, "robustness")
mod_evidence_robustness_server <- function(id, design) mod_evidence_server(id, design, "robustness")
mod_evidence_relations_ui <- function(id) mod_evidence_ui(id, "relations")
mod_evidence_relations_server <- function(id, design) mod_evidence_server(id, design, "relations")
mod_evidence_groups_ui <- function(id) mod_evidence_ui(id, "groups")
mod_evidence_groups_server <- function(id, design) mod_evidence_server(id, design, "groups")
mod_evidence_decisions_ui <- function(id) mod_evidence_ui(id, "decisions")
mod_evidence_decisions_server <- function(id, design) mod_evidence_server(id, design, "decisions")
mod_gstudy_ui <- function(id) mod_evidence_ui(id, "generalizability")
mod_gstudy_server <- function(id, design) mod_evidence_server(id, design, "generalizability")
