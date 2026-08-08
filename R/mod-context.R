pair_app_split <- function(value, numeric = FALSE, required = FALSE) {
  if (is.null(value) || !nzchar(trimws(value))) {
    if (required) pair_contract_error("This Shiny field requires an explicit value.")
    return(NULL)
  }
  values <- trimws(strsplit(value, ",", fixed = TRUE)[[1L]])
  values <- values[nzchar(values)]
  if (numeric) {
    values <- suppressWarnings(as.double(values))
    if (!length(values) || anyNA(values) || any(!is.finite(values))) {
      pair_contract_error("This Shiny field requires comma-separated finite numbers.")
    }
  }
  values
}

pair_app_number <- function(value, required = FALSE) {
  if (is.null(value) || !nzchar(trimws(value))) {
    if (required) pair_contract_error("This Shiny field requires an explicit finite number.")
    return(NULL)
  }
  out <- suppressWarnings(as.double(value))
  if (length(out) != 1L || is.na(out) || !is.finite(out)) {
    pair_contract_error("This Shiny field requires one finite number.")
  }
  out
}

pair_app_text <- function(value, required = FALSE) {
  if (is.null(value) || !length(value) || !nzchar(trimws(value[[1L]]))) {
    if (required) pair_contract_error("This Shiny field requires an explicit value.")
    return(NULL)
  }
  trimws(as.character(value[[1L]]))
}

pair_app_context_mode <- function(input) {
  if (identical(input$context_mode, "advanced")) "advanced" else "basic"
}

pair_app_advanced_declarations_active <- function(input) {
  enabled <- c(
    "aggregation_enabled", "reference_enabled", "decision_enabled", "group_enabled",
    "criterion_enabled", "robustness_enabled", "facet_enabled", "acceptance_enabled"
  )
  any(vapply(enabled, function(field) isTRUE(input[[field]]), logical(1)))
}

pair_app_context_from_inputs <- function(input) {
  mode <- pair_app_context_mode(input)
  scale <- switch(
    input$scale_type,
    binary = pair_scale("binary", pair_app_split(input$scale_categories, required = TRUE), input$positive_category),
    ordinal = pair_scale("ordinal", pair_app_split(input$scale_categories, required = TRUE), equal_spacing = isTRUE(input$equal_spacing)),
    continuous = pair_scale("continuous", limits = pair_app_split(input$scale_limits, numeric = TRUE))
  )
  aggregation <- NULL
  if (identical(mode, "advanced") && isTRUE(input$aggregation_enabled)) {
    aggregation <- pair_aggregation(
      unit = input$aggregation_unit, method = input$aggregation_method,
      min_coverage = if (identical(input$aggregation_missing, "available_with_coverage")) pair_app_number(input$aggregation_coverage, TRUE) else NULL,
      missing = input$aggregation_missing
    )
  }
  reference <- NULL
  if (identical(mode, "basic") && isTRUE(input$basic_reference_enabled)) {
    reference <- pair_reference(
      role = "comparator", construction = "single_rater",
      selector = pair_selector("human", scoring_config_id = pair_app_text(input$basic_reference_config, TRUE)),
      rationale = pair_app_text(input$basic_reference_rationale, TRUE)
    )
  } else if (identical(mode, "advanced") && isTRUE(input$reference_enabled)) {
    selector <- pair_selector(
      source = input$reference_source,
      scoring_config_id = if (nzchar(input$reference_config)) input$reference_config else NULL
    )
    evidence <- NULL
    if (identical(input$reference_role, "gold_standard")) {
      evidence <- pair_criterion_evidence(
        criterion_id = input$gold_criterion_id, source_identity = input$gold_source_identity,
        evidence_provenance = list(record_id = input$gold_provenance_id),
        independence_status = input$gold_independence, independence_rationale = input$gold_independence_rationale,
        timing_relation = input$gold_timing, timing_rationale = input$gold_timing_rationale,
        construct_alignment_rationale = input$gold_alignment_rationale,
        positive_class = input$gold_positive_class, positive_class_source = input$gold_positive_class_source,
        version = input$gold_version
      )
    }
    construction <- input$reference_construction
    provenance <- if (construction %in% c("external_consensus", "external_adjudication", "other_precomputed")) {
      list(process_id = input$reference_process_id, protocol_version = input$reference_protocol_version,
           participant_roles = input$reference_participant_roles, resolution_rule = input$reference_resolution_rule,
           constructed_at = input$reference_constructed_at, source_rating_linkage = input$reference_source_linkage)
    } else NULL
    reference <- pair_reference(
      role = input$reference_role, construction = construction, selector = selector,
      aggregation = if (construction == "computed_mean") pair_aggregation("response", "mean") else if (construction == "computed_majority") pair_aggregation("response", "majority") else NULL,
      construction_provenance = provenance, rationale = input$reference_rationale,
      criterion_evidence = evidence
    )
  }
  policy <- NULL
  if (identical(mode, "advanced") && isTRUE(input$decision_enabled)) {
    policy <- pair_decision_policy(
      cuts = pair_app_split(input$decision_cuts, numeric = TRUE, required = TRUE), boundary = input$decision_boundary,
      unit = input$decision_unit, labels = pair_app_split(input$decision_labels, required = TRUE),
      missing = input$decision_missing, higher_is_positive = isTRUE(input$decision_higher_positive)
    )
  }
  groups <- NULL
  if (identical(mode, "advanced") && isTRUE(input$group_enabled)) {
    groups <- list(
      specs = list(pair_group(input$group_variable, input$group_purpose, input$group_reference,
        isTRUE(input$group_authorized), input$group_basis,
        list(record_id = input$group_provenance))),
      privacy = pair_privacy(pair_app_number(input$privacy_min_cell, TRUE), isTRUE(input$privacy_complements), FALSE)
    )
  }
  criteria <- NULL
  if (identical(mode, "advanced") && isTRUE(input$criterion_enabled)) {
    criterion_scale <- if (identical(input$criterion_scale_type, scale$type)) scale else switch(
      input$criterion_scale_type,
      binary = pair_scale("binary", pair_app_split(input$criterion_categories, required = TRUE), input$criterion_positive),
      ordinal = pair_scale("ordinal", pair_app_split(input$criterion_categories, required = TRUE), isTRUE(input$criterion_equal_spacing)),
      continuous = pair_scale("continuous")
    )
    criterion_aggregation <- if (input$criterion_unit == "person") {
      pair_aggregation("person", input$criterion_aggregation_method, pair_app_number(input$criterion_coverage, TRUE), missing = "available_with_coverage")
    } else NULL
    criteria <- list(pair_criterion(
      input$criterion_id, input$criterion_unit, criterion_scale, input$criterion_direction,
      input$criterion_timing, input$criterion_source, list(record_id = input$criterion_provenance),
      input$criterion_independence, input$criterion_independence_rationale,
      input$criterion_construct_rationale, input$criterion_version, criterion_aggregation,
      input$criterion_relation
    ))
  }
  robustness <- NULL
  if (identical(mode, "advanced") && isTRUE(input$robustness_enabled)) {
    robustness <- list(pair_robustness_expectation(
      pair_app_split(input$robustness_condition_ids, required = TRUE), input$robustness_behavior,
      input$robustness_direction, input$robustness_review, input$robustness_rationale,
      if (nzchar(input$robustness_family)) input$robustness_family else NULL
    ))
  }
  facets <- NULL
  if (identical(mode, "advanced") && isTRUE(input$facet_enabled)) {
    facets <- list(pair_facet(input$facet_name, input$facet_role, input$facet_universe,
      levels = pair_app_split(input$facet_levels), sampling_unit = isTRUE(input$facet_sampling)))
  }
  acceptance <- list()
  if (identical(mode, "advanced") && isTRUE(input$acceptance_enabled)) {
    acceptance <- list(pair_acceptance_criterion(
      id = input$acceptance_id, module = input$acceptance_module,
      estimand = input$acceptance_estimand, metric = input$acceptance_metric,
      scope = input$acceptance_scope, operator = input$acceptance_operator,
      threshold = if (isTRUE(input$acceptance_has_threshold)) pair_app_number(input$acceptance_threshold, TRUE) else NULL,
      tolerance = if (isTRUE(input$acceptance_has_tolerance)) pair_app_number(input$acceptance_tolerance, TRUE) else NULL,
      uncertainty_rule = input$acceptance_uncertainty, min_coverage = pair_app_number(input$acceptance_coverage, TRUE),
      missing_policy = input$acceptance_missing, rationale = input$acceptance_rationale,
      owner = input$acceptance_owner, version = input$acceptance_version,
      registered_at = input$acceptance_registered_at, registration = input$acceptance_registration
    ))
  }
  audit_context(
    purpose = input$purpose, construct = input$construct, population = input$population,
    intended_use = input$intended_use, stakes = input$stakes, ai_role = input$ai_role,
    scale = scale, reference = reference, aggregation = aggregation, decision_policy = policy,
    groups = groups, external_criteria = criteria, facets = facets, robustness = robustness,
    acceptance_criteria = acceptance, plan_status = input$plan_status
  )
}

mod_context_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::h3("Audit context"),
    shiny::p("Every required field must be declared. Context-incomplete CLI fallback is intentionally unavailable here."),
    shiny::radioButtons(
      ns("context_mode"), "Context mode",
      choices = c("Basic" = "basic", "Advanced" = "advanced"),
      selected = "basic", inline = TRUE
    ),
    shiny::uiOutput(ns("advanced_active_notice")),
    shiny::h4("Basic audit context"),
    shiny::p("Basic mode contains the context needed for a standard AI\u2013human scoring audit."),
    shiny::textInput(ns("purpose"), "Purpose"), shiny::textInput(ns("construct"), "Construct"),
    shiny::textInput(ns("population"), "Population"), shiny::textInput(ns("intended_use"), "Intended use"),
    shiny::selectInput(ns("stakes"), "Stakes", c("low", "moderate", "high")),
    shiny::selectInput(ns("ai_role"), "AI role", c("research", "quality_assurance", "second_rater", "primary", "sole")),
    shiny::selectInput(ns("plan_status"), "Plan status", c("exploratory", "confirmatory")),
    shiny::h4("Scale"),
    shiny::selectInput(ns("scale_type"), "Scale type", c("binary", "ordinal", "continuous")),
    shiny::conditionalPanel(
      sprintf("input['%s'] === 'binary' || input['%s'] === 'ordinal'", ns("scale_type"), ns("scale_type")),
      shiny::textInput(ns("scale_categories"), "Categories, in order")
    ),
    shiny::conditionalPanel(
      sprintf("input['%s'] === 'binary'", ns("scale_type")),
      shiny::textInput(ns("positive_category"), "Positive category")
    ),
    shiny::conditionalPanel(
      sprintf("input['%s'] === 'ordinal'", ns("scale_type")),
      shiny::checkboxInput(ns("equal_spacing"), "Ordinal categories have an explicit equal-spacing contract", FALSE)
    ),
    shiny::conditionalPanel(
      sprintf("input['%s'] === 'continuous'", ns("scale_type")),
      shiny::textInput(ns("scale_limits"), "Continuous limits, if declared (lower, upper)")
    ),
    shiny::conditionalPanel(
      sprintf("input['%s'] === 'basic'", ns("context_mode")),
      shiny::h4("Optional human comparator"),
      shiny::checkboxInput(ns("basic_reference_enabled"), "Use a single human comparator", FALSE),
      shiny::textInput(ns("basic_reference_config"), "Human scoring configuration ID"),
      shiny::textInput(ns("basic_reference_rationale"), "Comparator rationale")
    ),
    shiny::conditionalPanel(
      sprintf("input['%s'] === 'advanced'", ns("context_mode")),
      shiny::uiOutput(ns("basic_reference_notice")),
      shiny::h4("Advanced declarations"),
      shiny::p("Advanced mode adds aggregation, external criteria, group/privacy, robustness, decision, facet, gold-standard, and acceptance-criterion declarations."),
      shiny::h5("Aggregation"), shiny::checkboxInput(ns("aggregation_enabled"), "Declare a context aggregation", FALSE),
    shiny::selectInput(ns("aggregation_unit"), "Aggregation unit", c("response", "person")),
    shiny::selectInput(ns("aggregation_method"), "Aggregation method", c("none", "sum", "mean", "majority")),
    shiny::selectInput(ns("aggregation_missing"), "Aggregation missingness", c("require_complete", "available_with_coverage")),
    shiny::textInput(ns("aggregation_coverage"), "Aggregation minimum coverage"),
    shiny::h5("Full reference construction"), shiny::checkboxInput(ns("reference_enabled"), "Declare a reference construction", FALSE),
    shiny::selectInput(ns("reference_role"), "Reference role", c("comparator", "operational_reference", "gold_standard")),
    shiny::selectInput(ns("reference_construction"), "Reference construction", c("single_rater", "computed_mean", "computed_majority", "external_consensus", "external_adjudication", "other_precomputed")),
    shiny::selectInput(ns("reference_source"), "Reference source", c("human", "ai")), shiny::textInput(ns("reference_config"), "Reference scoring configuration ID"),
    shiny::textInput(ns("reference_rationale"), "Reference rationale"),
    shiny::textInput(ns("reference_process_id"), "External reference process ID"), shiny::textInput(ns("reference_protocol_version"), "External reference protocol version"),
    shiny::textInput(ns("reference_participant_roles"), "External reference participant roles"), shiny::textInput(ns("reference_resolution_rule"), "External reference resolution rule"), shiny::textInput(ns("reference_constructed_at"), "External reference construction date/time"), shiny::textInput(ns("reference_source_linkage"), "External reference source-rating linkage"),
    shiny::h5("Gold-standard structural evidence (required only when selected)"),
    shiny::textInput(ns("gold_criterion_id"), "Criterion ID"), shiny::textInput(ns("gold_source_identity"), "Source identity"), shiny::textInput(ns("gold_provenance_id"), "Evidence provenance record ID"),
    shiny::selectInput(ns("gold_independence"), "Independence", c("independent", "partially_independent", "not_independent", "unknown")), shiny::textInput(ns("gold_independence_rationale"), "Independence rationale"),
    shiny::selectInput(ns("gold_timing"), "Timing relation", c("before_target", "concurrent", "after_target", "historical", "other")), shiny::textInput(ns("gold_timing_rationale"), "Timing rationale"), shiny::textInput(ns("gold_alignment_rationale"), "Construct-alignment rationale"), shiny::textInput(ns("gold_positive_class"), "Positive class"), shiny::textInput(ns("gold_positive_class_source"), "Positive-class source"), shiny::textInput(ns("gold_version"), "Evidence version"),
    shiny::h5("Operational decision policy"), shiny::checkboxInput(ns("decision_enabled"), "Declare an operational decision policy", FALSE),
    shiny::textInput(ns("decision_cuts"), "Decision cuts"), shiny::selectInput(ns("decision_boundary"), "Boundary", c("lower_inclusive", "upper_inclusive")), shiny::selectInput(ns("decision_unit"), "Decision unit", c("response", "person")), shiny::textInput(ns("decision_labels"), "Decision labels"), shiny::selectInput(ns("decision_missing"), "No-score handling", c("error", "no_score_category", "manual_review", "complete_case")), shiny::checkboxInput(ns("decision_higher_positive"), "Higher category is positive", TRUE),
    shiny::h5("Authorized groups and privacy"), shiny::checkboxInput(ns("group_enabled"), "Declare one authorized group diagnostic", FALSE), shiny::textInput(ns("group_variable"), "Persons-table group variable"), shiny::textInput(ns("group_purpose"), "Group diagnostic purpose"), shiny::textInput(ns("group_reference"), "Predeclared reference level"), shiny::checkboxInput(ns("group_authorized"), "I attest this use is authorized", FALSE), shiny::textInput(ns("group_basis"), "Authorization basis"), shiny::textInput(ns("group_provenance"), "Authorization provenance record ID"), shiny::textInput(ns("privacy_min_cell"), "Disclosure minimum reportable cell"), shiny::checkboxInput(ns("privacy_complements"), "Suppress complementary totals", TRUE),
    shiny::h5("External criterion"), shiny::checkboxInput(ns("criterion_enabled"), "Declare one external criterion", FALSE), shiny::textInput(ns("criterion_id"), "Criterion ID"), shiny::selectInput(ns("criterion_unit"), "Criterion unit", c("response", "person")), shiny::selectInput(ns("criterion_scale_type"), "Criterion scale type", c("binary", "ordinal", "continuous")), shiny::textInput(ns("criterion_categories"), "Criterion categories"), shiny::textInput(ns("criterion_positive"), "Criterion positive category"), shiny::checkboxInput(ns("criterion_equal_spacing"), "Criterion ordinal equal spacing", FALSE), shiny::selectInput(ns("criterion_direction"), "Expected direction", c("unspecified", "higher", "lower")), shiny::selectInput(ns("criterion_timing"), "Criterion timing", c("before_target", "concurrent", "after_target", "historical", "other")), shiny::textInput(ns("criterion_source"), "Criterion source"), shiny::textInput(ns("criterion_provenance"), "Criterion provenance record ID"), shiny::selectInput(ns("criterion_independence"), "Criterion independence", c("independent", "partially_independent", "not_independent", "unknown")), shiny::textInput(ns("criterion_independence_rationale"), "Criterion independence rationale"), shiny::textInput(ns("criterion_construct_rationale"), "Criterion construct rationale"), shiny::textInput(ns("criterion_version"), "Criterion version"), shiny::selectInput(ns("criterion_relation"), "Target relation", c("independent_source", "partially_derived", "algebraic_derivative", "unknown")), shiny::selectInput(ns("criterion_aggregation_method"), "Person criterion aggregation method", c("mean", "sum", "majority")), shiny::textInput(ns("criterion_coverage"), "Person criterion aggregation minimum coverage"),
    shiny::h5("Robustness expectation"), shiny::checkboxInput(ns("robustness_enabled"), "Declare one robustness expectation", FALSE), shiny::textInput(ns("robustness_condition_ids"), "Canonical condition IDs"), shiny::selectInput(ns("robustness_behavior"), "Expected behavior", c("invariant", "change", "increase", "decrease")), shiny::selectInput(ns("robustness_direction"), "Expected direction", c("not_applicable", "higher", "lower", "either")), shiny::selectInput(ns("robustness_review"), "Construct review", c("approved", "rejected", "not_reviewed")), shiny::textInput(ns("robustness_rationale"), "Expectation rationale"), shiny::textInput(ns("robustness_family"), "Family ID (optional)"),
    shiny::h5("Facet"), shiny::checkboxInput(ns("facet_enabled"), "Declare one facet", FALSE), shiny::textInput(ns("facet_name"), "Facet name"), shiny::selectInput(ns("facet_role"), "Facet role", c("random", "fixed", "replicate")), shiny::textInput(ns("facet_universe"), "Facet universe"), shiny::textInput(ns("facet_levels"), "Declared facet levels (optional)"), shiny::checkboxInput(ns("facet_sampling"), "Facet is a sampling unit", FALSE),
    shiny::h5("Acceptance criterion"), shiny::checkboxInput(ns("acceptance_enabled"), "Register one acceptance criterion", FALSE), shiny::textInput(ns("acceptance_id"), "Acceptance criterion ID"), shiny::selectInput(ns("acceptance_module"), "Acceptance module", c("agreement", "differences", "stability", "robustness", "relations", "groups", "decisions", "generalizability")), shiny::textInput(ns("acceptance_estimand"), "Exact estimand ID"), shiny::textInput(ns("acceptance_metric"), "Exact metric ID"), shiny::textInput(ns("acceptance_scope"), "Declared scope"), shiny::selectInput(ns("acceptance_operator"), "Comparison operator", c(">=", ">", "<=", "<", "==", "within")), shiny::checkboxInput(ns("acceptance_has_threshold"), "Supply threshold", FALSE), shiny::textInput(ns("acceptance_threshold"), "Threshold"), shiny::checkboxInput(ns("acceptance_has_tolerance"), "Supply tolerance", FALSE), shiny::textInput(ns("acceptance_tolerance"), "Tolerance"), shiny::selectInput(ns("acceptance_uncertainty"), "Uncertainty rule", c("point_estimate", "lower_ci", "upper_ci", "confidence_interval", "equivalence_interval")), shiny::textInput(ns("acceptance_coverage"), "Acceptance minimum coverage"), shiny::textInput(ns("acceptance_missing"), "Missing-data policy"), shiny::textInput(ns("acceptance_rationale"), "Rationale"), shiny::textInput(ns("acceptance_owner"), "Owner"), shiny::textInput(ns("acceptance_version"), "Version"), shiny::textInput(ns("acceptance_registered_at"), "Registration date/time"), shiny::selectInput(ns("acceptance_registration"), "Registration declaration", c("predeclared", "post_hoc")),
    ),
    shiny::actionButton(ns("build_context"), "Validate full context"), shiny::tableOutput(ns("context_issues")), shiny::verbatimTextOutput(ns("context_status"))
  )
}

mod_context_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    context <- shiny::reactiveVal(NULL)
    notices <- shiny::reactiveVal(pair_app_notice_table(list()))
    output$advanced_active_notice <- shiny::renderUI({
      if (identical(pair_app_context_mode(input), "basic") && pair_app_advanced_declarations_active(input)) {
        return(shiny::tags$p(
          role = "status", class = "text-warning",
          "Advanced declarations are active. Switch to Advanced mode to review or edit them; they are not included in Basic validation."
        ))
      }
      NULL
    })
    output$basic_reference_notice <- shiny::renderUI({
      if (identical(pair_app_context_mode(input), "advanced") && isTRUE(input$basic_reference_enabled)) {
        return(shiny::tags$p(
          role = "status", class = "text-warning",
          "A Basic human comparator is active. Switch to Basic mode to review or edit it; it is not included in Advanced validation."
        ))
      }
      NULL
    })
    shiny::observeEvent(input$build_context, {
      captured <- pair_app_capture(pair_app_context_from_inputs(input), "context")
      context(captured$value); notices(pair_app_notice_table(captured$notices))
    })
    output$context_issues <- shiny::renderTable(notices(), striped = TRUE)
    output$context_status <- shiny::renderText(if (is.null(context())) "A complete context has not been validated." else paste("Validated context:", context()$context_id))
    list(context = shiny::reactive(context()), issues = shiny::reactive(notices()))
  })
}
