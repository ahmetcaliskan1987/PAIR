.pair_estimability_reason_codes <- c(
  "no_matched_pairs",
  "insufficient_units",
  "insufficient_clusters",
  "single_observed_category",
  "zero_variance",
  "empty_stratum",
  "zero_denominator",
  "bootstrap_failure_limit",
  "singular_model",
  "nonidentifiable_variance_component",
  "multiway_inference_not_supported_v0_1",
  "inference_contract_not_validated"
)

pair_estimability_reason_codes <- function() {
  .pair_estimability_reason_codes
}

pair_assert_estimability_reason <- function(code, allow_na = FALSE) {
  if (allow_na && length(code) == 1L && is.na(code)) return(invisible(code))
  if (!pair_is_scalar_character(code) || !code %in% .pair_estimability_reason_codes) {
    pair_contract_error("Unknown estimability reason code.", "reason_code")
  }
  invisible(code)
}

pair_method_record <- function(
  method_id,
  metric_definition,
  estimator_or_model,
  missing_data_rule,
  ci_method = "percentile_cluster_bootstrap",
  backend_id = "pair_native",
  backend_version = as.character(utils::packageVersion("PAIR")),
  weights_or_categories = list(),
  backend_parameters = list(),
  inference_validation_id = NA_character_,
  auto_inference_enabled = FALSE
) {
  for (nm in c(
    "method_id", "metric_definition", "estimator_or_model",
    "missing_data_rule", "ci_method", "backend_id", "backend_version"
  )) {
    pair_assert_scalar_character(get(nm), nm)
  }
  pair_assert_flag(auto_inference_enabled, "auto_inference_enabled")
  if (!is.na(inference_validation_id)) {
    pair_assert_scalar_character(inference_validation_id, "inference_validation_id")
  }
  if (!pair_is_inert_value(weights_or_categories) || !pair_is_inert_value(backend_parameters)) {
    pair_contract_error("Method provenance parameters must be inert.", "backend_parameters")
  }
  tibble::tibble(
    method_id = method_id,
    metric_definition = metric_definition,
    weights_or_categories = list(weights_or_categories),
    estimator_or_model = estimator_or_model,
    missing_data_rule = missing_data_rule,
    ci_method = ci_method,
    backend_id = backend_id,
    backend_version = backend_version,
    backend_parameters = list(backend_parameters),
    inference_validation_id = inference_validation_id,
    auto_inference_enabled = auto_inference_enabled
  )
}

pair_normalize_methods <- function(methods) {
  required <- names(.pair_result_table_columns$methods)
  if (!is.data.frame(methods) || !all(required %in% names(methods))) {
    pair_contract_error("Method registry rows do not satisfy the result provenance contract.", "methods")
  }
  methods <- tibble::as_tibble(methods)[, required]
  if (!nrow(methods) || anyNA(methods$method_id) || anyDuplicated(methods$method_id)) {
    pair_contract_error("Method IDs must be non-missing and unique.", "methods")
  }
  methods[pair_order_utf8(methods$method_id), , drop = FALSE]
}

pair_normalize_estimands <- function(estimands, methods) {
  required <- c("estimand_id", "metric", "method_id")
  if (!is.data.frame(estimands) || !all(required %in% names(estimands))) {
    pair_contract_error("Estimand specification requires estimand_id, metric, and method_id.", "estimands")
  }
  out <- tibble::as_tibble(estimands)
  if (!"primary" %in% names(out)) out$primary <- TRUE
  if (!"required" %in% names(out)) out$required <- TRUE
  if (!"stratum" %in% names(out)) out$stratum <- NA_character_
  out <- out[, c("estimand_id", "metric", "method_id", "primary", "required", "stratum")]
  if (!nrow(out) || anyNA(out$estimand_id) || anyNA(out$metric) || anyNA(out$method_id) ||
      anyDuplicated(out$estimand_id) || !all(out$method_id %in% methods$method_id) ||
      !is.logical(out$primary) || anyNA(out$primary) ||
      !is.logical(out$required) || anyNA(out$required)) {
    pair_contract_error("Invalid or non-unique estimand specification.", "estimands")
  }
  if (!any(out$primary) || !any(out$required)) {
    pair_contract_error("An analysis plan requires at least one primary and one required estimand.", "estimands")
  }
  out[pair_order_utf8(out$estimand_id), , drop = FALSE]
}

pair_normalize_contrasts <- function(contrasts, estimands) {
  if (is.null(contrasts) || (is.list(contrasts) && !length(contrasts))) return(list())
  if (!is.list(contrasts) || is.null(names(contrasts)) || any(!nzchar(names(contrasts))) ||
      anyDuplicated(names(contrasts))) {
    pair_contract_error("Contrasts must be a uniquely named list of coefficient vectors.", "contrasts")
  }
  if (!all(names(contrasts) %in% estimands$estimand_id)) {
    pair_contract_error("Every contrast name must be a planned estimand ID.", "contrasts")
  }
  out <- lapply(contrasts, function(x) {
    if (!is.numeric(x) || !length(x) || is.null(names(x)) || anyNA(x) ||
        any(!is.finite(x)) || any(!nzchar(names(x))) || anyDuplicated(names(x))) {
      pair_contract_error("Contrast coefficients must be finite, named, and unique.", "contrasts")
    }
    x[pair_order_utf8(names(x))]
  })
  out[pair_order_utf8(names(out))]
}

pair_resolve_selector_for_plan <- function(selector, design, name) {
  if (is.null(selector)) return(NULL)
  configs <- design$pair_data$scoring_configs
  if (is.character(selector)) {
    if (!length(selector) || anyNA(selector) || any(!nzchar(selector))) {
      pair_contract_error("Character selectors must contain explicit configuration IDs.", name)
    }
    selected <- pair_ordered_names(unique(selector))
    if (!all(selected %in% configs$scoring_config_id)) {
      pair_contract_error("Selector refers to an unknown scoring configuration.", name)
    }
    return(list(scoring_config_id = selected))
  }
  if (!inherits(selector, "pair_selector_spec")) {
    pair_contract_error("Target/comparator must be a selector or configuration ID.", name)
  }
  keep <- configs$source == selector$source
  for (field in c("rater_id", "scoring_config_id", "model_id", "prompt_id")) {
    requested <- selector[[field]]
    if (!is.null(requested)) keep <- keep & configs[[field]] %in% requested
  }
  if (!is.null(selector$run_id)) {
    runs <- design$pair_data$ratings$run_id
    config_runs <- unique(design$pair_data$ratings$scoring_config_id[runs %in% selector$run_id])
    keep <- keep & configs$scoring_config_id %in% config_runs
  }
  ids <- pair_ordered_names(configs$scoring_config_id[keep])
  if (!length(ids)) pair_contract_error("Selector matches no scoring configuration.", name)
  list(
    source = selector$source,
    scoring_config_id = ids,
    rater_id = selector$rater_id,
    model_id = selector$model_id,
    prompt_id = selector$prompt_id,
    run_id = selector$run_id
  )
}

pair_design_unit_frame <- function(design) {
  frame <- design$pair_data$responses
  for (table_name in c("persons", "items")) {
    table <- design$pair_data[[table_name]]
    if (is.null(table)) next
    key <- if (table_name == "persons") "person_id" else "item_id"
    extension <- setdiff(names(table), names(frame))
    if (!length(extension)) next
    lookup <- table[, c(key, extension), drop = FALSE]
    match_index <- match(frame[[key]], lookup[[key]])
    for (column in extension) frame[[column]] <- lookup[[column]][match_index]
  }
  frame
}

pair_cluster_nested_within <- function(lower, higher) {
  valid <- !is.na(lower) & !is.na(higher)
  if (!any(valid)) return(FALSE)
  mapping <- split(higher[valid], lower[valid])
  all(vapply(mapping, function(x) length(unique(x)) == 1L, logical(1)))
}

pair_sampling_candidates <- function(design) {
  facets <- design$context$facets
  declared <- vapply(facets, function(x) isTRUE(x$sampling_unit), logical(1))
  names <- unique(vapply(facets[declared], `[[`, character(1), "name"))
  if (length(names)) return(pair_ordered_names(names))
  responses <- design$pair_data$responses
  repeated_person <- anyDuplicated(responses$person_id) > 0L
  if (repeated_person) "person_id" else "response_id"
}

pair_resolve_auto_cluster <- function(design) {
  frame <- pair_design_unit_frame(design)
  candidates <- pair_sampling_candidates(design)
  absent <- setdiff(candidates, names(frame))
  if (length(absent)) {
    pair_contract_error("Declared sampling cluster is absent from canonical design data.", "clusters")
  }
  if (length(candidates) == 1L) {
    cluster <- candidates[[1L]]
    return(list(
      cluster = cluster,
      cluster_definition = cluster,
      n_clusters = as.integer(length(unique(frame[[cluster]][!is.na(frame[[cluster]])]))),
      status = "complete",
      reason_code = NA_character_,
      decision = if (cluster == "response_id") "independent_response" else "single_sampling_universe"
    ))
  }
  highest <- candidates[vapply(candidates, function(candidate) {
    all(vapply(setdiff(candidates, candidate), function(other) {
      pair_cluster_nested_within(frame[[other]], frame[[candidate]])
    }, logical(1)))
  }, logical(1))]
  if (length(highest) == 1L) {
    cluster <- highest[[1L]]
    return(list(
      cluster = cluster,
      cluster_definition = paste0(cluster, " (highest declared nested sampling unit)"),
      n_clusters = as.integer(length(unique(frame[[cluster]][!is.na(frame[[cluster]])]))),
      status = "complete",
      reason_code = NA_character_,
      decision = "nested_higher_cluster"
    ))
  }
  list(
    cluster = NULL,
    cluster_definition = paste(candidates, collapse = " + "),
    n_clusters = as.integer(NA),
    status = "not_estimable",
    reason_code = "multiway_inference_not_supported_v0_1",
    decision = "crossed_sampled_universes"
  )
}

pair_resolve_inference_plan <- function(design, inference, methods, module = NULL) {
  if (!inherits(inference, "pair_inference")) {
    pair_contract_error("Inference must be created by pair_inference().", "inference")
  }
  if (inference$method == "none") {
    return(list(
      request = inference, method = "none", ci_type = "none", cluster = NULL,
      cluster_definition = "none", n_clusters = as.integer(NA),
      status = "complete", reason_code = NA_character_,
      dispatch = "user_requested_none",
      contract_version = pair_contract_version("inference_contract")
    ))
  }
  if (identical(module, "generalizability")) {
    if (inference$method %in% c("cluster_bootstrap", "analytic")) {
      pair_contract_error(
        "Experimental G-study supports only parametric bootstrap or no inference in v0.1.",
        "inference"
      )
    }
    if (inference$method == "auto" && !all(methods$auto_inference_enabled)) {
      return(list(
        request = inference, method = "parametric_bootstrap", ci_type = "percentile",
        cluster = NULL, cluster_definition = "G-study Gaussian template",
        n_clusters = as.integer(NA), status = "not_estimable",
        reason_code = "inference_contract_not_validated",
        dispatch = "metric_validation_required",
        contract_version = pair_contract_version("inference_contract")
      ))
    }
    return(list(
      request = inference, method = "parametric_bootstrap", ci_type = "percentile",
      cluster = NULL, cluster_definition = "G-study Gaussian template",
      n_clusters = as.integer(NA), status = "complete", reason_code = NA_character_,
      dispatch = if (inference$method == "auto") "gstudy_parametric_bootstrap_auto" else "gstudy_parametric_bootstrap_explicit",
      contract_version = pair_contract_version("inference_contract")
    ))
  }
  if (inference$method %in% c("parametric_bootstrap", "analytic")) {
    pair_contract_error(
      "This analysis plan has no registered M2 executor for the requested inference method.",
      "inference"
    )
  }
  if (inference$method == "auto" && !all(methods$auto_inference_enabled)) {
    return(list(
      request = inference, method = "cluster_bootstrap", ci_type = "percentile",
      cluster = NULL, cluster_definition = "not dispatched",
      n_clusters = as.integer(NA), status = "not_estimable",
      reason_code = "inference_contract_not_validated",
      dispatch = "metric_validation_required",
      contract_version = pair_contract_version("inference_contract")
    ))
  }
  if (!identical(inference$clusters, "auto")) {
    if (length(inference$clusters) != 1L) {
      pair_contract_error("Crossed explicit clusters are unsupported in v0.1.", "clusters")
    }
    frame <- pair_design_unit_frame(design)
    cluster <- inference$clusters[[1L]]
    if (!cluster %in% names(frame)) {
      pair_contract_error("Explicit cluster is absent from the design.", "clusters")
    }
    resolved <- list(
      cluster = cluster,
      cluster_definition = cluster,
      n_clusters = as.integer(length(unique(frame[[cluster]][!is.na(frame[[cluster]])]))),
      status = "complete", reason_code = NA_character_, decision = "explicit_cluster"
    )
  } else {
    resolved <- pair_resolve_auto_cluster(design)
  }
  if (identical(resolved$status, "complete") && resolved$n_clusters < 2L) {
    resolved$status <- "not_estimable"
    resolved$reason_code <- "insufficient_clusters"
  }
  c(
    list(
      request = inference,
      method = "cluster_bootstrap",
      ci_type = "percentile"
    ),
    resolved,
    list(contract_version = pair_contract_version("inference_contract"))
  )
}

pair_reference_policy_snapshot <- function(reference_policy, context) {
  reference <- if (is.null(reference_policy)) context$reference else reference_policy
  if (is.null(reference)) {
    return(list(
      role = "none", construction = NA_character_,
      context_reference = is.null(reference_policy)
    ))
  }
  if (!inherits(reference, "pair_reference_spec")) {
    pair_contract_error("Reference policy must be a validated pair_reference specification.", "reference_policy")
  }
  list(
    role = reference$role,
    construction = reference$construction,
    selector = reference$selector,
    construction_provenance = reference$construction_provenance,
    criterion_evidence = reference$criterion_evidence,
    rationale = reference$rationale,
    context_reference = is.null(reference_policy)
  )
}

pair_new_analysis_plan <- function(fields) {
  fields$schema_version <- pair_contract_version("analysis_plan_schema")
  fields$contract_version <- pair_contract_version("analysis_plan_contract")
  identity <- fields[c(setdiff(names(fields), "plan_id"))]
  fields$plan_id <- paste0("plan_", pair_fingerprint_object("PAIR-analysis-plan", identity))
  fields <- fields[c("plan_id", "schema_version", "contract_version", setdiff(
    names(fields), c("plan_id", "schema_version", "contract_version")
  ))]
  structure(fields, class = "pair_analysis_plan")
}

pair_build_analysis_plan <- function(
  design,
  question,
  module,
  target,
  comparator = NULL,
  scope,
  unit = c("response", "person"),
  reference_policy = NULL,
  estimands,
  methods,
  metric_selection = NULL,
  aggregation = NULL,
  inference = pair_inference(),
  selectors = list(),
  strata = NULL,
  conditions = NULL,
  contrasts = list()
) {
  if (!inherits(design, "pair_design")) {
    pair_contract_error("Analysis plans require a validated pair_design.", "design")
  }
  pair_assert_scalar_character(question, "question")
  pair_assert_choice(
    module,
    c("agreement", "differences", "stability", "robustness", "relations", "groups", "decisions", "generalizability"),
    "module"
  )
  pair_assert_scalar_character(scope, "scope")
  if (is.null(target)) {
    pair_contract_error("Analysis plans require an explicit target selector.", "target")
  }
  unit <- pair_match_arg(unit, c("response", "person"), "unit")
  methods <- pair_normalize_methods(methods)
  estimands <- pair_normalize_estimands(estimands, methods)
  if (!is.null(metric_selection)) {
    if (!inherits(metric_selection, "pair_metric_selection") ||
        !identical(metric_selection$module, module)) {
      pair_contract_error(
        "Metric selection must be a canonical selection for the requested module.",
        "metric_selection"
      )
    }
    if (!all(estimands$metric %in% metric_selection$metrics)) {
      pair_contract_error(
        "Every planned estimand metric must occur in the canonical metric selection.",
        "estimands"
      )
    }
  }
  contrasts <- pair_normalize_contrasts(contrasts, estimands)
  if (is.null(aggregation)) aggregation <- pair_aggregation(unit = unit, method = "none")
  if (!inherits(aggregation, "pair_aggregation_spec")) {
    pair_contract_error("Aggregation must be a validated pair_aggregation specification.", "aggregation")
  }
  if (!is.list(selectors) || (!is.null(names(selectors)) && any(!nzchar(names(selectors))))) {
    pair_contract_error("Additional selectors must be a named list.", "selectors")
  }
  normalized_selectors <- lapply(selectors, pair_resolve_selector_for_plan, design = design, name = "selectors")
  if (length(normalized_selectors) && !is.null(names(normalized_selectors))) {
    normalized_selectors <- normalized_selectors[pair_order_utf8(names(normalized_selectors))]
  }
  if (!is.null(strata)) {
    if (!is.character(strata) || anyNA(strata) || any(!nzchar(strata))) {
      pair_contract_error("Strata must be explicit character field names.", "strata")
    }
    strata <- pair_ordered_names(unique(strata))
  }
  if (!is.null(conditions)) {
    if (!is.character(conditions) || anyNA(conditions) || any(!nzchar(conditions))) {
      pair_contract_error("Conditions must be explicit identifiers.", "conditions")
    }
    conditions <- pair_ordered_names(unique(conditions))
  }
  resolved_inference <- pair_resolve_inference_plan(design, inference, methods, module = module)
  pair_new_analysis_plan(list(
    question = question,
    module = module,
    target = pair_resolve_selector_for_plan(target, design, "target"),
    comparator = pair_resolve_selector_for_plan(comparator, design, "comparator"),
    scope = scope,
    unit = unit,
    reference_policy = pair_reference_policy_snapshot(reference_policy, design$context),
    estimands = estimands,
    metric_selection = metric_selection,
    aggregation = aggregation,
    inference = resolved_inference,
    selectors = normalized_selectors,
    strata = strata,
    conditions = conditions,
    contrasts = contrasts,
    design_id = design$design_id,
    data_fingerprint = design$data_fingerprint,
    context_id = design$context$context_id,
    auto_dispatch = if (is.null(metric_selection)) {
      list(
        registry_version = pair_contract_version("method_registry"),
        decision = "explicit_internal_estimand_contract",
        optional_dependency_independent = TRUE
      )
    } else {
      metric_selection$auto_dispatch
    },
    contracts = list(
      estimand = pair_contract_version("estimand_contract"),
      backend_registry = pair_contract_version("backend_registry"),
      method_registry = pair_contract_version("method_registry"),
      inference = pair_contract_version("inference_contract"),
      resample = pair_contract_version("resample_contract"),
      rng = pair_contract_version("rng_contract"),
      acceptance = pair_contract_version("acceptance_contract")
    ),
    methods = methods
  ))
}
