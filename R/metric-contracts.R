.pair_metric_order <- c(
  "exact_agreement", "confusion_2x2", "cohen_kappa",
  "adjacent_agreement", "linear_weighted_kappa", "quadratic_weighted_kappa",
  "transition_matrix", "mean_paired_difference", "mae", "rmse", "lin_ccc",
  "bland_altman_mean_difference", "bland_altman_limits_of_agreement",
  "higher_proportion", "equal_proportion", "lower_proportion",
  "transition_probabilities", "conditional_transition_pattern",
  "spread_compression_pattern", "extreme_category_inward_movement",
  "mean_signed_difference", "median_signed_difference",
  "conditional_mean_difference", "calibration_intercept", "calibration_slope",
  "bland_altman_trend", "response_switch_rate", "transition_information",
  "facet_pair_coverage", "within_response_range", "within_response_sd",
  "within_response_mad", "category_step_distance", "repeatability_coefficient",
  "gwet_ac1", "gwet_ac2_linear", "gwet_ac2_quadratic"
)

.pair_metric_method_definitions <- tibble::tribble(
  ~metric, ~method_id, ~exact_definition, ~formula, ~output_contract,
  "category_step_distance",
  "pair_category_step_distance_v1",
  "Absolute distance between canonical ordered-category indices for a matched score pair.",
  "d_i = abs(index(y_i,target) - index(y_i,comparator))",
  "Category steps; never score units, MAE, or an equal-spacing claim.",
  "within_response_range",
  "pair_within_response_range_v1",
  "Per-response observed range across eligible repeated scores.",
  "range_i = max_j(y_ij) - min_j(y_ij)",
  "Response-level score-unit distribution; no composite stability score.",
  "within_response_sd",
  "pair_within_response_sd_v1",
  "Per-response sample standard deviation across eligible repeated scores.",
  "sd_i = sqrt(sum_j((y_ij - mean_j(y_ij))^2) / (n_i - 1)); n_i >= 2",
  "Response-level score-unit distribution; undefined when n_i < 2.",
  "within_response_mad",
  "pair_within_response_mad_v1",
  "Per-response raw median absolute deviation across eligible repeated scores.",
  "mad_i = median_j(abs(y_ij - median_j(y_ij)))",
  "Response-level score-unit distribution; no normal-consistency multiplier.",
  "repeatability_coefficient",
  "pair_repeatability_coefficient_rc95_v1",
  "Pooled within-response variance and the approximate 95% absolute difference limit for two exchangeable same-condition repeats.",
  paste(
    "s_w^2 = sum_i sum_j((y_ij - mean_j(y_ij))^2) / sum_i(n_i - 1);",
    "RC95 = stats::qnorm(0.975) * sqrt(2) * sqrt(s_w^2)"
  ),
  paste(
    "Score-unit limit; explicit repeatability metric only, with no universal",
    "acceptance threshold and no generic high-is-good reliability interpretation."
  )
)

pair_metric_method_definitions <- function(metrics = NULL) {
  out <- .pair_metric_method_definitions
  out$registry_version <- pair_contract_version("method_registry")
  if (!is.null(metrics)) {
    out <- out[out$metric %in% metrics, , drop = FALSE]
  }
  out[pair_order_utf8(out$method_id), , drop = FALSE]
}

pair_scale_contract_key <- function(scale) {
  if (!inherits(scale, "pair_scale_spec")) {
    pair_contract_error("Metric selection requires a validated score scale.", "scale")
  }
  if (scale$type != "ordinal") return(scale$type)
  if (isTRUE(scale$equal_spacing)) "ordinal_equal" else "ordinal_non_equal"
}

pair_agreement_auto_metrics <- function(scale_key) {
  switch(
    scale_key,
    binary = c("exact_agreement", "confusion_2x2", "cohen_kappa"),
    ordinal_non_equal = c(
      "exact_agreement", "adjacent_agreement", "linear_weighted_kappa",
      "quadratic_weighted_kappa", "transition_matrix"
    ),
    ordinal_equal = c(
      "exact_agreement", "adjacent_agreement", "linear_weighted_kappa",
      "quadratic_weighted_kappa", "transition_matrix", "mae", "rmse"
    ),
    continuous = c(
      "mean_paired_difference", "mae", "rmse", "lin_ccc",
      "bland_altman_mean_difference", "bland_altman_limits_of_agreement"
    )
  )
}

pair_metric_contract_row <- function(module, scale_key, mode = NA_character_) {
  if (module == "agreement") {
    auto <- pair_agreement_auto_metrics(scale_key)
    optional <- switch(
      scale_key,
      binary = "gwet_ac1",
      ordinal_non_equal = c(
        "category_step_distance", "gwet_ac2_linear", "gwet_ac2_quadratic"
      ),
      ordinal_equal = c(
        "category_step_distance", "gwet_ac2_linear", "gwet_ac2_quadratic"
      ),
      continuous = character()
    )
  } else if (module == "differences") {
    auto <- switch(
      scale_key,
      binary = c(
        "higher_proportion", "equal_proportion", "lower_proportion",
        "transition_probabilities", "conditional_transition_pattern",
        "spread_compression_pattern", "extreme_category_inward_movement"
      ),
      ordinal_non_equal = c(
        "higher_proportion", "equal_proportion", "lower_proportion",
        "transition_probabilities", "conditional_transition_pattern",
        "spread_compression_pattern", "extreme_category_inward_movement"
      ),
      ordinal_equal = c(
        "mean_signed_difference", "median_signed_difference", "mae", "rmse",
        "conditional_mean_difference", "calibration_intercept", "calibration_slope",
        "spread_compression_pattern", "bland_altman_trend"
      ),
      continuous = c(
        "mean_signed_difference", "median_signed_difference", "mae", "rmse",
        "conditional_mean_difference", "calibration_intercept", "calibration_slope",
        "spread_compression_pattern", "bland_altman_trend"
      )
    )
    optional <- if (scale_key %in% c("ordinal_non_equal", "ordinal_equal")) {
      "category_step_distance"
    } else {
      character()
    }
  } else if (module == "stability") {
    pair_assert_choice(mode, c("repeatability", "reproducibility"), "mode")
    auto <- c(
      pair_agreement_auto_metrics(scale_key),
      "response_switch_rate", "transition_information", "facet_pair_coverage"
    )
    if (scale_key %in% c("ordinal_equal", "continuous")) {
      auto <- c(
        auto, "within_response_range", "within_response_sd", "within_response_mad"
      )
    }
    optional <- if (scale_key %in% c("ordinal_non_equal", "ordinal_equal")) {
      "category_step_distance"
    } else {
      character()
    }
    if (mode == "repeatability" && scale_key %in% c("ordinal_equal", "continuous")) {
      optional <- c(optional, "repeatability_coefficient")
    }
  } else {
    pair_contract_error("Metric selection is not registered for this module.", "module")
  }
  list(auto = unique(auto), optional = unique(optional))
}

pair_differences_diagnostic_contract <- function(scale) {
  scale_key <- pair_scale_contract_key(scale)
  diagnostics <- c(
    "conditional_transition_pattern",
    "spread_compression_pattern",
    "extreme_category_inward_movement"
  )
  if (scale_key %in% c("ordinal_equal", "continuous")) {
    diagnostics <- c(diagnostics, "conditional_mean_difference")
  }
  list(
    auto = diagnostics,
    explicitly_not_diagnostics = "category_step_distance",
    registry_version = pair_contract_version("method_registry")
  )
}

pair_metric_registry <- function() {
  rows <- list()
  index <- 0L
  for (module in c("agreement", "differences")) {
    for (scale_key in c("binary", "ordinal_non_equal", "ordinal_equal", "continuous")) {
      index <- index + 1L
      contract <- pair_metric_contract_row(module, scale_key)
      rows[[index]] <- tibble::tibble(
        module = module,
        scale_key = scale_key,
        mode = NA_character_,
        auto_metrics = list(contract$auto),
        optional_metrics = list(contract$optional)
      )
    }
  }
  for (mode in c("repeatability", "reproducibility")) {
    for (scale_key in c("binary", "ordinal_non_equal", "ordinal_equal", "continuous")) {
      index <- index + 1L
      contract <- pair_metric_contract_row("stability", scale_key, mode)
      rows[[index]] <- tibble::tibble(
        module = "stability",
        scale_key = scale_key,
        mode = mode,
        auto_metrics = list(contract$auto),
        optional_metrics = list(contract$optional)
      )
    }
  }
  out <- do.call(rbind, rows)
  rownames(out) <- NULL
  out$registry_version <- pair_contract_version("method_registry")
  out
}

pair_order_metrics <- function(metrics) {
  metrics[order(match(metrics, .pair_metric_order), method = "radix")]
}

pair_normalize_metric_selection <- function(
  metrics = "auto",
  module,
  scale,
  mode = NULL
) {
  pair_assert_choice(module, c("agreement", "differences", "stability"), "module")
  if (!is.character(metrics) || !length(metrics) || anyNA(metrics) || any(!nzchar(metrics))) {
    pair_contract_error("{.arg metrics} must contain explicit metric identifiers.", "metrics")
  }
  if (module == "stability") {
    pair_assert_choice(mode, c("repeatability", "reproducibility"), "mode")
  } else if (!is.null(mode)) {
    pair_contract_error("{.arg mode} applies only to stability metric selection.", "mode")
  }
  scale_key <- pair_scale_contract_key(scale)
  contract <- pair_metric_contract_row(
    module,
    scale_key,
    if (is.null(mode)) NA_character_ else mode
  )
  has_auto <- "auto" %in% metrics
  explicit <- unique(metrics[metrics != "auto"])

  if (module == "stability" && any(explicit %in% c("icc", "variance_components"))) {
    pair_contract_error(
      "ICC and variance components belong to experimental score_gstudy(), not score_stability().",
      "metrics"
    )
  }
  known <- setdiff(.pair_metric_order, "auto")
  unknown <- setdiff(explicit, known)
  if (length(unknown)) {
    pair_contract_error("Unknown explicit metric identifier.", "metrics")
  }
  allowed <- unique(c(contract$auto, contract$optional))
  ineligible <- setdiff(explicit, allowed)
  if (length(ineligible)) {
    pair_abort(
      "scale_metric_mismatch",
      "One or more explicit metrics are incompatible with the module, scale, or mode.",
      field = "metrics",
      metrics = pair_order_metrics(ineligible),
      module = module,
      scale_key = scale_key,
      mode = mode
    )
  }

  selected <- if (has_auto) unique(c(contract$auto, explicit)) else explicit
  selected <- pair_order_metrics(selected)
  method_contracts <- pair_metric_method_definitions(selected)
  selection_mode <- if (has_auto && length(explicit)) {
    "auto_plus_explicit"
  } else if (has_auto) {
    "auto"
  } else {
    "explicit_only"
  }
  canonical_request <- c(if (has_auto) "auto", pair_order_metrics(explicit))
  identity <- list(
    module = module,
    scale_key = scale_key,
    mode = mode,
    selection_mode = selection_mode,
    metrics = selected,
    analysis_plan_contract = pair_contract_version("analysis_plan_contract"),
    method_registry = pair_contract_version("method_registry")
  )
  structure(
    list(
      selection_id = paste0(
        "metrics_",
        pair_fingerprint_object("PAIR-metric-selection", identity)
      ),
      request = canonical_request,
      selection_mode = selection_mode,
      module = module,
      scale_key = scale_key,
      mode = mode,
      metrics = selected,
      method_contracts = method_contracts,
      auto_dispatch = list(
        registry_version = pair_contract_version("method_registry"),
        decision_row = list(module = module, scale_key = scale_key, mode = mode),
        optional_dependency_independent = TRUE
      )
    ),
    class = "pair_metric_selection"
  )
}
