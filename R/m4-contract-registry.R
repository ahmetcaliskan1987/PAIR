# Versioned pre-M4 metric, method, denominator, and dispatch contracts.
# No function in this file computes an M4 evidence estimate.

pair_m4_registry_row <- function(
  module,
  metric_id,
  method_id,
  formula,
  eligible_scale,
  required_design,
  required_metadata,
  activation,
  denominator,
  missing_data,
  aggregation,
  inference_eligible,
  inference_validation_family,
  interpretation_restrictions,
  backend = "pair_native"
) {
  tibble::tibble(
    module = module,
    metric_id = metric_id,
    method_id = method_id,
    formula_version = "v1",
    formula = formula,
    eligible_scale = list(eligible_scale),
    required_design = required_design,
    required_metadata = list(required_metadata),
    activation = activation,
    denominator_definition = denominator,
    missing_data_semantics = missing_data,
    aggregation_behavior = aggregation,
    inference_eligible = inference_eligible,
    inference_validation_family = inference_validation_family,
    auto_inference_enabled = FALSE,
    interpretation_restrictions = interpretation_restrictions,
    backend = backend
  )
}

pair_build_m4_metric_registry <- function() {
  rows <- list()
  add <- function(...) rows[[length(rows) + 1L]] <<- pair_m4_registry_row(...)
  all_scales <- c("binary", "ordinal_non_equal", "ordinal_equal", "continuous")
  ordered_scales <- c("binary", "ordinal_non_equal", "ordinal_equal")
  numeric_scales <- c("ordinal_equal", "continuous")

  add("robustness", "unchanged_rate", "pair_robustness_unchanged_rate_v1",
    "sum(w * I(target == original)) / sum(w)", all_scales,
    "matched eligible scored original-perturbation pairs", c("approved expectation"), "auto",
    "sum of pair weights among analyzed eligible pairs",
    "unscored pairs excluded but retained in coverage counts",
    "per_pair: w=1; per_original: w_ij=1/m_i within stratum", TRUE,
    "robustness_weighted_proportion_v1", "No overall robustness verdict.")
  for (metric in c("higher_rate", "equal_rate", "lower_rate")) {
    relation <- sub("_rate$", "", metric)
    add("robustness", metric, paste0("pair_robustness_", metric, "_v1"),
      paste0("sum(w * I(target ", switch(relation, higher = ">", equal = "==", lower = "<"),
        " original)) / sum(w)"), ordered_scales,
      "matched eligible scored original-perturbation pairs", c("approved expectation", "ordered scale"),
      "auto", "sum of pair weights among analyzed eligible pairs",
      "unscored pairs excluded but retained in coverage counts",
      "same weights as transition proportions", TRUE,
      "robustness_weighted_proportion_v1", "Ordinal direction, not score-unit change.")
  }
  add("robustness", "invariance_success_rate", "pair_robustness_invariance_success_rate_v1",
    "sum(w * I(target == original)) / sum(w) for expected_behavior=invariant", all_scales,
    "matched eligible scored invariant pairs", c("approved invariant expectation"), "auto",
    "sum of weights for analyzed invariant pairs", "unscored pairs retained in coverage counts",
    "selected robustness weighting contract", TRUE, "robustness_weighted_proportion_v1",
    "Evidence only; no automatic success verdict.")
  add("robustness", "expected_change_detection_rate", "pair_robustness_change_detection_v1",
    "sum(w * I(target != original)) / sum(w) for expected_behavior=change", all_scales,
    "matched eligible scored change pairs", c("approved change expectation"), "auto",
    "sum of weights for analyzed change pairs", "unscored pairs retained in coverage counts",
    "selected robustness weighting contract", TRUE, "robustness_weighted_proportion_v1",
    "Detection, never classification sensitivity.")
  add("robustness", "direction_compliance", "pair_robustness_direction_compliance_v1",
    "sum(w * I(observed direction == expected direction)) / sum(w) for direction in {higher,lower}",
    all_scales, "matched eligible scored directional-change pairs",
    c("approved expectation", "expected_direction higher or lower"), "auto",
    "sum of weights for analyzed higher/lower expectation pairs",
    "either and not_applicable expectations are not_estimable for this metric",
    "selected robustness weighting contract", TRUE, "robustness_weighted_proportion_v1",
    "`either` never receives artificial compliance=1.")
  add("robustness", "category_step_distance", "pair_robustness_category_step_distance_v1",
    "abs(index(target) - index(original))", c("ordinal_non_equal", "ordinal_equal"),
    "matched eligible scored ordinal pairs", c("ordered category contract"), "explicit",
    "one distance per analyzed pair; weighted summary uses selected robustness weights",
    "unscored pairs retained in coverage counts", "selected robustness weighting contract", TRUE,
    "robustness_weighted_distance_v1", "Category steps; never score units.")
  for (metric in c(
    "mean_signed_change", "median_signed_change",
    "mean_absolute_change", "median_absolute_change"
  )) {
    formula <- switch(
      metric,
      mean_signed_change = "sum(w * (target - original)) / sum(w)",
      median_signed_change = "weighted median(target - original, w)",
      mean_absolute_change = "sum(w * abs(target - original)) / sum(w)",
      median_absolute_change = "weighted median(abs(target - original), w)"
    )
    add("robustness", metric, paste0("pair_robustness_", metric, "_v1"), formula,
      numeric_scales, "matched eligible scored numeric-distance pairs",
      c("approved expectation", "continuous or ordinal equal_spacing=TRUE"), "auto",
      "sum of pair weights among analyzed eligible pairs",
      "unscored pairs excluded but retained in coverage counts",
      "selected robustness weighting contract", TRUE, "robustness_weighted_distance_v1",
      "Score-unit change; no overall robustness verdict.")
  }

  add("relations", "pearson_correlation", "pair_relations_pearson_v1",
    "stats::cor(target, criterion, method='pearson')", numeric_scales,
    "paired target and criterion at one declared unit", c("pair_criterion_spec"), "auto_or_explicit",
    "complete eligible target-criterion pairs", "pairwise analysis set reported without hidden aggregation",
    "criterion-declared target aggregation only", TRUE, "relations_correlation_v1",
    "Association is not criterion validity or gold-standard evidence.")
  add("relations", "spearman_correlation", "pair_relations_spearman_v1",
    "stats::cor(target, criterion, method='spearman')", all_scales,
    "paired target and criterion at one declared unit", c("pair_criterion_spec"), "auto_or_explicit",
    "complete eligible target-criterion pairs", "pairwise analysis set reported without hidden aggregation",
    "criterion-declared target aggregation only", TRUE, "relations_correlation_v1",
    "Monotone association is not criterion validity.")
  add("relations", "point_biserial_correlation", "pair_relations_point_biserial_v1",
    "Pearson correlation of numeric target with binary criterion coded by declared positive category",
    c("binary"), "binary criterion and numeric/equal-spacing target at one unit",
    c("pair_criterion_spec", "positive_category"), "auto_or_explicit",
    "complete eligible target-criterion pairs", "pairwise analysis set reported without hidden aggregation",
    "criterion-declared target aggregation only", TRUE, "relations_correlation_v1",
    "Coding orientation follows criterion positive_category; no validity verdict.")

  add("groups", "group_difference_at_center", "pair_group_lm_center_difference_v1",
    "D=target-comparator; C=comparator-mean(comparator); coefficient contrast at C=0 under treatment coding",
    numeric_scales, "matched sample and predeclared reference group",
    c("pair_group_spec", "pair_privacy_spec"), "auto_when_differences",
    "privacy-eligible matched rows in the group", "no silent complete-case deletion",
    "none beyond declared target/comparator unit", TRUE, "group_lm_bootstrap_v1",
    "Screening estimand; base model SE is not PAIR inference.")
  add("groups", "comparator_slope", "pair_group_lm_comparator_slope_v1",
    "reference-group slope of D on centered C in D ~ C * group", numeric_scales,
    "matched sample and predeclared reference group", c("pair_group_spec", "pair_privacy_spec"),
    "auto_when_differences", "privacy-eligible matched rows", "no silent complete-case deletion",
    "none beyond declared target/comparator unit", TRUE, "group_lm_bootstrap_v1",
    "Screening estimand; canonical ID does not expose model coefficient names.")
  add("groups", "group_comparator_interaction", "pair_group_lm_interaction_v1",
    "group-minus-reference difference in slope of D on centered C", numeric_scales,
    "matched sample and predeclared reference group", c("pair_group_spec", "pair_privacy_spec"),
    "auto_when_differences", "privacy-eligible matched rows", "no silent complete-case deletion",
    "none beyond declared target/comparator unit", TRUE, "group_lm_bootstrap_v1",
    "Screening estimand; canonical ID does not expose model coefficient names.")
  for (metric in c("conditional_higher_rate", "conditional_equal_rate", "conditional_lower_rate")) {
    direction <- sub("conditional_", "", sub("_rate$", "", metric))
    add("groups", metric, paste0("pair_group_", metric, "_v1"),
      paste0("n(target ", switch(direction, higher = ">", equal = "==", lower = "<"),
        " comparator | comparator category, group) / n(cell)"), ordered_scales,
      "matched categorical sample by comparator category and group",
      c("pair_group_spec", "pair_privacy_spec"), "auto_when_differences",
      "eligible analyzed rows in comparator-category by group cell",
      "zero cell is not_estimable/empty_stratum; small nonzero cell is suppressed",
      "none beyond declared target/comparator unit", TRUE, "group_tabular_bootstrap_v1",
      "Operational directional discordance; no fairness verdict.")
  }
  add("groups", "conditional_transition_probability", "pair_group_transition_probability_v1",
    "n(comparator=a,target=b | group) / n(comparator=a | group)", ordered_scales,
    "matched categorical sample by group", c("pair_group_spec", "pair_privacy_spec"),
    "auto_when_agreement_or_differences", "eligible analyzed rows in source-category by group cell",
    "zero denominator is not_estimable/empty_stratum; small nonzero cell is suppressed",
    "none beyond declared target/comparator unit", TRUE, "group_tabular_bootstrap_v1",
    "Transition evidence only.")
  add("groups", "reference_group_contrast", "pair_group_reference_contrast_v1",
    "group estimand minus predeclared reference-group estimand", all_scales,
    "estimable group-specific evidence and reference group", c("pair_group_spec", "pair_privacy_spec"),
    "auto", "inherits the underlying group estimand denominator",
    "suppressed input makes contrast suppressed; zero-cell input makes it not_estimable",
    "inherits underlying evidence contract", TRUE, "group_contrast_bootstrap_v1",
    "No protected-class fairness claim.")
  add("groups", "group_failure_rate", "pair_group_failure_rate_v1",
    "n(non-scored eligible attempts) / n(eligible attempts)", all_scales,
    "declared group and rating-status data", c("pair_group_spec", "pair_privacy_spec"),
    "auto_when_failures", "eligible attempts in group cell", "all statuses retained explicitly",
    "none", TRUE, "group_proportion_bootstrap_v1", "Operational failure evidence only.")
  add("groups", "group_decision_concordance", "pair_group_decision_concordance_v1",
    "n(equal operational decision) / n(eligible paired decisions)", all_scales,
    "declared decision policy and group", c("pair_group_spec", "pair_privacy_spec", "pair_decision_policy_spec"),
    "auto_when_decisions", "eligible paired decisions in group cell", "policy missing/no-score rule applies",
    "decision policy aggregation only", TRUE, "group_proportion_bootstrap_v1",
    "Operational concordance; no fairness verdict.")

  add("decisions", "decision_concordance_rate", "pair_decision_concordance_rate_v1",
    "n(target decision == reference decision) / n(eligible paired decisions)", all_scales,
    "paired decisions under one pair_decision_policy_spec", c("pair_decision_policy_spec"), "auto",
    "eligible paired decisions", "policy missing/no-score rule applies", "decision policy only", TRUE,
    "decision_proportion_bootstrap_v1", "Operational concordance; no accuracy claim without gold gate.")
  for (metric in c("target_higher_decision_rate", "target_lower_decision_rate")) {
    direction <- if (grepl("higher", metric)) ">" else "<"
    add("decisions", metric, paste0("pair_", metric, "_v1"),
      paste0("n(target decision ", direction, " reference decision) / n(eligible paired decisions)"),
      all_scales, "paired decisions under one policy", c("pair_decision_policy_spec"), "auto",
      "eligible paired decisions", "policy missing/no-score rule applies", "decision policy only", TRUE,
      "decision_proportion_bootstrap_v1", "Neutral directional discordance; not FP/FN.")
  }
  add("decisions", "decision_transition_probability", "pair_decision_transition_probability_v1",
    "n(reference=a,target=b) / n(reference=a)", all_scales,
    "paired decisions under one policy", c("pair_decision_policy_spec"), "auto",
    "eligible reference decisions in category a", "zero denominator is not_estimable",
    "decision policy only", TRUE, "decision_transition_bootstrap_v1", "Operational transitions only.")

  gold <- list(
    criterion_sensitivity = c("TP / (TP + FN)", "TP+FN"),
    criterion_specificity = c("TN / (TN + FP)", "TN+FP"),
    criterion_accuracy = c("(TP + TN) / (TP + TN + FP + FN)", "TP+TN+FP+FN"),
    criterion_ppv = c("TP / (TP + FP)", "TP+FP"),
    criterion_npv = c("TN / (TN + FN)", "TN+FN"),
    criterion_false_positive_rate = c("FP / (FP + TN)", "FP+TN"),
    criterion_false_negative_rate = c("FN / (FN + TP)", "FN+TP")
  )
  for (metric in names(gold)) {
    add("decisions", metric, paste0("pair_", metric, "_v1"), gold[[metric]][[1L]], "binary",
      "binary target classifier and criterion reference truth",
      c("pair_criterion_evidence_spec", "positive_class", "classification design"), "gold_gate_only",
      gold[[metric]][[2L]], "zero denominator is not_estimable; never NaN/Inf",
      "decision policy only", TRUE, "decision_gold_proportion_bootstrap_v1",
      "Structural gate does not certify scientific gold-standard quality.")
  }
  add("decisions", "cut_sweep_sensitivity_analysis", "pair_decision_cut_sweep_v1",
    "decision metrics evaluated at every requested registered cut without optimization", all_scales,
    "requested cuts are a subset of predeclared policy sweep",
    c("pair_decision_policy_spec", "pair_cut_sweep_spec"), "explicit",
    "inherits each underlying decision metric", "policy missing/no-score rule applies",
    "decision policy only", TRUE, "decision_cut_sweep_bootstrap_v1",
    "Sensitivity analysis only; PAIR does not select or optimize cuts.")

  out <- vctrs::vec_rbind(!!!rows)
  out$registry_version <- pair_contract_version("method_registry")
  out[pair_row_order(out, c("module", "metric_id", "method_id")), , drop = FALSE]
}

.pair_m4_metric_registry <- pair_build_m4_metric_registry()

pair_m4_metric_registry <- function(module = NULL) {
  out <- .pair_m4_metric_registry
  # The static registry declares the frozen M4 rows.  Inference activation is
  # deliberately hydrated from the separately versioned validation registry
  # so a passed calibration can enable a family without changing its metric,
  # estimand, or backend contract.
  validation <- pair_inference_validation_registry()
  index <- match(out$inference_validation_family, validation$validation_id)
  out$auto_inference_enabled <- !is.na(index) &
    validation$auto_inference_enabled[index]
  if (!is.null(module)) out <- out[out$module %in% module, , drop = FALSE]
  out
}

.pair_m4_auto_dispatch <- tibble::tribble(
  ~module, ~scale_key, ~design_key, ~request, ~resolved,
  "robustness", "binary", "paired_conditions", "auto", "unchanged_rate|higher_rate|equal_rate|lower_rate|invariance_success_rate|expected_change_detection_rate|direction_compliance",
  "robustness", "ordinal_non_equal", "paired_conditions", "auto", "unchanged_rate|higher_rate|equal_rate|lower_rate|invariance_success_rate|expected_change_detection_rate|direction_compliance",
  "robustness", "ordinal_equal", "paired_conditions", "auto", "unchanged_rate|higher_rate|equal_rate|lower_rate|invariance_success_rate|expected_change_detection_rate|direction_compliance|mean_signed_change|median_signed_change|mean_absolute_change|median_absolute_change",
  "robustness", "continuous", "paired_conditions", "auto", "unchanged_rate|invariance_success_rate|expected_change_detection_rate|direction_compliance|mean_signed_change|median_signed_change|mean_absolute_change|median_absolute_change",
  "relations", "binary", "single_unit_criterion", "auto", "point_biserial_correlation",
  "relations", "ordinal_non_equal", "single_unit_criterion", "auto", "spearman_correlation",
  "relations", "ordinal_equal", "single_unit_criterion", "auto", "spearman_correlation",
  "relations", "continuous", "single_unit_criterion", "auto", "pearson_correlation",
  "groups", "any", "agreement_eligible", "auto", "agreement",
  "groups", "any", "differences_eligible", "auto", "differences",
  "groups", "any", "failures_only", "auto", "failures",
  "groups", "any", "decisions_eligible", "auto", "decisions",
  "decisions", "any", "paired_decisions", "auto", "decision_concordance_rate|target_higher_decision_rate|target_lower_decision_rate|decision_transition_probability"
)
.pair_m4_auto_dispatch$registry_version <- pair_contract_version("method_registry")

pair_m4_auto_dispatch_registry <- function() .pair_m4_auto_dispatch

pair_relations_auto_method <- function(scale) {
  key <- pair_scale_contract_key(scale)
  row <- .pair_m4_auto_dispatch[
    .pair_m4_auto_dispatch$module == "relations" &
      .pair_m4_auto_dispatch$scale_key == key,
    , drop = FALSE
  ]
  if (nrow(row) != 1L) pair_contract_error("No relations auto-dispatch row exists.", "scale")
  row$resolved[[1L]]
}

pair_validate_relations_method <- function(method, scale) {
  pair_assert_choice(method, c("auto", "pearson", "spearman", "point_biserial"), "method")
  if (method == "auto") return(pair_relations_auto_method(scale))
  key <- pair_scale_contract_key(scale)
  allowed <- switch(
    method,
    pearson = key %in% c("ordinal_equal", "continuous"),
    spearman = TRUE,
    point_biserial = key == "binary"
  )
  if (!allowed) pair_abort("scale_metric_mismatch", "Relations method is incompatible with criterion scale.")
  paste0(method, "_correlation")
}

pair_group_evidence_contract <- function(evidence = "auto", eligible = character()) {
  pair_assert_choice(evidence, c("auto", "agreement", "differences", "failures", "decisions"), "evidence")
  if (evidence != "auto") return(evidence)
  preference <- c("agreement", "differences", "failures", "decisions")
  selected <- preference[preference %in% eligible]
  if (!length(selected)) pair_contract_error("No eligible group evidence family is available.", "evidence")
  selected[[1L]]
}

pair_robustness_metric_selection <- function(metrics = "auto", scale) {
  if (!is.character(metrics) || !length(metrics) || anyNA(metrics)) {
    pair_contract_error("Robustness metrics must be explicit identifiers.", "metrics")
  }
  key <- pair_scale_contract_key(scale)
  row <- .pair_m4_auto_dispatch[
    .pair_m4_auto_dispatch$module == "robustness" &
      .pair_m4_auto_dispatch$scale_key == key,
    , drop = FALSE
  ]
  auto <- strsplit(row$resolved[[1L]], "\\|", fixed = FALSE)[[1L]]
  explicit <- unique(setdiff(metrics, "auto"))
  registry <- pair_m4_metric_registry("robustness")
  known <- registry$metric_id
  if (length(setdiff(explicit, known))) pair_contract_error("Unknown robustness metric.", "metrics")
  incompatible <- explicit[!vapply(explicit, function(metric) {
    row <- registry[registry$metric_id == metric, , drop = FALSE]
    key %in% row$eligible_scale[[1L]]
  }, logical(1))]
  if (length(incompatible)) {
    pair_abort(
      "scale_metric_mismatch",
      "One or more robustness metrics are incompatible with the declared scale.",
      metrics = incompatible,
      scale = key
    )
  }
  unique(c(if ("auto" %in% metrics) auto else character(), explicit))
}

pair_confusion_orientation_contract <- function() {
  list(
    reference = "criterion_truth",
    target = "evaluated_classifier",
    TP = "target_positive_and_reference_positive",
    TN = "target_negative_and_reference_negative",
    FP = "target_positive_and_reference_negative",
    FN = "target_negative_and_reference_positive",
    denominator_zero = list(status = "not_estimable", value = NA_real_, never = c("NaN", "Inf")),
    registry_version = pair_contract_version("method_registry")
  )
}
