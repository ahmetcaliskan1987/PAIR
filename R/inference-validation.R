.pair_inference_validation_registry <- tibble::tribble(
  ~validation_id, ~family, ~method, ~status, ~auto_inference_enabled, ~evidence_file,
  "m3-percentile-proportion-v1", "proportion and transition cells", "paired cluster percentile bootstrap", "validated", TRUE, "inst/validation/m3-inference-validation.csv",
  "m3-percentile-kappa-v1", "unweighted and weighted kappa", "paired cluster percentile bootstrap", "validated", TRUE, "inst/validation/m3-inference-validation.csv",
  "m3-percentile-numeric-v1", "paired location and error summaries", "paired cluster percentile bootstrap", "validated", TRUE, "inst/validation/m3-inference-validation.csv",
  "m3-percentile-association-v1", "CCC, calibration, and Bland-Altman summaries", "paired cluster percentile bootstrap", "validated", TRUE, "inst/validation/m3-inference-validation.csv",
  "m3-percentile-ac-v1", "explicit Gwet AC1/AC2 adapters", "paired cluster percentile bootstrap", "validated", TRUE, "inst/validation/m3-inference-validation.csv",
  "m3-percentile-icc-v1", "explicit supported ICC adapters", "paired cluster percentile bootstrap", "validated", TRUE, "inst/validation/m3-inference-validation.csv",
  "m3-percentile-rc95-v1", "repeatability coefficient RC95", "paired cluster percentile bootstrap", "validated", TRUE, "inst/validation/m3-inference-validation.csv"
)

.pair_m4_planned_inference_rows <- tibble::tibble(
  validation_id = c(
    "robustness_weighted_proportion_v1",
    "robustness_weighted_distance_v1",
    "relations_correlation_v1",
    "group_lm_bootstrap_v1",
    "group_tabular_bootstrap_v1",
    "group_contrast_bootstrap_v1",
    "group_proportion_bootstrap_v1",
    "decision_proportion_bootstrap_v1",
    "decision_transition_bootstrap_v1",
    "decision_gold_proportion_bootstrap_v1",
    "decision_cut_sweep_bootstrap_v1"
  ),
  family = c(
    "robustness weighted proportions",
    "robustness weighted distances",
    "criterion association and paired contrast",
    "group conditional linear-model contrasts",
    "group conditional categorical tables",
    "group reference contrasts",
    "group failure and decision proportions",
    "decision concordance and directional discordance",
    "decision transitions",
    "criterion-gated classification proportions",
    "registered decision cut sweeps"
  ),
  method = "validated M2 design-aware percentile cluster bootstrap",
  status = "validated",
  auto_inference_enabled = TRUE,
  evidence_file = "inst/validation/m4-inference-validation.csv"
)

.pair_m5_gstudy_inference_row <- tibble::tibble(
  validation_id = "m5-gstudy-parametric-bootstrap-v1",
  family = "experimental complete-crossing Gaussian G-study templates",
  method = "lme4 REML simulate-and-refit percentile parametric bootstrap",
  status = "validated",
  auto_inference_enabled = TRUE,
  evidence_file = "inst/validation/m5-gstudy-inference-validation.csv"
)

.pair_inference_validation_registry <- vctrs::vec_rbind(
  .pair_inference_validation_registry,
  .pair_m4_planned_inference_rows,
  .pair_m5_gstudy_inference_row
)

pair_inference_validation_registry <- function() {
  out <- .pair_inference_validation_registry
  out$registry_version <- pair_contract_version("inference_validation_registry")
  out
}

pair_validation_for_metric <- function(metric) {
  id <- if (metric %in% c(
    "exact_agreement", "confusion_2x2", "adjacent_agreement",
    "transition_matrix", "higher_proportion", "equal_proportion",
    "lower_proportion", "transition_probabilities",
    "conditional_transition_pattern", "extreme_category_inward_movement",
    "response_switch_rate", "facet_pair_coverage"
  )) {
    "m3-percentile-proportion-v1"
  } else if (metric %in% c(
    "cohen_kappa", "linear_weighted_kappa", "quadratic_weighted_kappa"
  )) {
    "m3-percentile-kappa-v1"
  } else if (metric %in% c(
    "mean_paired_difference", "mean_signed_difference", "median_signed_difference",
    "mae", "rmse", "category_step_distance", "standardized_mean_difference",
    "within_response_range", "within_response_sd", "within_response_mad"
  )) {
    "m3-percentile-numeric-v1"
  } else if (metric %in% c(
    "lin_ccc", "bland_altman_mean_difference",
    "bland_altman_limits_of_agreement", "conditional_mean_difference",
    "calibration_intercept", "calibration_slope", "spread_compression_pattern",
    "bland_altman_trend"
  )) {
    "m3-percentile-association-v1"
  } else if (grepl("^gwet_ac", metric)) {
    "m3-percentile-ac-v1"
  } else if (identical(metric, "icc")) {
    "m3-percentile-icc-v1"
  } else if (identical(metric, "repeatability_coefficient")) {
    "m3-percentile-rc95-v1"
  } else if (metric %in% c(
    "unchanged_rate", "higher_rate", "equal_rate", "lower_rate",
    "invariance_success_rate", "expected_change_detection_rate", "direction_compliance"
  )) {
    "robustness_weighted_proportion_v1"
  } else if (metric %in% c(
    "mean_signed_change", "median_signed_change",
    "mean_absolute_change", "median_absolute_change"
  )) {
    "robustness_weighted_distance_v1"
  } else if (metric %in% c(
    "pearson_correlation", "spearman_correlation", "point_biserial_correlation"
  )) {
    "relations_correlation_v1"
  } else if (metric %in% c(
    "group_difference_at_center", "comparator_slope", "group_comparator_interaction"
  )) {
    "group_lm_bootstrap_v1"
  } else if (metric %in% c(
    "conditional_higher_rate", "conditional_equal_rate", "conditional_lower_rate",
    "conditional_transition_probability"
  )) {
    "group_tabular_bootstrap_v1"
  } else if (identical(metric, "reference_group_contrast")) {
    "group_contrast_bootstrap_v1"
  } else if (metric %in% c("group_failure_rate", "group_decision_concordance")) {
    "group_proportion_bootstrap_v1"
  } else if (metric %in% c(
    "decision_concordance_rate", "target_higher_decision_rate", "target_lower_decision_rate"
  )) {
    "decision_proportion_bootstrap_v1"
  } else if (identical(metric, "decision_transition_probability")) {
    "decision_transition_bootstrap_v1"
  } else if (metric %in% c(
    "criterion_sensitivity", "criterion_specificity", "criterion_accuracy", "criterion_ppv",
    "criterion_npv", "criterion_false_positive_rate", "criterion_false_negative_rate"
  )) {
    "decision_gold_proportion_bootstrap_v1"
  } else if (identical(metric, "cut_sweep_sensitivity_analysis")) {
    "decision_cut_sweep_bootstrap_v1"
  } else if (metric %in% c("relative_g", "absolute_phi")) {
    "m5-gstudy-parametric-bootstrap-v1"
  } else {
    NA_character_
  }
  if (is.na(id)) return(list(id = NA_character_, enabled = FALSE))
  row <- .pair_inference_validation_registry[
    .pair_inference_validation_registry$validation_id == id, , drop = FALSE
  ]
  list(id = id, enabled = isTRUE(row$auto_inference_enabled[[1L]]))
}
