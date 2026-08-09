pair_robustness_target_frame <- function(design, target) {
  resolved <- pair_resolve_selector_for_plan(target, design, "target")
  if (length(resolved$scoring_config_id) != 1L) {
    pair_abort(
      "analysis_contract_violation",
      "Robustness requires one explicitly resolved scoring configuration; it does not aggregate configurations.",
      field = "target"
    )
  }
  ratings <- pair_selector_ratings(design, target, "target")
  if (anyDuplicated(ratings$response_id)) {
    pair_abort(
      "analysis_contract_violation",
      "Robustness target selection has more than one rating per response; select one run/configuration.",
      field = "target"
    )
  }
  ratings[, c("response_id", "score", "rating_status"), drop = FALSE]
}

pair_robustness_prepare <- function(design, target, condition_ids, by) {
  conditions <- design$pair_data$conditions
  if (is.null(conditions) || !nrow(conditions)) {
    pair_abort("analysis_contract_violation", "Robustness requires a canonical conditions manifest.")
  }
  if (is.null(condition_ids)) condition_ids <- conditions$condition_id
  if (!is.character(condition_ids) || !length(condition_ids) || anyNA(condition_ids)) {
    pair_contract_error("condition_ids must be explicit canonical condition identifiers.", "condition_ids")
  }
  unknown <- setdiff(condition_ids, conditions$condition_id)
  if (length(unknown)) pair_contract_error("condition_ids contains an unknown canonical condition.", "condition_ids")
  if (!isTRUE(pair_validate_robustness_manifest(design$context, design$pair_data$conditions))) {
    pair_abort("analysis_contract_violation", "Robustness conditions must have a complete context expectation manifest.")
  }
  conditions <- conditions[match(pair_ordered_names(unique(condition_ids)), conditions$condition_id), , drop = FALSE]
  if (any(conditions$construct_review_status != "approved")) {
    pair_abort("analysis_contract_violation", "Only approved construct reviews are production-eligible for robustness evidence.")
  }
  if (is.null(by)) {
    conditions$.stratum <- "all"
    strata_fields <- NULL
  } else {
    if (!is.character(by) || !length(by) || anyNA(by) || any(!nzchar(by))) {
      pair_contract_error("by must contain explicit condition-manifest fields or be NULL.", "by")
    }
    by <- pair_ordered_names(unique(by))
    absent <- setdiff(by, names(conditions))
    if (length(absent)) pair_contract_error("Robustness by fields are absent from the conditions manifest.", "by")
    values <- lapply(conditions[by], function(x) ifelse(is.na(x), "<missing>", as.character(x)))
    conditions$.stratum <- do.call(paste, c(Map(function(nm, x) paste0(nm, "=", x), by, values), sep = " | "))
    strata_fields <- by
  }
  scores <- pair_robustness_target_frame(design, target)
  original <- scores[match(conditions$original_response_id, scores$response_id), , drop = FALSE]
  perturbed <- scores[match(conditions$perturbed_response_id, scores$response_id), , drop = FALSE]
  out <- conditions
  out$original_id <- out$original_response_id
  out$original_score <- original$score
  out$target_score <- perturbed$score
  out$original_status <- original$rating_status
  out$target_status <- perturbed$rating_status
  out$eligible <- out$construct_review_status == "approved"
  out$scored <- !is.na(out$original_status) & !is.na(out$target_status) &
    out$original_status == "scored" & out$target_status == "scored" &
    !is.na(out$original_score) & !is.na(out$target_score)
  responses <- design$pair_data$responses
  out$person_id <- responses$person_id[match(out$original_response_id, responses$response_id)]
  out <- tibble::as_tibble(out)
  list(data = out, strata = pair_ordered_names(unique(out$.stratum)), strata_fields = strata_fields)
}

pair_robustness_metric_value <- function(metric, data, scale, weights) {
  analyzed <- data$eligible & data$scored & weights > 0
  base <- data[analyzed, , drop = FALSE]
  w <- weights[analyzed]
  n <- nrow(base)
  if (!n) return(list(value = NA_real_, n = 0L, denominator = 0, failure = "no_matched_pairs"))
  if (scale$type %in% c("binary", "ordinal")) {
    original <- match(as.character(base$original_score), scale$categories)
    target <- match(as.character(base$target_score), scale$categories)
  } else {
    original <- as.double(base$original_score)
    target <- as.double(base$target_score)
  }
  if (any(!is.finite(original)) || any(!is.finite(target))) {
    return(list(value = NA_real_, n = n, denominator = 0, failure = "no_matched_pairs"))
  }
  selected <- switch(
    metric,
    unchanged_rate = rep(TRUE, n),
    higher_rate = rep(TRUE, n),
    equal_rate = rep(TRUE, n),
    lower_rate = rep(TRUE, n),
    invariance_success_rate = base$expected_behavior == "invariant",
    expected_change_detection_rate = base$expected_behavior == "change",
    direction_compliance = base$expected_behavior == "change" &
      base$expected_direction %in% c("higher", "lower"),
    category_step_distance = rep(TRUE, n),
    rep(TRUE, n)
  )
  if (!any(selected)) {
    return(list(value = NA_real_, n = n, denominator = 0, failure = "zero_denominator"))
  }
  x <- original[selected]; y <- target[selected]; ww <- w[selected]
  value <- switch(
    metric,
    unchanged_rate = sum(ww * (y == x)) / sum(ww),
    higher_rate = sum(ww * (y > x)) / sum(ww),
    equal_rate = sum(ww * (y == x)) / sum(ww),
    lower_rate = sum(ww * (y < x)) / sum(ww),
    invariance_success_rate = sum(ww * (y == x)) / sum(ww),
    expected_change_detection_rate = sum(ww * (y != x)) / sum(ww),
    direction_compliance = {
      expected_higher <- base$expected_direction[selected] == "higher"
      sum(ww * ifelse(expected_higher, y > x, y < x)) / sum(ww)
    },
    category_step_distance = sum(ww * abs(y - x)) / sum(ww),
    mean_signed_change = sum(ww * (y - x)) / sum(ww),
    median_signed_change = pair_m4_weighted_median(y - x, ww),
    mean_absolute_change = sum(ww * abs(y - x)) / sum(ww),
    median_absolute_change = pair_m4_weighted_median(abs(y - x), ww),
    NA_real_
  )
  list(value = value, n = n, denominator = sum(ww), failure = pair_m4_failure(value, n, sum(ww)))
}

#' Evaluate expectation-stratified paired robustness evidence
#'
#' @param design A validated [audit_design()] result.
#' @param target One explicitly resolved scoring configuration or selector.
#' @param condition_ids Optional canonical perturbation-condition identifiers.
#' @param expectation Must be the frozen context source of truth, `"context"`.
#' @param weighting Original-family or pair weighting.
#' @param by Condition-manifest fields defining reported strata, or `NULL`.
#' @param metrics `"auto"` and/or registered robustness metric identifiers.
#' @param inference A [pair_inference()] specification.
#'
#' @return A `pair_robustness` / `pair_result` object.
#' @examples
#' vignette("interpreting-an-audit", package = "PAIR")
#' @export
score_robustness <- function(
  design,
  target,
  condition_ids = NULL,
  expectation = "context",
  weighting = c("per_original", "per_pair"),
  by = "perturbation_type",
  metrics = "auto",
  inference = pair_inference()
) {
  pair_m4_require_eligible(design, "robustness")
  if (!identical(expectation, "context")) {
    pair_contract_error("Robustness expectations are frozen to context = 'context'.", "expectation")
  }
  weighting <- pair_match_arg(weighting, c("per_original", "per_pair"), "weighting")
  selected_metrics <- pair_robustness_metric_selection(metrics, design$scale)
  selection <- pair_m4_metric_selection(
    "robustness", selected_metrics, metrics,
    list(scale = pair_scale_contract_key(design$scale), design = "paired_conditions")
  )
  prepared <- pair_robustness_prepare(design, target, condition_ids, by)
  methods <- pair_m4_methods("robustness", selected_metrics)
  specs <- vctrs::vec_rbind(!!!lapply(prepared$strata, function(stratum) {
    ids <- stats::setNames(
      paste0("robustness__", substr(pair_fingerprint_object("PAIR-stratum", stratum), 1L, 12L), "__", selected_metrics),
      selected_metrics
    )
    pair_m4_estimand_rows(selected_metrics, methods, ids, stratum = stratum)
  }))
  mapping <- stats::setNames(lapply(seq_len(nrow(specs)), function(i) list(
    metric = specs$metric[[i]], stratum = specs$stratum[[i]]
  )), specs$estimand_id)
  estimator <- function(data, draw_id) {
    values <- stats::setNames(rep(NA_real_, nrow(specs)), specs$estimand_id)
    failures <- character()
    for (id in names(mapping)) {
      map <- mapping[[id]]
      subset <- data[data$.stratum == map$stratum, , drop = FALSE]
      weight_pairs <- subset[, c("original_id", "eligible", "scored"), drop = FALSE]
      if (".pair_resample_cluster_instance" %in% names(subset)) {
        weight_pairs$original_id <- paste(
          subset$.pair_resample_cluster_instance, weight_pairs$original_id,
          sep = "\r"
        )
      }
      weights <- pair_robustness_weights(
        weight_pairs, weighting, subset$.stratum
      )$weights
      result <- pair_robustness_metric_value(map$metric, subset, design$scale, weights)
      values[[id]] <- result$value
      if (!is.null(result$failure)) failures[[id]] <- result$failure
    }
    pair_estimator_output(values, failures)
  }
  plan <- pair_build_analysis_plan(
    design = design,
    question = "Do paired scores follow the predeclared context robustness expectations?",
    module = "robustness", target = target,
    scope = if (is.null(by)) "all selected perturbation conditions" else paste("by", paste(prepared$strata_fields, collapse = ", ")),
    unit = "response", estimands = specs, methods = methods, metric_selection = selection,
    aggregation = pair_aggregation(unit = "response", method = "none"),
    inference = inference, conditions = prepared$data$condition_id, strata = prepared$strata_fields
  )
  coverage <- vctrs::vec_rbind(!!!lapply(names(mapping), function(id) {
    map <- mapping[[id]]; subset <- prepared$data[prepared$data$.stratum == map$stratum, , drop = FALSE]
    w <- pair_robustness_weights(subset[, c("original_id", "eligible", "scored")], weighting, subset$.stratum)
    metric_result <- pair_robustness_metric_value(map$metric, subset, design$scale, w$weights)
    tibble::tibble(estimand_id = id, stratum = map$stratum, metric = map$metric,
      n_original_total = w$counts$n_original_total, n_original_analyzed = w$counts$n_original_analyzed,
      n_pairs_eligible = w$counts$n_pairs_eligible, n_pairs_analyzed = w$counts$n_pairs_analyzed,
      conditional_denominator = metric_result$denominator, weighting = weighting)
  }))
  available <- stats::setNames(coverage$n_pairs_analyzed, coverage$estimand_id)
  required <- stats::setNames(coverage$n_pairs_eligible, coverage$estimand_id)
  diagnostics <- list(
    expectation_manifest = prepared$data[, c("condition_id", "perturbation_type", "family_id", "expected_behavior", "expected_direction", "construct_review_status", ".stratum"), drop = FALSE],
    coverage = coverage,
    failure_accounting = tibble::tibble(
      condition_id = prepared$data$condition_id,
      original_status = prepared$data$original_status,
      perturbed_status = prepared$data$target_status,
      analyzed = prepared$data$eligible & prepared$data$scored
    ),
    assumptions = pair_assumption_table(list(
      c("context_expectations", "met", "context$robustness", "PAIR does not infer perturbation expectations.", NA_character_),
      c("construct_review", "met", "approved", "Only approved condition rows were retained.", NA_character_),
      c("direction_either", "not_applicable", "No artificial directional success is created for either.", "direction_compliance is not estimable for either expectations.", NA_character_)
    ))
  )
  pair_run_common_engine(
    design, plan, prepared$data, estimator,
    counts = list(n_units = stats::setNames(coverage$n_original_analyzed, coverage$estimand_id), n_pairs = available),
    diagnostics = diagnostics,
    missingness = pair_m4_missingness(plan, required, available, required - available),
    evidence_claim = list(
      supported = "Expectation-stratified paired robustness evidence under the declared weighting contract.",
      unsupported = c("robustness verdict", "classification sensitivity", "perturbation validity certification"),
      interpretation_limits = "Expected behavior and direction are context declarations; PAIR reports evidence without an overall robustness judgment."
    ),
    call = match.call(), analysis_class = "pair_robustness"
  )
}
