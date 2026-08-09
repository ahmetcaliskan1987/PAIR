pair_decision_score_numeric <- function(x, scale) {
  if (scale$type == "continuous") return(as.double(x))
  as.double(match(as.character(x), scale$categories))
}

pair_decision_round <- function(x, policy) {
  if (policy$rounding_rule == "none") return(x)
  switch(
    policy$rounding_rule,
    round = round(x, digits = policy$rounding_digits),
    floor = floor(x * 10^policy$rounding_digits) / 10^policy$rounding_digits,
    ceiling = ceiling(x * 10^policy$rounding_digits) / 10^policy$rounding_digits
  )
}

pair_decision_classify <- function(x, policy, cuts = policy$cuts) {
  x <- pair_decision_round(x, policy)
  index <- vapply(x, function(value) {
    if (!is.finite(value)) return(NA_integer_)
    if (policy$boundary == "lower_inclusive") sum(value > cuts) + 1L else sum(value >= cuts) + 1L
  }, integer(1))
  policy$labels[index]
}

pair_decision_source_frame <- function(design, selector, role, policy) {
  resolved <- pair_resolve_selector_for_plan(selector, design, role)
  if (length(resolved$scoring_config_id) != 1L) {
    pair_abort("analysis_contract_violation", "Decision analysis requires one selected scoring configuration per source.", field = role)
  }
  ratings <- pair_selector_ratings(design, selector, role)
  responses <- design$pair_data$responses
  if (policy$unit == "response") {
    if (anyDuplicated(ratings$response_id)) {
      pair_abort("analysis_contract_violation", "Decision policy at response level cannot silently aggregate repeated ratings.", field = role)
    }
    out <- merge(responses[, c("response_id", "person_id"), drop = FALSE], ratings[, c("response_id", "score", "rating_status"), drop = FALSE], by = "response_id", all.x = TRUE, sort = FALSE)
    out$unit_id <- out$response_id
    return(tibble::as_tibble(out[, c("unit_id", "person_id", "score", "rating_status"), drop = FALSE]))
  }
  aggregation <- policy$aggregation
  if (is.null(aggregation)) aggregation <- design$context$aggregation
  if (is.null(aggregation) || !inherits(aggregation, "pair_aggregation_spec") || aggregation$unit != "person" || aggregation$method == "none") {
    pair_abort("analysis_contract_violation", "Person decision policies require an explicit operational aggregation contract and provenance.", field = "policy")
  }
  joined <- merge(ratings, responses[, c("response_id", "person_id"), drop = FALSE], by = "response_id", all.x = TRUE, sort = FALSE)
  people <- pair_ordered_names(unique(responses$person_id))
  rows <- lapply(people, function(person_id) {
    x <- joined[joined$person_id == person_id, , drop = FALSE]
    all_scored <- nrow(x) > 0L && all(x$rating_status == "scored")
    value <- if (all_scored) pair_aggregate_vector(x$score, aggregation, design$scale, x$rating_id) else NA
    tibble::tibble(unit_id = person_id, person_id = person_id, score = value,
      rating_status = if (all_scored && !is.na(value)) "scored" else "unscored")
  })
  tibble::as_tibble(vctrs::vec_rbind(!!!rows))
}

pair_decision_prepared <- function(design, target, comparator, policy) {
  target_frame <- pair_decision_source_frame(design, target, "target", policy)
  comparator_frame <- pair_decision_source_frame(design, comparator, "comparator", policy)
  names(target_frame)[names(target_frame) == "score"] <- "target_score"
  names(target_frame)[names(target_frame) == "rating_status"] <- "target_status"
  names(comparator_frame)[names(comparator_frame) == "score"] <- "comparator_score"
  names(comparator_frame)[names(comparator_frame) == "rating_status"] <- "comparator_status"
  out <- merge(target_frame, comparator_frame[, c("unit_id", "comparator_score", "comparator_status"), drop = FALSE], by = "unit_id", all = TRUE, sort = FALSE)
  responses <- design$pair_data$responses
  if (!"person_id" %in% names(out)) out$person_id <- responses$person_id[match(out$unit_id, responses$response_id)]
  target_scored <- out$target_status == "scored" & !is.na(out$target_score)
  comparator_scored <- out$comparator_status == "scored" & !is.na(out$comparator_score)
  has_missing <- !(target_scored & comparator_scored)
  if (policy$missing == "error" && any(has_missing)) {
    pair_abort("analysis_contract_violation", "The operational decision policy declares missing/no-score as an error.", field = "policy$missing")
  }
  target_decision <- rep(NA_character_, nrow(out)); comparator_decision <- rep(NA_character_, nrow(out))
  if (any(target_scored)) target_decision[target_scored] <- pair_decision_classify(pair_decision_score_numeric(out$target_score[target_scored], design$scale), policy)
  if (any(comparator_scored)) comparator_decision[comparator_scored] <- pair_decision_classify(pair_decision_score_numeric(out$comparator_score[comparator_scored], design$scale), policy)
  if (policy$missing == "no_score_category") {
    target_decision[!target_scored] <- policy$no_score_label
    comparator_decision[!comparator_scored] <- policy$no_score_label
  } else if (policy$missing == "manual_review") {
    target_decision[!target_scored] <- "manual_review"
    comparator_decision[!comparator_scored] <- "manual_review"
  }
  out$target_decision <- target_decision
  out$comparator_decision <- comparator_decision
  out$eligible_decision <- if (policy$missing == "complete_case") target_scored & comparator_scored else !is.na(target_decision) & !is.na(comparator_decision)
  out$target_scored <- target_scored
  out$comparator_scored <- comparator_scored
  list(data = tibble::as_tibble(out), policy = policy)
}

pair_decision_gold_gate <- function(design, comparator, policy) {
  if (length(policy$labels) != 2L || !pair_gold_terminology_available(design$context, classification_design = TRUE)) return(FALSE)
  evidence <- design$context$reference$criterion_evidence
  if (!identical(evidence$positive_class, policy$positive_category)) return(FALSE)
  reference_selector <- design$context$reference$selector
  if (is.null(reference_selector)) return(FALSE)
  comparator_ids <- pair_resolve_selector_for_plan(comparator, design, "comparator")$scoring_config_id
  reference_ids <- pair_resolve_selector_for_plan(reference_selector, design, "reference")$scoring_config_id
  identical(comparator_ids, reference_ids)
}

pair_decision_metric_value <- function(metric, data, policy, reference_level = NULL, target_level = NULL) {
  x <- data[data$eligible_decision, , drop = FALSE]
  # A no-score/manual-review outcome is reported operationally, but it is not
  # a negative class in criterion-gated classification metrics.
  if (grepl("^criterion_", metric)) {
    x <- x[x$target_decision %in% policy$labels & x$comparator_decision %in% policy$labels, , drop = FALSE]
  }
  n <- nrow(x)
  if (!n) return(list(value = NA_real_, n = 0L, failure = "no_matched_pairs"))
  value <- switch(
    metric,
    decision_concordance_rate = mean(x$target_decision == x$comparator_decision),
    target_higher_decision_rate = {
      x <- x[x$target_decision %in% policy$labels & x$comparator_decision %in% policy$labels, , drop = FALSE]
      if (!nrow(x)) return(list(value = NA_real_, n = 0L, failure = "zero_denominator"))
      ti <- match(x$target_decision, policy$labels); ci <- match(x$comparator_decision, policy$labels)
      mean(if (policy$higher_is_positive) ti > ci else ti < ci)
    },
    target_lower_decision_rate = {
      x <- x[x$target_decision %in% policy$labels & x$comparator_decision %in% policy$labels, , drop = FALSE]
      if (!nrow(x)) return(list(value = NA_real_, n = 0L, failure = "zero_denominator"))
      ti <- match(x$target_decision, policy$labels); ci <- match(x$comparator_decision, policy$labels)
      mean(if (policy$higher_is_positive) ti < ci else ti > ci)
    },
    decision_transition_probability = {
      keep <- x$comparator_decision == reference_level
      if (!any(keep)) NA_real_ else mean(x$target_decision[keep] == target_level)
    },
    criterion_sensitivity = {
      positive <- policy$positive_category; truth <- x$comparator_decision == positive
      if (!any(truth)) NA_real_ else mean(x$target_decision[truth] == positive)
    },
    criterion_specificity = {
      positive <- policy$positive_category; truth <- x$comparator_decision != positive
      if (!any(truth)) NA_real_ else mean(x$target_decision[truth] != positive)
    },
    criterion_accuracy = mean(x$target_decision == x$comparator_decision),
    criterion_ppv = {
      positive <- policy$positive_category; predicted <- x$target_decision == positive
      if (!any(predicted)) NA_real_ else mean(x$comparator_decision[predicted] == positive)
    },
    criterion_npv = {
      positive <- policy$positive_category; predicted <- x$target_decision != positive
      if (!any(predicted)) NA_real_ else mean(x$comparator_decision[predicted] != positive)
    },
    criterion_false_positive_rate = {
      positive <- policy$positive_category; truth_negative <- x$comparator_decision != positive
      if (!any(truth_negative)) NA_real_ else mean(x$target_decision[truth_negative] == positive)
    },
    criterion_false_negative_rate = {
      positive <- policy$positive_category; truth_positive <- x$comparator_decision == positive
      if (!any(truth_positive)) NA_real_ else mean(x$target_decision[truth_positive] != positive)
    },
    NA_real_
  )
  denominator <- switch(
    metric,
    decision_transition_probability = sum(x$comparator_decision == reference_level),
    criterion_sensitivity = sum(x$comparator_decision == policy$positive_category),
    criterion_specificity = sum(x$comparator_decision != policy$positive_category),
    criterion_ppv = sum(x$target_decision == policy$positive_category),
    criterion_npv = sum(x$target_decision != policy$positive_category),
    criterion_false_positive_rate = sum(x$comparator_decision != policy$positive_category),
    criterion_false_negative_rate = sum(x$comparator_decision == policy$positive_category),
    n
  )
  list(value = value, n = n, failure = pair_m4_failure(value, n, denominator))
}

#' Evaluate operational decision concordance under a frozen policy
#'
#' @param design A validated [audit_design()] result.
#' @param target,comparator Explicit scoring selectors.
#' @param policy Optional operational [pair_decision_policy()] specification.
#' @param cut_sweep Optional subset of the policy's registered predeclared cuts.
#' @param groups Optional declared group-variable links for reporting provenance.
#' @param inference A [pair_inference()] specification.
#'
#' @return A `pair_decision_concordance` / `pair_result` object.
#' @examples
#' vignette("interpreting-an-audit", package = "PAIR")
#' @export
decision_concordance <- function(
  design,
  target,
  comparator,
  policy = NULL,
  cut_sweep = NULL,
  groups = NULL,
  inference = pair_inference()
) {
  pair_m4_require_eligible(design, "decisions")
  if (is.null(policy)) policy <- design$context$decision_policy
  if (!inherits(policy, "pair_decision_policy_spec")) {
    pair_contract_error("Decision concordance requires the context or an explicit pair_decision_policy specification.", "policy")
  }
  requested_sweep <- pair_validate_cut_sweep_request(policy, cut_sweep)
  if (!is.null(requested_sweep) && length(policy$cuts) != 1L) {
    pair_abort("analysis_contract_violation", "v0.1 registered cut sweeps require a single-cut operational policy; multi-category policies are not silently rewritten.", field = "cut_sweep")
  }
  if (!is.null(groups)) pair_group_specs(design, groups)
  prepared <- pair_decision_prepared(design, target, comparator, policy)
  gold <- pair_decision_gold_gate(design, comparator, policy)
  base_metrics <- c("decision_concordance_rate", "target_higher_decision_rate", "target_lower_decision_rate")
  decision_labels <- unique(c(policy$labels, if (policy$missing == "no_score_category") policy$no_score_label else NULL, if (policy$missing == "manual_review") "manual_review" else NULL))
  transition_rows <- expand.grid(reference = decision_labels, target = decision_labels, stringsAsFactors = FALSE)
  metrics <- c(base_metrics, rep("decision_transition_probability", nrow(transition_rows)))
  ids <- c(
    base_metrics,
    paste("decision_transition", transition_rows$reference, transition_rows$target, sep = "__")
  )
  if (gold) {
    gold_metrics <- c("criterion_sensitivity", "criterion_specificity", "criterion_accuracy", "criterion_ppv", "criterion_npv", "criterion_false_positive_rate", "criterion_false_negative_rate")
    metrics <- c(metrics, gold_metrics); ids <- c(ids, gold_metrics)
  }
  if (!is.null(requested_sweep)) {
    metrics <- c(metrics, rep("cut_sweep_sensitivity_analysis", length(requested_sweep)))
    ids <- c(ids, paste0("cut_sweep__", format(requested_sweep, scientific = FALSE, trim = TRUE)))
  }
  selected_metrics <- pair_ordered_names(unique(metrics))
  methods <- pair_m4_methods("decisions", selected_metrics)
  selection <- pair_m4_metric_selection("decisions", selected_metrics, "auto", list(gold_gate = gold, cut_sweep = requested_sweep))
  estimands <- vctrs::vec_rbind(!!!lapply(seq_along(ids), function(i) {
    pair_m4_estimand_rows(
      metrics[[i]], methods, stats::setNames(ids[[i]], metrics[[i]]),
      primary = metrics[[i]] != "decision_transition_probability",
      required = !metrics[[i]] %in% c("decision_transition_probability", "cut_sweep_sensitivity_analysis")
    )
  }))
  mapping <- stats::setNames(lapply(seq_along(ids), function(i) {
    list(metric = metrics[[i]], reference = if (metrics[[i]] == "decision_transition_probability") transition_rows$reference[[match(ids[[i]], paste("decision_transition", transition_rows$reference, transition_rows$target, sep = "__"))]] else NULL,
      target = if (metrics[[i]] == "decision_transition_probability") transition_rows$target[[match(ids[[i]], paste("decision_transition", transition_rows$reference, transition_rows$target, sep = "__"))]] else NULL,
      cut = if (metrics[[i]] == "cut_sweep_sensitivity_analysis") as.double(sub("^cut_sweep__", "", ids[[i]])) else NULL)
  }), ids)
  estimator <- function(data, draw_id) {
    values <- stats::setNames(rep(NA_real_, nrow(estimands)), estimands$estimand_id)
    failures <- character()
    for (id in estimands$estimand_id) {
      map <- mapping[[id]]
      if (map$metric == "cut_sweep_sensitivity_analysis") {
        alternate <- policy; alternate$cuts <- map$cut
        tmp <- data
        target_ok <- tmp$target_scored; comparator_ok <- tmp$comparator_scored
        tmp$target_decision[target_ok] <- pair_decision_classify(pair_decision_score_numeric(tmp$target_score[target_ok], design$scale), alternate)
        tmp$comparator_decision[comparator_ok] <- pair_decision_classify(pair_decision_score_numeric(tmp$comparator_score[comparator_ok], design$scale), alternate)
        result <- pair_decision_metric_value("decision_concordance_rate", tmp, alternate)
      } else {
        result <- pair_decision_metric_value(map$metric, data, policy, map$reference, map$target)
      }
      values[[id]] <- result$value
      if (!is.null(result$failure)) failures[[id]] <- result$failure
    }
    pair_estimator_output(values, failures)
  }
  plan <- pair_build_analysis_plan(
    design = design,
    question = "How do target operational decisions differ from comparator decisions under the declared policy?",
    module = "decisions", target = target, comparator = comparator,
    scope = "declared operational decision policy", unit = policy$unit,
    reference_policy = design$context$reference, estimands = estimands, methods = methods,
    metric_selection = selection,
    aggregation = if (is.null(policy$aggregation)) pair_aggregation(unit = policy$unit, method = "none") else policy$aggregation,
    inference = inference
  )
  available <- stats::setNames(vapply(plan$estimands$estimand_id, function(id) {
    map <- mapping[[id]]; pair_decision_metric_value(if (map$metric == "cut_sweep_sensitivity_analysis") "decision_concordance_rate" else map$metric, prepared$data, policy, map$reference, map$target)$n
  }, integer(1)), plan$estimands$estimand_id)
  required <- stats::setNames(rep(as.integer(nrow(prepared$data)), nrow(plan$estimands)), plan$estimands$estimand_id)
  transition <- vctrs::vec_rbind(!!!lapply(split(transition_rows, seq_len(nrow(transition_rows))), function(row) {
    x <- prepared$data[prepared$data$eligible_decision & prepared$data$comparator_decision == row$reference, , drop = FALSE]
    tibble::tibble(reference_decision = row$reference, target_decision = row$target,
      numerator = sum(x$target_decision == row$target), denominator = nrow(x),
      probability = if (nrow(x)) mean(x$target_decision == row$target) else NA_real_)
  }))
  diagnostics <- list(
    policy_manifest = tibble::tibble(
      cuts = paste(policy$cuts, collapse = ","), boundary = policy$boundary, rounding_rule = policy$rounding_rule,
      rounding_digits = if (is.null(policy$rounding_digits)) NA_integer_ else policy$rounding_digits,
      missing = policy$missing, positive_category = policy$positive_category, higher_is_positive = policy$higher_is_positive,
      aggregation_provenance = !is.null(policy$aggregation_provenance), terminology_level = if (gold) "criterion_gated_classification" else "neutral_operational"
    ),
    transition = transition,
    no_score_accounting = tibble::tibble(
      target_scored = sum(prepared$data$target_scored), comparator_scored = sum(prepared$data$comparator_scored),
      eligible_decision = sum(prepared$data$eligible_decision), total_units = nrow(prepared$data)
    ),
    cut_sweep = tibble::tibble(requested_cut = if (is.null(requested_sweep)) numeric() else requested_sweep),
    group_links = tibble::tibble(group = if (is.null(groups)) character() else pair_ordered_names(unique(groups))),
    assumptions = pair_assumption_table(list(
      c("operational_policy", "met", "Explicit policy manifest", "PAIR does not optimize or recommend a cut.", NA_character_),
      c("gold_terminology", if (gold) "met" else "not_applicable", if (gold) "validated structural gate" else "neutral terminology", "Structural completeness does not certify scientific gold-standard quality.", NA_character_),
      c("decision_consequences", "not_checkable", "Score substitution only", "Consequences beyond score substitution are outside this result.", NA_character_)
    ))
  )
  pair_run_common_engine(
    design, plan, prepared$data, estimator,
    counts = list(n_units = available, n_pairs = available), diagnostics = diagnostics,
    missingness = pair_m4_missingness(plan, required, available, required - available, policy$missing, "operational_no_score_or_unmatched"),
    evidence_claim = list(
      supported = "Operational decision concordance, directional discordance, transitions, and registered sensitivity cuts under the declared policy.",
      unsupported = c("threshold optimization", "automatic policy recommendation", "accuracy without a criterion gate", "overall audit verdict"),
      interpretation_limits = "Results depend on the declared operational policy, reference role, no-score handling, and observed decision units; sweep intervals are pointwise."
    ),
    call = match.call(), analysis_class = "pair_decision_concordance"
  )
}
