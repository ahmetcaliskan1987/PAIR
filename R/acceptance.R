.pair_acceptance_uncertainty_rules <- c(
  "point_estimate",
  "lower_ci",
  "upper_ci",
  "confidence_interval",
  "equivalence_interval"
)

pair_acceptance_table <- function() {
  pair_result_schema()$table_prototypes$acceptance
}

pair_criterion_band <- function(criterion) {
  tolerance <- criterion$tolerance
  if (is.null(tolerance)) {
    pair_contract_error("A `within` or equivalence criterion requires tolerance.", "tolerance")
  }
  center <- if (is.null(criterion$threshold)) 0 else criterion$threshold[[1L]]
  if (length(tolerance) == 1L && tolerance >= 0) {
    return(c(center - tolerance, center + tolerance))
  }
  if (length(tolerance) == 2L && tolerance[[1L]] <= tolerance[[2L]]) {
    return(as.double(tolerance))
  }
  pair_contract_error("Tolerance must be one non-negative radius or two ordered bounds.", "tolerance")
}

pair_compare_scalar <- function(value, operator, threshold, criterion) {
  if (operator == "within") {
    band <- pair_criterion_band(criterion)
    return(value >= band[[1L]] && value <= band[[2L]])
  }
  if (is.null(threshold) || length(threshold) != 1L) {
    pair_contract_error("Scalar acceptance operators require one threshold.", "threshold")
  }
  switch(
    operator,
    ">=" = value >= threshold,
    ">" = value > threshold,
    "<=" = value <= threshold,
    "<" = value < threshold,
    "==" = isTRUE(all.equal(value, threshold, tolerance = 0)),
    pair_contract_error("Unknown acceptance operator.", "operator")
  )
}

pair_acceptance_value <- function(criterion, estimate, conf_low, conf_high) {
  rule <- criterion$uncertainty_rule
  if (!rule %in% .pair_acceptance_uncertainty_rules) {
    pair_contract_error("Unknown acceptance uncertainty rule.", "uncertainty_rule")
  }
  if (rule == "point_estimate") {
    if (!is.finite(estimate)) return(list(verdict = NA, reason = "estimate_not_available"))
    return(list(
      verdict = pair_compare_scalar(estimate, criterion$operator, criterion$threshold, criterion),
      reason = NA_character_
    ))
  }
  if (!is.finite(conf_low) || !is.finite(conf_high)) {
    return(list(verdict = NA, reason = "required_inference_not_available"))
  }
  if (rule == "lower_ci") {
    value <- conf_low
    verdict <- pair_compare_scalar(value, criterion$operator, criterion$threshold, criterion)
  } else if (rule == "upper_ci") {
    value <- conf_high
    verdict <- pair_compare_scalar(value, criterion$operator, criterion$threshold, criterion)
  } else if (rule == "equivalence_interval" || criterion$operator == "within") {
    band <- pair_criterion_band(criterion)
    verdict <- conf_low >= band[[1L]] && conf_high <= band[[2L]]
  } else if (criterion$operator %in% c(">=", ">")) {
    verdict <- pair_compare_scalar(conf_low, criterion$operator, criterion$threshold, criterion)
  } else if (criterion$operator %in% c("<=", "<")) {
    verdict <- pair_compare_scalar(conf_high, criterion$operator, criterion$threshold, criterion)
  } else {
    return(list(verdict = NA, reason = "uncertainty_rule_operator_mismatch"))
  }
  list(verdict = verdict, reason = NA_character_)
}

pair_acceptance_coverage <- function(missingness, estimand_id) {
  required <- c("estimand_id", "coverage", "missing_policy")
  if (!is.data.frame(missingness) || !all(required %in% names(missingness))) {
    return(list(coverage = NA_real_, missing_policy = NA_character_))
  }
  row <- missingness[missingness$estimand_id == estimand_id, , drop = FALSE]
  if (nrow(row) != 1L) return(list(coverage = NA_real_, missing_policy = NA_character_))
  list(coverage = as.double(row$coverage[[1L]]), missing_policy = row$missing_policy[[1L]])
}

pair_evaluate_acceptance <- function(criteria, plan, estimates, missingness, bootstrap) {
  if (!length(criteria)) {
    return(list(evaluation = pair_acceptance_table(), issues = pair_issue_table()))
  }
  if (!all(vapply(criteria, inherits, logical(1), what = "pair_acceptance_criterion_spec"))) {
    pair_contract_error("Acceptance criteria must be validated specifications.", "acceptance_criteria")
  }
  matched <- vapply(criteria, function(criterion) {
    identical(criterion$module, plan$module) &&
      criterion$estimand %in% plan$estimands$estimand_id &&
      criterion$metric %in% plan$estimands$metric[plan$estimands$estimand_id == criterion$estimand] &&
      identical(criterion$scope, plan$scope)
  }, logical(1))
  criteria <- criteria[matched]
  if (!length(criteria)) {
    return(list(evaluation = pair_acceptance_table(), issues = pair_issue_table()))
  }
  rows <- list()
  issue_rows <- list()
  for (i in seq_along(criteria)) {
    criterion <- criteria[[i]]
    estimate_row <- estimates[estimates$estimand_id == criterion$estimand &
      estimates$metric == criterion$metric, , drop = FALSE]
    if (nrow(estimate_row) != 1L) {
      pair_contract_error("Acceptance matching found a non-unique estimand row.", "estimand")
    }
    coverage <- pair_acceptance_coverage(missingness, criterion$estimand)
    verdict <- "indeterminate"
    reason <- NA_character_
    draw_source_id <- NA_character_
    if (estimate_row$status[[1L]] == "suppressed") {
      verdict <- "indeterminate"
      reason <- "privacy_suppression"
    } else if (criterion$registration == "post_hoc") {
      verdict <- "not_evaluated"
      reason <- "post_hoc_criterion"
      issue_rows[[length(issue_rows) + 1L]] <- pair_issue(
        "post_hoc_criterion", "acceptance", module = plan$module,
        entity_ids = criterion$id,
        message = "A post-hoc criterion was recorded without a formal acceptance verdict."
      )
    } else if (!is.finite(estimate_row$estimate[[1L]]) ||
               estimate_row$status[[1L]] == "not_estimable") {
      reason <- "estimate_not_available"
    } else if (!is.finite(coverage$coverage)) {
      reason <- "coverage_not_available"
    } else if (!identical(coverage$missing_policy, criterion$missing_policy)) {
      reason <- "missing_policy_mismatch"
    } else if (coverage$coverage < criterion$min_coverage) {
      reason <- "minimum_coverage_not_met"
    } else {
      conf_low <- estimate_row$conf_low[[1L]]
      conf_high <- estimate_row$conf_high[[1L]]
      needs_ci <- criterion$uncertainty_rule != "point_estimate"
      if (needs_ci && nrow(bootstrap$draws) && criterion$estimand %in% colnames(bootstrap$draws)) {
        values <- bootstrap$draws[, criterion$estimand]
        values <- values[is.finite(values) & !is.na(values)]
        failure_rate <- if (nrow(bootstrap$draws)) 1 - length(values) / nrow(bootstrap$draws) else 1
        if (length(values) >= 2L && failure_rate <= plan$inference$request$max_failure_rate) {
          alpha <- (1 - plan$inference$request$level) / 2
          interval <- stats::quantile(values, c(alpha, 1 - alpha), names = FALSE, type = 7)
          conf_low <- interval[[1L]]
          conf_high <- interval[[2L]]
          draw_source_id <- bootstrap$draw_source_id
        }
      }
      evaluated <- pair_acceptance_value(
        criterion, estimate_row$estimate[[1L]], conf_low, conf_high
      )
      if (is.na(evaluated$verdict)) {
        reason <- evaluated$reason
      } else {
        verdict <- if (evaluated$verdict) "met" else "not_met"
      }
    }
    rows[[i]] <- tibble::tibble(
      criterion_id = criterion$id,
      module = criterion$module,
      estimand_id = criterion$estimand,
      metric = criterion$metric,
      scope = criterion$scope,
      registration = criterion$registration,
      verdict = verdict,
      reason_code = reason,
      operator = criterion$operator,
      threshold = if (is.null(criterion$threshold)) NA_real_ else as.double(criterion$threshold[[1L]]),
      tolerance = list(criterion$tolerance),
      uncertainty_rule = criterion$uncertainty_rule,
      min_coverage = criterion$min_coverage,
      observed_coverage = coverage$coverage,
      estimate = estimate_row$estimate[[1L]],
      conf_low = estimate_row$conf_low[[1L]],
      conf_high = estimate_row$conf_high[[1L]],
      draw_source_id = draw_source_id,
      criterion_version = criterion$version
    )
  }
  list(
    evaluation = vctrs::vec_rbind(!!!rows),
    issues = if (length(issue_rows)) do.call(pair_bind_issues, issue_rows) else pair_issue_table()
  )
}
