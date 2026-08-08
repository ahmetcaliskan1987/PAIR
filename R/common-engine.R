pair_count_for_estimand <- function(value, estimand_id, default = NA_integer_) {
  if (is.null(value)) return(as.integer(default))
  if (length(value) == 1L && is.null(names(value))) return(as.integer(value))
  if (!is.null(names(value)) && estimand_id %in% names(value)) {
    return(as.integer(value[[estimand_id]]))
  }
  as.integer(default)
}

pair_default_missingness <- function(plan, counts) {
  vctrs::vec_rbind(!!!lapply(plan$estimands$estimand_id, function(estimand_id) {
    n_units <- pair_count_for_estimand(counts$n_units, estimand_id, 0L)
    tibble::tibble(
      estimand_id = estimand_id,
      required_units = n_units,
      available_units = n_units,
      excluded_units = 0L,
      coverage = if (n_units > 0L) 1 else 0,
      missing_policy = plan$aggregation$missing,
      exclusion_reasons = list(character())
    )
  }))
}

pair_result_estimate_table <- function(plan, bootstrap, counts, scale) {
  summary <- bootstrap$summary
  rows <- lapply(seq_len(nrow(plan$estimands)), function(i) {
    spec <- plan$estimands[i, , drop = FALSE]
    row <- summary[summary$estimand_id == spec$estimand_id, , drop = FALSE]
    if (nrow(row) != 1L) {
      pair_abort(
        "backend_failure",
        "Estimator output did not resolve to exactly one planned estimand.",
        estimand_id = spec$estimand_id
      )
    }
    tibble::tibble(
      estimand_id = spec$estimand_id,
      metric = spec$metric,
      estimate = row$estimate,
      std_error = row$std_error,
      conf_low = row$conf_low,
      conf_high = row$conf_high,
      conf_level = row$conf_level,
      n_units = pair_count_for_estimand(counts$n_units, spec$estimand_id),
      n_pairs = pair_count_for_estimand(counts$n_pairs, spec$estimand_id),
      n_clusters = row$n_clusters,
      cluster_definition = plan$inference$cluster_definition,
      aggregation_level = paste(plan$unit, plan$aggregation$method, sep = ":"),
      reference_policy = plan$reference_policy$role,
      method_id = spec$method_id,
      scale = scale$type,
      unit = plan$unit,
      stratum = spec$stratum,
      status = row$status,
      reason_code = row$reason_code
    )
  })
  vctrs::vec_rbind(!!!rows)
}

pair_estimability_issues <- function(estimates, module) {
  affected <- estimates[
    estimates$status %in% c("estimate_only", "not_estimable"),
    , drop = FALSE
  ]
  if (!nrow(affected)) return(pair_issue_table())
  vctrs::vec_rbind(!!!lapply(seq_len(nrow(affected)), function(i) {
    pair_issue(
      "estimand_not_estimable", "estimation", module = module,
      entity_ids = affected$estimand_id[[i]],
      message = paste0(
        "An estimand or requested uncertainty component was not fully estimable: ",
        affected$reason_code[[i]], "."
      ),
      details = list(
        estimand_id = affected$estimand_id[[i]],
        estimate_status = affected$status[[i]],
        reason_code = affected$reason_code[[i]]
      )
    )
  }))
}

pair_run_common_engine <- function(
  design,
  plan,
  prepared,
  estimator,
  counts = list(),
  diagnostics = list(),
  missingness = NULL,
  evidence_claim = list(
    supported = character(),
    unsupported = character(),
    interpretation_limits = "M2 infrastructure fixture; no psychometric evidence claim."
  ),
  call = NULL,
  analysis_class = NULL,
  privacy_ledger = NULL,
  signal = TRUE
) {
  if (!inherits(design, "pair_design") || !inherits(plan, "pair_analysis_plan")) {
    pair_contract_error("The common engine requires a validated design and analysis plan.")
  }
  if (!is.data.frame(prepared)) {
    pair_contract_error("Prepared analysis input must be a data frame.", "prepared")
  }
  pair_assert_flag(signal, "signal")
  bootstrap <- pair_run_cluster_bootstrap(prepared, design, plan, estimator)
  estimates <- pair_result_estimate_table(plan, bootstrap, counts, design$scale)
  if (is.null(missingness)) missingness <- pair_default_missingness(plan, counts)
  privacy_issues <- pair_issue_table()
  if (!is.null(privacy_ledger)) {
    estimates <- pair_redact_keyed_table(estimates, privacy_ledger)
    diagnostics <- pair_redact_nested_tables(diagnostics, privacy_ledger)
    missingness <- pair_redact_keyed_table(missingness, privacy_ledger)
    bootstrap <- pair_redact_bootstrap(bootstrap, privacy_ledger)
    suppressed <- pair_suppressed_quantity_ids(privacy_ledger)
    if (length(suppressed)) {
      privacy_issues <- pair_issue(
        "privacy_suppression", "privacy", severity = "info", module = plan$module,
        entity_ids = suppressed,
        message = "One or more result quantities were redacted by the declared disclosure-control policy."
      )
    }
  }
  acceptance_result <- pair_evaluate_acceptance(
    design$context$acceptance_criteria,
    plan,
    estimates,
    missingness,
    bootstrap
  )
  all_issues <- pair_bind_issues(
    design$issues,
    bootstrap$issues,
    pair_estimability_issues(estimates, plan$module),
    privacy_issues,
    acceptance_result$issues
  )
  result <- pair_new_result(
    design = design,
    plan = plan,
    estimates = estimates,
    diagnostics = diagnostics,
    missingness = missingness,
    acceptance_evaluation = acceptance_result$evaluation,
    issues = all_issues,
    evidence_claim = evidence_claim,
    bootstrap = bootstrap,
    privacy_ledger = privacy_ledger,
    call = call,
    analysis_class = analysis_class
  )
  if (signal) pair_signal_issues(all_issues, strict = FALSE)
  result
}
