pair_human_benchmark_selectors <- function(design, target, comparator) {
  reference <- design$context$reference
  if (is.null(reference) || is.null(reference$selector) ||
      !inherits(reference$selector, "pair_selector_spec") ||
      reference$selector$source != "human") return(NULL)
  reference_ids <- pair_resolve_selector_for_plan(
    reference$selector, design, "human_benchmark"
  )$scoring_config_id
  comparator_ids <- pair_resolve_selector_for_plan(comparator, design, "comparator")$scoring_config_id
  configs <- design$pair_data$scoring_configs
  human_ids <- configs$scoring_config_id[configs$source == "human"]
  candidates <- pair_ordered_names(unique(c(reference_ids, intersect(comparator_ids, human_ids))))
  if (length(candidates) < 2L) return(NULL)
  list(a = candidates[[1L]], b = candidates[[2L]])
}

pair_combine_estimators <- function(...) {
  estimators <- list(...)
  function(data, draw_id) {
    outputs <- lapply(estimators, function(estimator) estimator(data, draw_id))
    estimates <- unlist(lapply(outputs, `[[`, "estimates"), use.names = TRUE)
    failures <- unlist(lapply(outputs, `[[`, "failures"), use.names = TRUE)
    pair_estimator_output(estimates, failures)
  }
}

#' Evaluate scale-specific agreement between two scoring sources
#'
#' @param design A validated [audit_design()] result.
#' @param target,comparator Explicit configuration identifiers or [pair_selector()] specs.
#' @param metrics `"auto"` and/or registered explicit agreement metrics.
#' @param unit Analysis unit.
#' @param aggregation Optional computable aggregation rule.
#' @param human_benchmark Whether to add an explicitly declared human benchmark.
#' @param icc Optional explicit [pair_icc()] specification.
#' @param stratify_by Optional canonical unit fields for stratified estimates.
#' @param inference A [pair_inference()] specification.
#'
#' @return A `pair_agreement` / `pair_result` object.
#' @examples
#' vignette("getting-started", package = "PAIR")
#' @export
score_agreement <- function(
  design,
  target,
  comparator,
  metrics = "auto",
  unit = c("response", "person"),
  aggregation = NULL,
  human_benchmark = c("auto", "none"),
  icc = NULL,
  stratify_by = NULL,
  inference = pair_inference()
) {
  pair_assert_evidence_design(design, "agreement")
  unit <- pair_match_arg(unit, c("response", "person"), "unit")
  human_benchmark <- pair_match_arg(human_benchmark, c("auto", "none"), "human_benchmark")
  aggregation <- pair_resolve_evidence_aggregation(design, unit, aggregation)
  selection <- pair_normalize_metric_selection(metrics, "agreement", design$scale)
  if (!is.null(icc)) {
    pair_validate_icc_scale(icc, design$scale)
    if (!inherits(icc, "pair_icc_spec")) {
      pair_contract_error("{.arg icc} must be created by {.fn pair_icc}.", "icc")
    }
    contract <- pair_icc_backend_contract(icc)
    selection <- pair_selection_add_semantic_metric(
      selection, "icc", paste0("icc:", icc$icc_id), contract$method_id,
      pair_metric_method_text("icc")
    )
  }

  prepared <- pair_prepare_two_sources(design, target, comparator, unit, aggregation)
  strata <- pair_prepare_strata(prepared$data, stratify_by)
  prepared$data <- strata$data
  parts <- pair_scalar_specs(selection$metrics, design$scale, icc = icc)
  specs <- pair_add_stratified_estimands(pair_bind_spec_parts(parts), strata$levels)
  estimator_estimands <- specs$estimands
  estimator <- pair_make_pair_estimator(estimator_estimands, design$scale, icc = icc)
  selectors <- list()
  contrasts <- list()
  benchmark <- NULL

  if (human_benchmark == "auto") {
    benchmark_selectors <- pair_human_benchmark_selectors(design, target, comparator)
    if (!is.null(benchmark_selectors)) {
      benchmark <- pair_prepare_two_sources(
        design, benchmark_selectors$a, benchmark_selectors$b, unit, aggregation
      )
      names(benchmark$data)[names(benchmark$data) == "target"] <- "benchmark_a"
      names(benchmark$data)[names(benchmark$data) == "comparator"] <- "benchmark_b"
      benchmark_keep <- benchmark$data[, c("unit_id", "benchmark_a", "benchmark_b"), drop = FALSE]
      prepared$data <- merge(prepared$data, benchmark_keep, by = "unit_id", all = TRUE, sort = FALSE)
      lookup <- pair_unit_lookup(design, unit)
      lookup_key <- if (unit == "response") "response_id" else "person_id"
      names(lookup)[names(lookup) == lookup_key] <- "unit_id"
      for (field in setdiff(names(lookup), names(prepared$data))) {
        prepared$data[[field]] <- lookup[[field]][match(prepared$data$unit_id, lookup$unit_id)]
      }
      if (unit == "response") prepared$data$response_id <- prepared$data$unit_id
      if (unit == "person") prepared$data$person_id <- prepared$data$unit_id
      if (!is.null(stratify_by)) prepared$data <- pair_prepare_strata(prepared$data, stratify_by)$data

      benchmark_parts <- pair_scalar_specs(
        selection$metrics, design$scale, prefix = "human_benchmark__", icc = icc
      )
      benchmark_specs <- pair_add_stratified_estimands(
        pair_bind_spec_parts(benchmark_parts), strata$levels
      )
      specs$estimands <- vctrs::vec_rbind(specs$estimands, benchmark_specs$estimands)
      specs$methods <- vctrs::vec_rbind(specs$methods, benchmark_specs$methods)
      specs$methods <- specs$methods[!duplicated(specs$methods$method_id), , drop = FALSE]
      estimator <- pair_combine_estimators(
        pair_make_pair_estimator(estimator_estimands, design$scale, icc = icc),
        pair_make_pair_estimator(
          benchmark_specs$estimands, design$scale, prefix = "human_benchmark__",
          icc = icc, target_col = "benchmark_a", comparator_col = "benchmark_b"
        )
      )
      selectors <- list(human_benchmark_a = benchmark_selectors$a, human_benchmark_b = benchmark_selectors$b)
    }
  }

  plan <- pair_build_analysis_plan(
    design = design,
    question = "To what extent do target and comparator give the same or similar observed score for the same unit?",
    module = "agreement",
    target = target,
    comparator = comparator,
    scope = if (is.null(stratify_by)) "all matched units" else paste("all matched units; stratified by", paste(stratify_by, collapse = ", ")),
    unit = unit,
    estimands = specs$estimands,
    methods = specs$methods,
    metric_selection = selection,
    aggregation = aggregation,
    inference = inference,
    selectors = selectors,
    strata = stratify_by,
    contrasts = contrasts
  )
  n_main <- sum(stats::complete.cases(prepared$data[, c("target", "comparator"), drop = FALSE]))
  counts <- stats::setNames(rep(as.integer(n_main), nrow(plan$estimands)), plan$estimands$estimand_id)
  if (!is.null(benchmark)) {
    ids <- grepl("human_benchmark__", plan$estimands$estimand_id, fixed = TRUE)
    n_benchmark <- sum(stats::complete.cases(prepared$data[, c("benchmark_a", "benchmark_b"), drop = FALSE]))
    counts[ids] <- as.integer(n_benchmark)
  }
  if (length(strata$levels)) {
    for (level in strata$levels) {
      key <- substr(pair_fingerprint_object("PAIR-stratum", level), 1L, 12L)
      ids <- grepl(paste0("^stratum_", key, "__"), names(counts))
      counts[ids] <- sum(prepared$data$.stratum == level & stats::complete.cases(
        prepared$data[, c("target", "comparator"), drop = FALSE]
      ))
    }
  }
  diagnostics <- pair_pair_diagnostics(prepared$data, design$scale)
  diagnostics$assumptions <- pair_assumption_table(list(
    c("paired_units", if (n_main > 0L) "met" else "not_met",
      paste(n_main, "matched scored units"),
      "Agreement estimates describe only the matched scored subset.", NA_character_),
    c("scale_contract", "met", pair_scale_contract_key(design$scale),
      "Only scale-eligible metrics were planned.", NA_character_),
    c("reference_independence", "not_checkable", "Not inferable from score data.",
      "Any production dependence between sources must be interpreted from provenance.", NA_character_)
  ))
  missingness <- pair_missingness_for_plan(
    plan, prepared$required, n_main, max(0L, prepared$required - n_main)
  )
  pair_run_common_engine(
    design = design,
    plan = plan,
    prepared = prepared$data,
    estimator = estimator,
    counts = list(n_units = counts, n_pairs = counts),
    diagnostics = diagnostics,
    missingness = missingness,
    evidence_claim = list(
      supported = "Scale-specific observed-score agreement for explicitly selected matched sources.",
      unsupported = c("validity", "truth accuracy", "reliability verdict", "overall audit verdict"),
      interpretation_limits = paste(
        "Agreement is conditional on the observed design, declared scale, aggregation,",
        "matched scored units, and any stated reference-construction provenance."
      )
    ),
    call = match.call(),
    analysis_class = "pair_agreement"
  )
}
