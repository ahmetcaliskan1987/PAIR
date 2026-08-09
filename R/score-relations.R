pair_relations_specs <- function(design, criteria) {
  if (!is.character(criteria) || !length(criteria) || anyNA(criteria) || any(!nzchar(criteria))) {
    pair_contract_error("criteria must contain explicit canonical criterion identifiers.", "criteria")
  }
  declared <- design$context$external_criteria
  selected <- pair_validate_criterion_selection(declared, pair_ordered_names(unique(criteria)))
  ids <- vapply(selected, `[[`, character(1), "criterion_id")
  absent <- setdiff(criteria, ids)
  if (length(absent)) pair_contract_error("criteria contains an undeclared criterion identifier.", "criteria")
  if (any(vapply(selected, function(x) x$target_relation == "algebraic_derivative", logical(1)))) {
    pair_abort("criterion_target_leakage", "An algebraically derived criterion cannot be used as relations evidence.")
  }
  selected[match(pair_ordered_names(unique(criteria)), ids)]
}

pair_relations_aggregation <- function(specs, aggregation) {
  declared <- specs[[1L]]$aggregation
  unit <- specs[[1L]]$unit
  if (is.null(declared)) declared <- pair_aggregation(unit = unit, method = "none")
  if (is.null(aggregation)) return(declared)
  if (!inherits(aggregation, "pair_aggregation_spec") || !identical(aggregation$unit, unit)) {
    pair_abort("criterion_unit_mismatch", "Relations aggregation must match the declared criterion unit.", field = "aggregation")
  }
  if (!identical(
    pair_fingerprint_object("PAIR-relations-aggregation", aggregation),
    pair_fingerprint_object("PAIR-relations-aggregation", declared)
  )) {
    pair_abort("criterion_unit_mismatch", "Relations aggregation must exactly match the criterion target-aggregation contract.", field = "aggregation")
  }
  aggregation
}

pair_relations_prepare <- function(design, target, comparator, specs, aggregation, by) {
  unit <- specs[[1L]]$unit
  target_scores <- pair_collapse_selector(design, target, unit, aggregation, "target")
  names(target_scores)[[2L]] <- "target_score"
  comparator_scores <- NULL
  if (!is.null(comparator)) {
    comparator_scores <- pair_collapse_selector(design, comparator, unit, aggregation, "comparator")
    names(comparator_scores)[[2L]] <- "comparator_score"
  }
  criteria_data <- design$pair_data$criteria
  rows <- lapply(specs, function(spec) {
    observed <- criteria_data[
      criteria_data$criterion_id == spec$criterion_id & criteria_data$unit == spec$unit,
      c("unit_id", "value"), drop = FALSE
    ]
    if (anyDuplicated(observed$unit_id)) {
      pair_abort(
        "analysis_contract_violation",
        "Relations does not aggregate repeated criterion observations; supply one declared observation per unit.",
        criterion_id = spec$criterion_id
      )
    }
    names(observed)[[2L]] <- "criterion_value"
    observed$criterion_value <- as.character(observed$criterion_value)
    out <- merge(target_scores, observed, by = "unit_id", all = TRUE, sort = FALSE)
    if (!is.null(comparator_scores)) out <- merge(out, comparator_scores, by = "unit_id", all = TRUE, sort = FALSE)
    out$criterion_id <- spec$criterion_id
    out
  })
  out <- tibble::as_tibble(vctrs::vec_rbind(!!!rows))
  lookup <- pair_unit_lookup(design, unit)
  lookup_key <- if (unit == "response") "response_id" else "person_id"
  names(lookup)[names(lookup) == lookup_key] <- "unit_id"
  out <- merge(out, lookup, by = "unit_id", all.x = TRUE, sort = FALSE)
  if (unit == "response") out$response_id <- out$unit_id else out$person_id <- out$unit_id
  strata <- pair_prepare_strata(out, by, "by")
  list(data = strata$data, unit = unit, strata = strata)
}

pair_relations_value <- function(data, spec, role, method) {
  score <- data[[if (role == "target") "target_score" else "comparator_score"]]
  criterion <- data$criterion_value
  target_scale <- attr(spec, "target_scale")
  method_base <- sub("_correlation$", "", method)
  if (method_base == "point_biserial" && !pair_scale_contract_key(target_scale) %in% c("ordinal_equal", "continuous")) {
    return(list(value = NA_real_, n = 0L, failure = "zero_variance"))
  }
  x <- pair_m4_score_for_relation(score, target_scale, method_base, criterion = FALSE)
  y <- pair_m4_score_for_relation(criterion, spec$scale, method_base, criterion = method_base == "point_biserial")
  pair_m4_safe_cor(x, y, if (method_base == "point_biserial") "pearson" else method_base)
}

#' Evaluate relations-to-other-variables evidence for declared external criteria
#'
#' @param design A validated [audit_design()] result.
#' @param target Explicit target scoring selector.
#' @param criteria Canonical criterion identifiers declared in the context.
#' @param comparator Optional paired comparator selector.
#' @param aggregation Optional aggregation matching every selected criterion contract.
#' @param method Registered relations method or deterministic `"auto"`.
#' @param contrast Whether to include paired target-minus-comparator associations.
#' @param by Optional canonical unit fields defining strata.
#' @param inference A [pair_inference()] specification.
#'
#' @return A `pair_relations` / `pair_result` object.
#' @examples
#' vignette("interpreting-an-audit", package = "PAIR")
#' @export
score_relations <- function(
  design,
  target,
  criteria,
  comparator = NULL,
  aggregation = NULL,
  method = c("auto", "pearson", "spearman", "point_biserial"),
  contrast = !is.null(comparator),
  by = NULL,
  inference = pair_inference()
) {
  pair_m4_require_eligible(design, "relations")
  method <- pair_match_arg(method, c("auto", "pearson", "spearman", "point_biserial"), "method")
  pair_assert_flag(contrast, "contrast")
  if (contrast && is.null(comparator)) pair_contract_error("contrast = TRUE requires comparator.", "contrast")
  specs <- pair_relations_specs(design, criteria)
  aggregation <- pair_relations_aggregation(specs, aggregation)
  chosen <- vapply(specs, function(spec) {
    metric <- pair_validate_relations_method(method, spec$scale)
    if (metric == "point_biserial_correlation" &&
        !pair_scale_contract_key(design$scale) %in% c("ordinal_equal", "continuous")) {
      pair_abort("scale_metric_mismatch", "Point-biserial relations require a numeric/equal-spacing target score contract.")
    }
    metric
  }, character(1))
  names(chosen) <- vapply(specs, `[[`, character(1), "criterion_id")
  selected_metrics <- pair_ordered_names(unique(chosen))
  selection <- pair_m4_metric_selection(
    "relations", selected_metrics, method,
    list(dispatch = "criterion_scale", criterion_ids = vapply(specs, `[[`, character(1), "criterion_id"))
  )
  prepared <- pair_relations_prepare(design, target, comparator, specs, aggregation, by)
  methods <- pair_m4_methods("relations", selected_metrics)
  spec_lookup <- stats::setNames(specs, vapply(specs, `[[`, character(1), "criterion_id"))
  base_rows <- list(); mapping <- list(); contrasts <- list()
  for (criterion_id in names(spec_lookup)) {
    metric <- chosen[[criterion_id]]
    for (stratum in if (length(prepared$strata$levels)) prepared$strata$levels else NA_character_) {
      key <- if (is.na(stratum)) "all" else substr(pair_fingerprint_object("PAIR-stratum", stratum), 1L, 12L)
      target_id <- paste("criterion", criterion_id, key, "target", sep = "__")
      row <- pair_m4_estimand_rows(metric, methods, stats::setNames(target_id, metric), stratum = stratum)
      base_rows[[length(base_rows) + 1L]] <- row
      mapping[[target_id]] <- list(criterion_id = criterion_id, role = "target", metric = metric, stratum = stratum)
      if (!is.null(comparator)) {
        comparator_id <- paste("criterion", criterion_id, key, "comparator", sep = "__")
        row <- pair_m4_estimand_rows(metric, methods, stats::setNames(comparator_id, metric), stratum = stratum)
        base_rows[[length(base_rows) + 1L]] <- row
        mapping[[comparator_id]] <- list(criterion_id = criterion_id, role = "comparator", metric = metric, stratum = stratum)
        if (contrast) {
          difference_id <- paste("criterion", criterion_id, key, "target_minus_comparator", sep = "__")
          row <- pair_m4_estimand_rows(metric, methods, stats::setNames(difference_id, metric), stratum = stratum)
          row$primary <- FALSE
          base_rows[[length(base_rows) + 1L]] <- row
          contrasts[[difference_id]] <- stats::setNames(c(1, -1), c(target_id, comparator_id))
        }
      }
    }
  }
  estimands <- vctrs::vec_rbind(!!!base_rows)
  estimator_ids <- setdiff(estimands$estimand_id, names(contrasts))
  estimator <- function(data, draw_id) {
    values <- stats::setNames(rep(NA_real_, length(estimator_ids)), estimator_ids)
    failures <- character()
    for (id in estimator_ids) {
      map <- mapping[[id]]
      subset <- data[data$criterion_id == map$criterion_id, , drop = FALSE]
      if (!is.na(map$stratum)) subset <- subset[subset$.stratum == map$stratum, , drop = FALSE]
      criterion_spec <- spec_lookup[[map$criterion_id]]
      attr(criterion_spec, "target_scale") <- design$scale
      result <- pair_relations_value(subset, criterion_spec, map$role, map$metric)
      values[[id]] <- result$value
      if (!is.null(result$failure)) failures[[id]] <- result$failure
    }
    pair_estimator_output(values, failures)
  }
  plan <- pair_build_analysis_plan(
    design = design,
    question = "How do declared target and comparator scores relate to external criteria at the declared analysis unit?",
    module = "relations", target = target, comparator = comparator,
    scope = if (is.null(by)) "declared criterion units" else paste("declared criterion units; by", paste(by, collapse = ", ")),
    unit = prepared$unit, estimands = estimands, methods = methods, metric_selection = selection,
    aggregation = aggregation, inference = inference, strata = by, contrasts = contrasts
  )
  count_for <- function(id) {
    if (id %in% names(contrasts)) {
      base <- names(contrasts[[id]])
      return(min(vapply(base, count_for, integer(1))))
    }
    map <- mapping[[id]]; subset <- prepared$data[prepared$data$criterion_id == map$criterion_id, , drop = FALSE]
    if (!is.na(map$stratum)) subset <- subset[subset$.stratum == map$stratum, , drop = FALSE]
    source <- if (map$role == "target") subset$target_score else subset$comparator_score
    as.integer(sum(!is.na(source) & !is.na(subset$criterion_value)))
  }
  available <- stats::setNames(vapply(plan$estimands$estimand_id, count_for, integer(1)), plan$estimands$estimand_id)
  required <- stats::setNames(vapply(plan$estimands$estimand_id, function(id) {
    if (id %in% names(contrasts)) return(max(available[names(contrasts[[id]])]))
    map <- mapping[[id]]; sum(prepared$data$criterion_id == map$criterion_id)
  }, integer(1)), plan$estimands$estimand_id)
  criterion_manifest <- tibble::as_tibble(vctrs::vec_rbind(!!!lapply(specs, function(x) tibble::tibble(
    criterion_id = x$criterion_id, unit = x$unit, scale = pair_scale_contract_key(x$scale),
    expected_direction = x$expected_direction, timing = x$timing, source = x$source,
    independence_status = x$independence_status, target_relation = x$target_relation,
    version = x$version
  ))))
  diagnostics <- list(
    criterion_manifest = criterion_manifest,
    overlap = tibble::tibble(estimand_id = names(available), available_units = as.integer(available), required_units = as.integer(required)),
    assumptions = pair_assumption_table(list(
      c("criterion_unit", "met", prepared$unit, "Criterion and target aggregation were matched explicitly.", NA_character_),
      c("criterion_independence", "not_checkable", "Declared in criterion provenance.", "Association does not establish validity or gold-standard status.", NA_character_),
      c("paired_difference", if (contrast) "met" else "not_applicable", "Same bootstrap draw", "Target-comparator association differences are dependent contrasts.", NA_character_)
    ))
  )
  pair_run_common_engine(
    design, plan, prepared$data, estimator,
    counts = list(n_units = available, n_pairs = available), diagnostics = diagnostics,
    missingness = pair_m4_missingness(plan, required, available, required - available),
    evidence_claim = list(
      supported = "Declared relations-to-other-variables associations and, when requested, paired source-association contrasts.",
      unsupported = c("criterion validity declaration", "gold-standard declaration", "overall audit verdict"),
      interpretation_limits = "Associations depend on the declared criterion provenance, timing, construct rationale, aggregation, overlap, and observed range."
    ),
    call = match.call(), analysis_class = "pair_relations"
  )
}
