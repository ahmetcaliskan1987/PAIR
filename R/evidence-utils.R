pair_assert_evidence_design <- function(design, module) {
  if (!inherits(design, "pair_design")) {
    pair_contract_error("Evidence functions require a validated {.cls pair_design}.", "design")
  }
  row <- design$eligible_modules[design$eligible_modules$module == module, , drop = FALSE]
  if (nrow(row) != 1L) {
    pair_contract_error("The requested evidence module is absent from the design registry.", "design")
  }
  invisible(row)
}

pair_resolve_evidence_aggregation <- function(design, unit, aggregation) {
  unit <- pair_match_arg(unit, c("response", "person"), "unit")
  if (is.null(aggregation) && unit == "person") aggregation <- design$context$aggregation
  if (is.null(aggregation)) aggregation <- pair_aggregation(unit = unit, method = "none")
  if (!inherits(aggregation, "pair_aggregation_spec")) {
    pair_contract_error("{.arg aggregation} must be created by {.fn pair_aggregation}.", "aggregation")
  }
  if (!identical(aggregation$unit, unit)) {
    pair_contract_error("Aggregation unit must match the requested evidence unit.", "aggregation")
  }
  if (unit == "person" && aggregation$method == "none") {
    pair_contract_error("Person-level evidence requires an explicit computable aggregation rule.", "aggregation")
  }
  aggregation
}

pair_score_numeric <- function(score, scale) {
  if (scale$type == "continuous") return(as.double(score))
  if (scale$type == "ordinal" && isTRUE(scale$equal_spacing)) {
    return(as.double(match(as.character(score), scale$categories)))
  }
  pair_abort(
    "scale_metric_mismatch",
    "Numeric-distance conversion requires a continuous or equal-spacing ordinal scale.",
    scale_type = scale$type,
    equal_spacing = scale$equal_spacing
  )
}

pair_score_category <- function(score, scale) {
  if (!scale$type %in% c("binary", "ordinal")) {
    pair_abort("scale_metric_mismatch", "Categorical conversion requires a binary or ordinal scale.")
  }
  factor(as.character(score), levels = scale$categories, ordered = scale$type == "ordinal")
}

pair_aggregate_vector <- function(values, aggregation, scale, ids = NULL) {
  values <- values[!is.na(values)]
  if (!length(values)) return(NA)
  if (aggregation$method == "none") {
    if (length(values) != 1L) {
      pair_abort(
        "analysis_contract_violation",
        "A selector resolved to multiple scores per analysis unit without an aggregation rule."
      )
    }
    return(values[[1L]])
  }
  if (aggregation$method %in% c("mean", "sum")) {
    if (scale$type == "ordinal" && !isTRUE(scale$equal_spacing)) {
      pair_abort(
        "scale_metric_mismatch",
        "Arithmetic aggregation is unavailable for ordinal scales without equal spacing."
      )
    }
    if (scale$type == "binary") {
      pair_abort("scale_metric_mismatch", "Binary scores require majority rather than arithmetic aggregation.")
    }
    numeric <- if (scale$type == "continuous") as.double(values) else
      as.double(match(as.character(values), scale$categories))
    weights <- aggregation$weights
    if (!is.null(weights)) {
      if (length(weights) != length(numeric)) {
        pair_contract_error("Aggregation weights must align with every score in each unit.", "aggregation")
      }
      numeric <- numeric * weights
      value <- if (aggregation$method == "mean") sum(numeric) / sum(weights) else sum(numeric)
    } else {
      value <- if (aggregation$method == "mean") mean(numeric) else sum(numeric)
    }
    return(value)
  }
  labels <- as.character(values)
  counts <- table(factor(labels, levels = scale$categories))
  winners <- which(counts == max(counts))
  if (length(winners) != 1L) return(NA_character_)
  scale$categories[[winners]]
}

pair_selector_ratings <- function(design, selector, name) {
  resolved <- pair_resolve_selector_for_plan(selector, design, name)
  ratings <- design$pair_data$ratings
  keep <- ratings$scoring_config_id %in% resolved$scoring_config_id
  if (!is.null(resolved$run_id)) keep <- keep & ratings$run_id %in% resolved$run_id
  ratings[keep, , drop = FALSE]
}

pair_unit_lookup <- function(design, unit) {
  frame <- pair_design_unit_frame(design)
  if (unit == "response") return(frame)
  columns <- setdiff(names(frame), c("response_id", "item_id", "form_id", "task_id"))
  out <- frame[!duplicated(frame$person_id), columns, drop = FALSE]
  tibble::as_tibble(out)
}

pair_collapse_selector <- function(design, selector, unit, aggregation, name) {
  ratings <- pair_selector_ratings(design, selector, name)
  responses <- design$pair_data$responses
  x <- merge(ratings, responses, by = "response_id", all.x = TRUE, sort = FALSE)
  x <- x[x$rating_status == "scored", , drop = FALSE]
  key <- if (unit == "response") "response_id" else "person_id"
  keys <- pair_ordered_names(unique(x[[key]]))
  values <- lapply(keys, function(id) {
    rows <- x[[key]] == id
    pair_aggregate_vector(x$score[rows], aggregation, design$scale, x$rating_id[rows])
  })
  if (design$scale$type %in% c("binary", "ordinal") &&
      !(aggregation$method %in% c("mean", "sum"))) {
    values <- factor(
      unlist(values, use.names = FALSE), levels = design$scale$categories,
      ordered = design$scale$type == "ordinal"
    )
  } else {
    values <- as.double(unlist(values, use.names = FALSE))
  }
  tibble::tibble(unit_id = keys, score = values)
}

pair_prepare_two_sources <- function(design, target, comparator, unit, aggregation) {
  target_resolved <- pair_resolve_selector_for_plan(target, design, "target")
  comparator_resolved <- pair_resolve_selector_for_plan(comparator, design, "comparator")
  if (length(intersect(target_resolved$scoring_config_id, comparator_resolved$scoring_config_id))) {
    pair_abort(
      "analysis_contract_violation",
      "Target and comparator selectors must resolve to disjoint scoring configurations."
    )
  }
  target_scores <- pair_collapse_selector(design, target, unit, aggregation, "target")
  comparator_scores <- pair_collapse_selector(design, comparator, unit, aggregation, "comparator")
  names(target_scores)[[2L]] <- "target"
  names(comparator_scores)[[2L]] <- "comparator"
  matched <- merge(target_scores, comparator_scores, by = "unit_id", all = FALSE, sort = FALSE)
  matched <- matched[stats::complete.cases(matched[, c("target", "comparator"), drop = FALSE]), , drop = FALSE]
  lookup <- pair_unit_lookup(design, unit)
  lookup_key <- if (unit == "response") "response_id" else "person_id"
  names(lookup)[names(lookup) == lookup_key] <- "unit_id"
  matched <- merge(matched, lookup, by = "unit_id", all.x = TRUE, sort = FALSE)
  if (unit == "response") matched$response_id <- matched$unit_id
  if (unit == "person") matched$person_id <- matched$unit_id
  matched <- tibble::as_tibble(matched)
  required <- length(union(target_scores$unit_id, comparator_scores$unit_id))
  list(
    data = matched,
    required = as.integer(required),
    available = as.integer(nrow(matched)),
    excluded = as.integer(max(0L, required - nrow(matched))),
    target = target_resolved,
    comparator = comparator_resolved
  )
}

pair_metric_method_text <- function(metric) {
  definitions <- list(
    exact_agreement = c("Proportion of matched target and comparator scores that are identical.", "mean(target == comparator)"),
    confusion_2x2 = c("Joint binary target-by-comparator cell probability.", "n_cell / n_matched"),
    cohen_kappa = c("Cohen's chance-corrected unweighted agreement.", "(p_o - p_e) / (1 - p_e)"),
    adjacent_agreement = c("Proportion identical or one canonical ordinal category apart.", "mean(abs(index_target-index_comparator) <= 1)"),
    linear_weighted_kappa = c("Cohen kappa with locked linear ordinal weights.", "w_ij = 1 - abs(i-j)/(q-1)"),
    quadratic_weighted_kappa = c("Cohen kappa with locked quadratic ordinal weights.", "w_ij = 1 - (i-j)^2/(q-1)^2"),
    transition_matrix = c("Joint target-by-comparator ordinal transition probability.", "n_cell / n_matched"),
    mean_paired_difference = c("Arithmetic mean of paired target minus comparator scores.", "mean(target-comparator)"),
    mean_signed_difference = c("Arithmetic mean of target minus comparator scores.", "mean(target-comparator)"),
    median_signed_difference = c("Median of target minus comparator scores.", "median(target-comparator)"),
    mae = c("Mean absolute paired score difference.", "mean(abs(target-comparator))"),
    rmse = c("Root mean squared paired score difference.", "sqrt(mean((target-comparator)^2))"),
    lin_ccc = c("Lin concordance correlation coefficient for paired scores.", "2*cov(x,y)/(var(x)+var(y)+(mean(x)-mean(y))^2)"),
    bland_altman_mean_difference = c("Bland-Altman mean paired difference.", "mean(target-comparator)"),
    bland_altman_limits_of_agreement = c("Bland-Altman approximate 95% lower or upper limit of agreement.", "mean(d) +/- qnorm(.975)*sd(d)"),
    higher_proportion = c("Proportion with target above comparator on the declared ordering.", "mean(target_index > comparator_index)"),
    equal_proportion = c("Proportion with target equal to comparator.", "mean(target_index == comparator_index)"),
    lower_proportion = c("Proportion with target below comparator on the declared ordering.", "mean(target_index < comparator_index)"),
    transition_probabilities = c("Joint target-by-comparator transition probability.", "n_cell / n_matched"),
    conditional_transition_pattern = c("Target-category probability conditional on comparator category.", "n_cell / n_comparator_category"),
    extreme_category_inward_movement = c("Proportion moving inward among observations beginning at an ordinal extreme.", "n_extreme_to_inner / n_extreme_comparator"),
    calibration_intercept = c("OLS target-on-comparator calibration intercept.", "mean(target)-slope*mean(comparator)"),
    calibration_slope = c("OLS target-on-comparator calibration slope.", "cov(target,comparator)/var(comparator)"),
    spread_compression_pattern = c("Ratio of target to comparator sample standard deviation.", "sd(target)/sd(comparator)"),
    bland_altman_trend = c("OLS slope of paired difference on pair mean.", "cov(d,m)/var(m)"),
    category_step_distance = c("Mean absolute distance between canonical ordered-category indices.", "mean(abs(index_target-index_comparator))"),
    standardized_mean_difference = c("Raw paired mean difference divided by the explicitly selected descriptive SD.", "mean(d)/selected_sd"),
    response_switch_rate = c("Proportion of eligible responses whose scores differ across the named condition pair.", "mean(score_a != score_b)"),
    facet_pair_coverage = c("Observed response coverage for a named condition pair.", "n_complete_pair/n_eligible"),
    repeatability_coefficient = c("Approximate 95% absolute difference limit for exchangeable same-condition repeats.", "qnorm(.975)*sqrt(2)*sqrt(pooled_within_response_variance)"),
    gwet_ac1 = c("Gwet AC1 with locked unweighted binary mapping.", "irrCAC::gwet.ac1.raw(weights='unweighted')"),
    gwet_ac2_linear = c("Gwet AC2 with locked linear ordinal weights.", "irrCAC::gwet.ac1.raw(weights='linear')"),
    gwet_ac2_quadratic = c("Gwet AC2 with locked quadratic ordinal weights.", "irrCAC::gwet.ac1.raw(weights='quadratic')"),
    icc = c("Intraclass correlation identified by the supplied pair_icc specification.", "locked irr::icc support-matrix mapping")
  )
  value <- definitions[[metric]]
  if (is.null(value)) c(paste("Registered", metric, "estimand."), "See method registry parameters.") else value
}

pair_method_for_metric <- function(metric, scale, suffix = NULL, icc = NULL, standardize = "none") {
  validation <- pair_validation_for_metric(metric)
  text <- pair_metric_method_text(metric)
  backend_id <- "pair_native"
  backend_version <- as.character(utils::packageVersion("PAIR"))
  backend_parameters <- list()
  weights <- list()
  method_id <- paste0("pair_", metric, "_v1")
  if (grepl("^gwet_ac", metric)) {
    contract <- pair_ac_backend_contract(metric, scale)
    pair_require_backend(contract)
    backend_id <- contract$backend_id
    backend_version <- as.character(utils::packageVersion(contract$package))
    backend_parameters <- contract$parameters
    weights <- list(categories = scale$categories, mapping = contract$category_mapping)
    method_id <- contract$method_id
  } else if (identical(metric, "icc")) {
    contract <- pair_icc_backend_contract(icc)
    pair_require_backend(contract)
    backend_id <- contract$backend_id
    backend_version <- as.character(utils::packageVersion(contract$package))
    backend_parameters <- c(contract$parameters, list(
      icc_id = icc$icc_id, target = icc$target,
      expected_icc_name = contract$expected_icc_name,
      terminology_translation = contract$terminology_translation
    ))
    method_id <- contract$method_id
  } else if (metric %in% c("linear_weighted_kappa", "quadratic_weighted_kappa")) {
    weights <- list(categories = scale$categories, weight = sub("_weighted_kappa", "", metric))
  } else if (metric == "category_step_distance") {
    weights <- list(categories = scale$categories, values = seq_along(scale$categories))
  } else if (metric == "standardized_mean_difference") {
    method_id <- paste0("pair_standardized_mean_difference_", standardize, "_v1")
    backend_parameters <- list(denominator = standardize, raw_difference_primary = TRUE)
  }
  if (!is.null(suffix)) method_id <- paste(method_id, suffix, sep = "_")
  pair_method_record(
    method_id = method_id,
    metric_definition = text[[1L]],
    estimator_or_model = text[[2L]],
    missing_data_rule = "available matched scored units; no imputation",
    backend_id = backend_id,
    backend_version = backend_version,
    weights_or_categories = weights,
    backend_parameters = backend_parameters,
    inference_validation_id = validation$id,
    auto_inference_enabled = validation$enabled
  )
}

pair_selection_add_semantic_metric <- function(selection, metric, request, method_id, definition) {
  selection$metrics <- c(selection$metrics, metric)
  selection$request <- c(selection$request, request)
  selection$method_contracts <- vctrs::vec_rbind(
    selection$method_contracts,
    tibble::tibble(
      metric = metric,
      method_id = method_id,
      exact_definition = definition[[1L]],
      formula = definition[[2L]],
      output_contract = "Scalar estimate in the common pair_result schema.",
      registry_version = pair_contract_version("method_registry")
    )
  )
  identity <- selection[c(
    "request", "selection_mode", "module", "scale_key", "mode", "metrics",
    "method_contracts", "auto_dispatch"
  )]
  selection$selection_id <- paste0(
    "metrics_", pair_fingerprint_object("PAIR-metric-selection", identity)
  )
  selection
}

pair_kappa <- function(target, comparator, categories, weight = c("unweighted", "linear", "quadratic")) {
  weight <- match.arg(weight)
  ti <- match(as.character(target), categories)
  ci <- match(as.character(comparator), categories)
  ok <- !is.na(ti) & !is.na(ci)
  ti <- ti[ok]; ci <- ci[ok]
  q <- length(categories)
  if (!length(ti)) return(NA_real_)
  tab <- table(factor(ti, levels = seq_len(q)), factor(ci, levels = seq_len(q)))
  delta <- abs(outer(seq_len(q), seq_len(q), "-"))
  w <- switch(weight,
    unweighted = 1 * (delta == 0),
    linear = 1 - delta / (q - 1),
    quadratic = 1 - (delta / (q - 1))^2
  )
  po <- sum(w * tab) / sum(tab)
  expected <- outer(rowSums(tab), colSums(tab)) / sum(tab)^2
  pe <- sum(w * expected)
  if (!is.finite(pe) || abs(1 - pe) < sqrt(.Machine$double.eps)) return(NA_real_)
  (po - pe) / (1 - pe)
}

pair_lin_ccc <- function(target, comparator) {
  if (length(target) < 2L) return(NA_real_)
  denominator <- stats::var(target) + stats::var(comparator) +
    (mean(target) - mean(comparator))^2
  if (!is.finite(denominator) || denominator <= 0) return(NA_real_)
  2 * stats::cov(target, comparator) / denominator
}

pair_metric_failure <- function(value, metric, n) {
  if (is.finite(value) && !is.na(value)) return(NULL)
  if (n == 0L) return("no_matched_pairs")
  if (n == 1L && metric %in% c(
    "lin_ccc", "bland_altman_limits_of_agreement", "calibration_intercept",
    "calibration_slope", "spread_compression_pattern", "bland_altman_trend",
    "repeatability_coefficient", "icc"
  )) return("insufficient_units")
  if (n < 2L && metric %in% c(
    "cohen_kappa", "linear_weighted_kappa", "quadratic_weighted_kappa",
    "lin_ccc", "bland_altman_limits_of_agreement", "calibration_intercept",
    "calibration_slope", "spread_compression_pattern", "bland_altman_trend",
    "repeatability_coefficient", "icc"
  )) return("zero_variance")
  if (metric %in% c("cohen_kappa", "linear_weighted_kappa", "quadratic_weighted_kappa")) {
    return("empty_category")
  }
  "zero_variance"
}

pair_gwet_value <- function(target, comparator, metric, scale) {
  contract <- pair_ac_backend_contract(metric, scale)
  pair_require_backend(contract)
  encoded <- cbind(
    match(as.character(target), scale$categories),
    match(as.character(comparator), scale$categories)
  )
  value <- tryCatch(
    suppressWarnings(irrCAC::gwet.ac1.raw(
      encoded,
      weights = contract$parameters$weights,
      categ.labels = contract$parameters$categ.labels
    )),
    error = function(e) NULL
  )
  if (is.null(value) || is.null(value$est) || nrow(value$est) != 1L) return(NA_real_)
  if (!identical(as.character(value$est$coeff.name[[1L]]), contract$expected_coefficient_name) ||
      !identical(as.character(value$est$w.name[[1L]]), contract$expected_weight_name)) {
    pair_abort("backend_failure", "The irrCAC adapter returned an unexpected coefficient or weight label.")
  }
  as.double(value$est$coeff.val[[1L]])
}

pair_icc_value <- function(target, comparator, icc) {
  contract <- pair_icc_backend_contract(icc)
  pair_require_backend(contract)
  fit <- tryCatch(
    suppressWarnings(irr::icc(
      cbind(target, comparator),
      model = contract$parameters$model,
      type = contract$parameters$type,
      unit = contract$parameters$unit
    )),
    error = function(e) NULL
  )
  if (is.null(fit)) return(NA_real_)
  if (!is.character(fit$icc.name) || !grepl(contract$expected_icc_name, fit$icc.name)) {
    pair_abort("backend_failure", "The irr ICC adapter returned an unexpected ICC name.")
  }
  as.double(fit$value)
}

pair_metric_cell_specs <- function(metric, scale) {
  if (!metric %in% c(
    "confusion_2x2", "transition_matrix", "transition_probabilities",
    "conditional_transition_pattern"
  )) return(tibble::tibble())
  q <- scale$categories
  grid <- expand.grid(target = q, comparator = q, stringsAsFactors = FALSE)
  grid$estimand_id <- paste(metric, grid$target, grid$comparator, sep = "__")
  tibble::as_tibble(grid)
}

pair_scalar_specs <- function(metrics, scale, prefix = NULL, icc = NULL, standardize = "none") {
  rows <- list()
  add <- function(estimand_id, metric, suffix = NULL) {
    method <- pair_method_for_metric(
      metric, scale, suffix = suffix, icc = icc, standardize = standardize
    )
    rows[[length(rows) + 1L]] <<- list(
      estimand = tibble::tibble(
        estimand_id = paste0(prefix, estimand_id), metric = metric,
        method_id = method$method_id, primary = TRUE, required = TRUE,
        stratum = NA_character_
      ),
      method = method
    )
  }
  table_metrics <- c(
    "confusion_2x2", "transition_matrix", "transition_probabilities",
    "conditional_transition_pattern"
  )
  non_scalar <- c(
    table_metrics, "conditional_mean_difference", "within_response_range",
    "within_response_sd", "within_response_mad", "transition_information"
  )
  if (pair_scale_contract_key(scale) %in% c("binary", "ordinal_non_equal")) {
    non_scalar <- c(non_scalar, "spread_compression_pattern")
  }
  if (scale$type == "binary" || (scale$type == "ordinal" && length(scale$categories) < 3L)) {
    non_scalar <- c(non_scalar, "extreme_category_inward_movement")
  }
  scalar <- setdiff(metrics, non_scalar)
  for (metric in scalar) {
    if (metric == "bland_altman_limits_of_agreement") {
      add("bland_altman_loa_lower", metric, "lower")
      add("bland_altman_loa_upper", metric, "upper")
    } else {
      add(metric, metric)
    }
  }
  for (metric in intersect(metrics, table_metrics)) {
    cells <- pair_metric_cell_specs(metric, scale)
    for (i in seq_len(nrow(cells))) {
      add(cells$estimand_id[[i]], metric, paste(cells$target[[i]], cells$comparator[[i]], sep = "_"))
    }
  }
  rows
}

pair_bind_spec_parts <- function(parts) {
  estimands <- vctrs::vec_rbind(!!!lapply(parts, `[[`, "estimand"))
  methods <- vctrs::vec_rbind(!!!lapply(parts, `[[`, "method"))
  methods <- methods[!duplicated(methods$method_id), , drop = FALSE]
  list(estimands = estimands, methods = methods)
}

pair_prepare_strata <- function(data, fields, argument = "stratify_by") {
  if (is.null(fields)) return(list(data = data, levels = character()))
  if (!is.character(fields) || !length(fields) || anyNA(fields) || any(!nzchar(fields))) {
    pair_contract_error("Stratification fields must be explicit non-empty names.", argument)
  }
  fields <- pair_ordered_names(unique(fields))
  absent <- setdiff(fields, names(data))
  if (length(absent)) pair_contract_error("Stratification fields are absent from the analysis unit data.", argument)
  values <- lapply(data[fields], function(x) ifelse(is.na(x), "<missing>", as.character(x)))
  data$.stratum <- do.call(paste, c(Map(function(name, value) paste0(name, "=", value), fields, values), sep = " | "))
  list(data = data, levels = pair_ordered_names(unique(data$.stratum)), fields = fields)
}

pair_add_stratified_estimands <- function(specs, levels) {
  if (!length(levels)) return(specs)
  base <- specs$estimands
  rows <- lapply(levels, function(level) {
    out <- base
    key <- substr(pair_fingerprint_object("PAIR-stratum", level), 1L, 12L)
    out$estimand_id <- paste0("stratum_", key, "__", out$estimand_id)
    out$primary <- FALSE
    out$required <- FALSE
    out$stratum <- level
    out
  })
  specs$estimands <- vctrs::vec_rbind(base, !!!rows)
  specs
}

pair_estimate_pair_metric <- function(metric, target, comparator, scale, estimand_id, icc = NULL,
                                      standardize = "none") {
  categorical <- scale$type %in% c("binary", "ordinal")
  if (categorical) {
    ti <- match(as.character(target), scale$categories)
    ci <- match(as.character(comparator), scale$categories)
    ok <- !is.na(ti) & !is.na(ci)
    tcat <- as.character(target)[ok]; ccat <- as.character(comparator)[ok]
    ti <- ti[ok]; ci <- ci[ok]
  } else {
    tn <- as.double(target); cn <- as.double(comparator)
    ok <- is.finite(tn) & is.finite(cn)
    tn <- tn[ok]; cn <- cn[ok]
  }
  n <- sum(ok)
  if (metric %in% c("confusion_2x2", "transition_matrix", "transition_probabilities", "conditional_transition_pattern")) {
    pieces <- strsplit(estimand_id, "__", fixed = TRUE)[[1L]]
    target_level <- pieces[[length(pieces) - 1L]]
    comparator_level <- pieces[[length(pieces)]]
    numerator <- sum(tcat == target_level & ccat == comparator_level)
    denominator <- if (metric == "conditional_transition_pattern") sum(ccat == comparator_level) else n
    return(if (denominator) numerator / denominator else NA_real_)
  }
  if (metric == "exact_agreement") return(if (n) mean(tcat == ccat) else NA_real_)
  if (metric == "adjacent_agreement") return(if (n) mean(abs(ti - ci) <= 1L) else NA_real_)
  if (metric == "cohen_kappa") return(pair_kappa(tcat, ccat, scale$categories, "unweighted"))
  if (metric == "linear_weighted_kappa") return(pair_kappa(tcat, ccat, scale$categories, "linear"))
  if (metric == "quadratic_weighted_kappa") return(pair_kappa(tcat, ccat, scale$categories, "quadratic"))
  if (metric == "gwet_ac1" || grepl("^gwet_ac2", metric)) return(pair_gwet_value(tcat, ccat, metric, scale))
  if (metric %in% c("higher_proportion", "equal_proportion", "lower_proportion")) {
    relation <- switch(metric,
      higher_proportion = ti > ci,
      equal_proportion = ti == ci,
      lower_proportion = ti < ci
    )
    return(if (n) mean(relation) else NA_real_)
  }
  if (metric == "extreme_category_inward_movement") {
    if (length(scale$categories) < 3L) return(NA_real_)
    extreme <- ci %in% c(1L, length(scale$categories))
    return(if (sum(extreme)) mean(ti[extreme] > 1L & ti[extreme] < length(scale$categories)) else NA_real_)
  }
  if (metric == "category_step_distance") return(if (n) mean(abs(ti - ci)) else NA_real_)
  if (categorical) {
    tn <- as.double(ti); cn <- as.double(ci)
  }
  d <- tn - cn
  if (!length(d)) return(NA_real_)
  if (metric %in% c("mean_paired_difference", "mean_signed_difference", "bland_altman_mean_difference")) return(mean(d))
  if (metric == "median_signed_difference") return(stats::median(d))
  if (metric == "mae") return(mean(abs(d)))
  if (metric == "rmse") return(sqrt(mean(d^2)))
  if (metric == "lin_ccc") return(pair_lin_ccc(tn, cn))
  if (metric == "bland_altman_limits_of_agreement") {
    if (length(d) < 2L) return(NA_real_)
    bound <- stats::qnorm(.975) * stats::sd(d)
    if (grepl("loa_lower", estimand_id, fixed = TRUE)) mean(d) - bound else mean(d) + bound
  } else if (metric == "calibration_slope") {
    if (length(cn) < 2L || stats::var(cn) <= 0) NA_real_ else stats::cov(tn, cn) / stats::var(cn)
  } else if (metric == "calibration_intercept") {
    if (length(cn) < 2L || stats::var(cn) <= 0) NA_real_ else {
      slope <- stats::cov(tn, cn) / stats::var(cn)
      mean(tn) - slope * mean(cn)
    }
  } else if (metric == "spread_compression_pattern") {
    if (length(cn) < 2L || stats::sd(cn) <= 0) NA_real_ else stats::sd(tn) / stats::sd(cn)
  } else if (metric == "bland_altman_trend") {
    m <- (tn + cn) / 2
    if (length(m) < 2L || stats::var(m) <= 0) NA_real_ else stats::cov(d, m) / stats::var(m)
  } else if (metric == "standardized_mean_difference") {
    denominator <- if (standardize == "comparator_sd") stats::sd(cn) else
      sqrt((stats::var(tn) + stats::var(cn)) / 2)
    if (!is.finite(denominator) || denominator <= 0) NA_real_ else mean(d) / denominator
  } else if (metric == "icc") {
    pair_icc_value(tn, cn, icc)
  } else {
    NA_real_
  }
}

pair_make_pair_estimator <- function(estimands, scale, prefix = "", icc = NULL,
                                     standardize = "none", target_col = "target",
                                     comparator_col = "comparator") {
  force(estimands); force(scale); force(prefix); force(icc); force(standardize)
  force(target_col); force(comparator_col)
  function(data, draw_id) {
    values <- stats::setNames(rep(NA_real_, nrow(estimands)), estimands$estimand_id)
    failures <- character()
    for (i in seq_len(nrow(estimands))) {
      id <- estimands$estimand_id[[i]]
      metric <- estimands$metric[[i]]
      subset <- data
      if (!is.na(estimands$stratum[[i]])) {
        subset <- data[data$.stratum == estimands$stratum[[i]], , drop = FALSE]
      }
      local_id <- if (nzchar(prefix)) sub(paste0("^", prefix), "", id) else id
      value <- pair_estimate_pair_metric(
        metric, subset[[target_col]], subset[[comparator_col]], scale,
        local_id, icc = icc, standardize = standardize
      )
      values[[id]] <- value
      failure <- pair_metric_failure(value, metric, sum(stats::complete.cases(
        subset[, c(target_col, comparator_col), drop = FALSE]
      )))
      if (!is.null(failure)) failures[[id]] <- failure
    }
    pair_estimator_output(values, failures)
  }
}

pair_assumption_table <- function(rows) {
  if (!length(rows)) return(pair_result_schema()$table_prototypes$assumptions)
  vctrs::vec_rbind(!!!lapply(rows, function(x) tibble::tibble(
    assumption_id = x[[1L]], status = x[[2L]], evidence = x[[3L]],
    implication = x[[4L]], issue_code = x[[5L]]
  )))
}

pair_pair_diagnostics <- function(data, scale) {
  if (!nrow(data)) return(list())
  if (scale$type %in% c("binary", "ordinal")) {
    tab <- table(
      factor(as.character(data$target), levels = scale$categories),
      factor(as.character(data$comparator), levels = scale$categories)
    )
    transition <- tibble::as_tibble(as.data.frame(tab, stringsAsFactors = FALSE))
    names(transition) <- c("target", "comparator", "n")
    transition$joint_probability <- transition$n / sum(transition$n)
    denominator <- stats::ave(transition$n, transition$comparator, FUN = sum)
    transition$conditional_on_comparator <- ifelse(denominator > 0, transition$n / denominator, NA_real_)
    return(list(transition = transition))
  }
  target <- as.double(data$target); comparator <- as.double(data$comparator)
  d <- target - comparator
  list(bland_altman = tibble::tibble(
    unit_id = data$unit_id,
    pair_mean = (target + comparator) / 2,
    difference = d
  ))
}

pair_missingness_for_plan <- function(plan, required, available, excluded) {
  vctrs::vec_rbind(!!!lapply(plan$estimands$estimand_id, function(id) tibble::tibble(
    estimand_id = id,
    required_units = as.integer(required),
    available_units = as.integer(available),
    excluded_units = as.integer(excluded),
    coverage = if (required > 0L) available / required else 0,
    missing_policy = plan$aggregation$missing,
    exclusion_reasons = list(if (excluded > 0L) "unmatched_or_unscored" else character())
  )))
}
