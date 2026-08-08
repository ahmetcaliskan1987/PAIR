pair_stability_source_frame <- function(design, target) {
  ratings <- pair_selector_ratings(design, target, "target")
  ratings <- ratings[ratings$rating_status == "scored", , drop = FALSE]
  configs <- design$pair_data$scoring_configs
  config_index <- match(ratings$scoring_config_id, configs$scoring_config_id)
  out <- ratings
  for (field in setdiff(names(configs), "scoring_config_id")) {
    destination <- if (field %in% names(out)) paste0("config_", field) else field
    out[[destination]] <- configs[[field]][config_index]
  }
  responses <- pair_design_unit_frame(design)
  response_index <- match(out$response_id, responses$response_id)
  for (field in setdiff(names(responses), names(out))) out[[field]] <- responses[[field]][response_index]
  tibble::as_tibble(out)
}

pair_validate_stability_facets <- function(design, data, mode, vary, hold_constant) {
  if (!is.character(vary) || !length(vary) || anyNA(vary) || any(!nzchar(vary))) {
    pair_contract_error("{.arg vary} must contain one or more explicit facet names.", "vary")
  }
  vary <- pair_ordered_names(unique(vary))
  if (!all(vary %in% names(data))) {
    pair_contract_error("A varied facet is absent from selected score provenance.", "vary")
  }
  if (any(vapply(vary, function(field) length(unique(data[[field]][!is.na(data[[field]])])) < 2L, logical(1)))) {
    pair_abort(
      "analysis_contract_violation",
      "Every varied facet must have at least two observed levels in the selected scores."
    )
  }
  if (mode == "repeatability") {
    declared <- design$context$facets
    replicate_names <- vapply(
      declared[vapply(declared, function(x) x$role == "replicate", logical(1))],
      `[[`, character(1), "name"
    )
    implicit <- c("run_id", "batch_id", "time_id")
    if (!all(vary %in% c(implicit, replicate_names))) {
      pair_abort(
        "analysis_contract_violation",
        "Repeatability may vary only an explicit replicate facet or canonical run/batch/time replicate identifier."
      )
    }
  }
  if (is.null(hold_constant)) {
    candidates <- intersect(
      c("source", "rater_id", "model_id", "model_version", "prompt_id", "prompt_version",
        "rubric_id", "rubric_version", "temperature", "top_p", "interface"),
      names(data)
    )
    candidates <- setdiff(candidates, vary)
    changing <- candidates[vapply(candidates, function(field) {
      length(unique(data[[field]][!is.na(data[[field]])])) > 1L
    }, logical(1))]
    if (length(changing)) {
      pair_contract_error(
        "{.arg hold_constant} is required because non-varied scoring facets also change.",
        "hold_constant"
      )
    }
    return(list(data = data, vary = vary, hold = list(), hold_fields = candidates))
  }
  if (is.character(hold_constant) && is.null(names(hold_constant))) {
    fields <- pair_ordered_names(unique(hold_constant))
    if (!all(fields %in% names(data))) {
      pair_contract_error("A held-constant facet is absent from selected score provenance.", "hold_constant")
    }
    changing <- fields[vapply(fields, function(field) {
      length(unique(data[[field]][!is.na(data[[field]])])) > 1L
    }, logical(1))]
    if (length(changing)) {
      pair_abort(
        "analysis_contract_violation",
        "A facet declared held constant has multiple observed levels."
      )
    }
    return(list(data = data, vary = vary, hold = stats::setNames(lapply(fields, function(x) unique(data[[x]])), fields), hold_fields = fields))
  }
  if (!is.list(hold_constant) || is.null(names(hold_constant)) || any(!nzchar(names(hold_constant)))) {
    pair_contract_error("{.arg hold_constant} must be NULL, facet names, or a named list of fixed values.", "hold_constant")
  }
  if (!all(names(hold_constant) %in% names(data))) {
    pair_contract_error("A held-constant facet is absent from selected score provenance.", "hold_constant")
  }
  keep <- rep(TRUE, nrow(data))
  for (field in names(hold_constant)) {
    requested <- as.character(hold_constant[[field]])
    if (!length(requested) || anyNA(requested)) {
      pair_contract_error("Held-constant facet values must be explicit.", "hold_constant")
    }
    keep <- keep & as.character(data[[field]]) %in% requested
  }
  filtered <- data[keep, , drop = FALSE]
  if (!nrow(filtered)) pair_contract_error("Held-constant filters select no scored observations.", "hold_constant")
  list(data = filtered, vary = vary, hold = hold_constant, hold_fields = names(hold_constant))
}

pair_stability_condition <- function(data, vary) {
  values <- lapply(data[vary], function(x) ifelse(is.na(x), "<missing>", as.character(x)))
  do.call(paste, c(Map(function(name, value) paste0(name, "=", value), vary, values), sep = " | "))
}

pair_stability_wide <- function(design, target, mode, vary, hold_constant, unit, aggregation) {
  raw <- pair_stability_source_frame(design, target)
  contract <- pair_validate_stability_facets(design, raw, mode, vary, hold_constant)
  raw <- contract$data
  if (any(vapply(contract$vary, function(field) {
    length(unique(raw[[field]][!is.na(raw[[field]])])) < 2L
  }, logical(1)))) {
    pair_abort(
      "analysis_contract_violation",
      "Held-constant filtering left fewer than two levels for a varied facet."
    )
  }
  raw$.condition <- pair_stability_condition(raw, contract$vary)
  key <- if (unit == "response") "response_id" else "person_id"
  groups <- split(seq_len(nrow(raw)), paste(raw[[key]], raw$.condition, sep = "\r"))
  collapsed <- vctrs::vec_rbind(!!!lapply(groups, function(index) tibble::tibble(
    unit_id = raw[[key]][index[[1L]]],
    condition = raw$.condition[index[[1L]]],
    score = pair_aggregate_vector(raw$score[index], aggregation, design$scale, raw$rating_id[index])
  )))
  conditions <- pair_ordered_names(unique(collapsed$condition))
  units <- pair_ordered_names(unique(collapsed$unit_id))
  wide <- tibble::tibble(unit_id = units)
  score_columns <- character()
  for (i in seq_along(conditions)) {
    column <- paste0("condition_", i)
    score_columns[[conditions[[i]]]] <- column
    rows <- collapsed[collapsed$condition == conditions[[i]], , drop = FALSE]
    values <- rows$score[match(units, rows$unit_id)]
    if (design$scale$type %in% c("binary", "ordinal") &&
        !(aggregation$method %in% c("mean", "sum"))) {
      values <- factor(as.character(values), levels = design$scale$categories,
        ordered = design$scale$type == "ordinal")
    } else values <- as.double(values)
    wide[[column]] <- values
  }
  lookup <- pair_unit_lookup(design, unit)
  lookup_key <- if (unit == "response") "response_id" else "person_id"
  names(lookup)[names(lookup) == lookup_key] <- "unit_id"
  wide <- merge(wide, lookup, by = "unit_id", all.x = TRUE, sort = FALSE)
  if (unit == "response") wide$response_id <- wide$unit_id
  if (unit == "person") wide$person_id <- wide$unit_id
  list(
    data = tibble::as_tibble(wide), conditions = conditions,
    score_columns = score_columns, vary = contract$vary,
    hold = contract$hold, raw = raw
  )
}

pair_stability_pairs <- function(conditions, comparison, reference_level, vary) {
  if (comparison == "pairwise") {
    if (!is.null(reference_level)) {
      pair_contract_error("{.arg reference_level} applies only to reference comparisons.", "reference_level")
    }
    index <- utils::combn(seq_along(conditions), 2L)
  } else {
    if (!pair_is_scalar_character(reference_level)) {
      pair_contract_error("Reference comparison requires one explicit {.arg reference_level}.", "reference_level")
    }
    reference <- match(reference_level, conditions)
    if (is.na(reference) && length(vary) == 1L) {
      reference <- match(paste0(vary, "=", reference_level), conditions)
    }
    if (is.na(reference)) pair_contract_error("Reference level is absent from observed varied conditions.", "reference_level")
    others <- setdiff(seq_along(conditions), reference)
    index <- rbind(reference, others)
  }
  tibble::tibble(
    pair_id = apply(index, 2L, function(x) paste0("condition_pair_", x[[1L]], "_", x[[2L]])),
    condition_a = conditions[index[1L, ]],
    condition_b = conditions[index[2L, ]],
    column_a = paste0("condition_", index[1L, ]),
    column_b = paste0("condition_", index[2L, ]),
    pair_label = paste(conditions[index[1L, ]], conditions[index[2L, ]], sep = " :: ")
  )
}

pair_stability_specs <- function(metrics, scale, pairs) {
  pair_metrics <- setdiff(metrics, c(
    "repeatability_coefficient", "within_response_range", "within_response_sd",
    "within_response_mad", "transition_information"
  ))
  all_parts <- list()
  mapping <- list()
  for (i in seq_len(nrow(pairs))) {
    parts <- pair_scalar_specs(pair_metrics, scale, prefix = paste0(pairs$pair_id[[i]], "__"))
    for (part in parts) {
      all_parts[[length(all_parts) + 1L]] <- part
      mapping[[part$estimand$estimand_id[[1L]]]] <- list(
        pair_id = pairs$pair_id[[i]], column_a = pairs$column_a[[i]],
        column_b = pairs$column_b[[i]], pair_label = pairs$pair_label[[i]]
      )
    }
  }
  if ("repeatability_coefficient" %in% metrics) {
    rc <- pair_scalar_specs("repeatability_coefficient", scale)
    all_parts <- c(all_parts, rc)
    mapping[["repeatability_coefficient"]] <- list(pair_id = "all_repeats")
  }
  list(specs = pair_bind_spec_parts(all_parts), mapping = mapping)
}

pair_stability_estimator <- function(estimands, mapping, score_columns, scale) {
  force(estimands); force(mapping); force(score_columns); force(scale)
  function(data, draw_id) {
    values <- stats::setNames(rep(NA_real_, nrow(estimands)), estimands$estimand_id)
    failures <- character()
    for (i in seq_len(nrow(estimands))) {
      id <- estimands$estimand_id[[i]]
      metric <- estimands$metric[[i]]
      map <- mapping[[id]]
      if (metric == "repeatability_coefficient") {
        matrix <- do.call(cbind, lapply(score_columns, function(column) {
          if (scale$type == "continuous") as.double(data[[column]]) else pair_score_numeric(data[[column]], scale)
        }))
        means <- rowMeans(matrix, na.rm = TRUE)
        n_i <- rowSums(!is.na(matrix))
        residual <- sweep(matrix, 1L, means, "-")
        denominator <- sum(pmax(n_i - 1L, 0L))
        sw2 <- if (denominator > 0L) sum(residual^2, na.rm = TRUE) / denominator else NA_real_
        value <- if (is.finite(sw2) && sw2 > 0) stats::qnorm(.975) * sqrt(2) * sqrt(sw2) else NA_real_
        n <- sum(n_i >= 2L)
      } else {
        a <- data[[map$column_a]]; b <- data[[map$column_b]]
        n <- sum(stats::complete.cases(a, b))
        if (metric == "response_switch_rate") {
          value <- if (n) mean(as.character(a[!is.na(a) & !is.na(b)]) != as.character(b[!is.na(a) & !is.na(b)])) else NA_real_
        } else if (metric == "facet_pair_coverage") {
          value <- if (nrow(data)) n / nrow(data) else NA_real_
        } else {
          value <- pair_estimate_pair_metric(metric, a, b, scale, id)
        }
      }
      values[[id]] <- value
      failure <- pair_metric_failure(value, metric, n)
      if (!is.null(failure)) failures[[id]] <- failure
    }
    pair_estimator_output(values, failures)
  }
}

pair_stability_diagnostics <- function(data, pairs, score_columns, scale) {
  coverage <- vctrs::vec_rbind(!!!lapply(seq_len(nrow(pairs)), function(i) {
    complete <- stats::complete.cases(data[, c(pairs$column_a[[i]], pairs$column_b[[i]]), drop = FALSE])
    tibble::tibble(
      pair_id = pairs$pair_id[[i]], pair_label = pairs$pair_label[[i]],
      n_eligible = as.integer(nrow(data)), n_complete = as.integer(sum(complete)),
      coverage = if (nrow(data)) mean(complete) else 0
    )
  }))
  transitions <- if (scale$type %in% c("binary", "ordinal")) {
    vctrs::vec_rbind(!!!lapply(seq_len(nrow(pairs)), function(i) {
      tmp <- tibble::tibble(
        unit_id = data$unit_id,
        target = data[[pairs$column_b[[i]]]], comparator = data[[pairs$column_a[[i]]]]
      )
      table <- pair_pair_diagnostics(tmp, scale)$transition
      table$pair_id <- pairs$pair_id[[i]]
      table[, c("pair_id", setdiff(names(table), "pair_id"))]
    }))
  } else tibble::tibble()
  dispersion <- tibble::tibble()
  if (pair_scale_contract_key(scale) %in% c("ordinal_equal", "continuous")) {
    matrix <- do.call(cbind, lapply(score_columns, function(column) {
      if (scale$type == "continuous") as.double(data[[column]]) else pair_score_numeric(data[[column]], scale)
    }))
    dispersion <- vctrs::vec_rbind(!!!lapply(seq_len(nrow(data)), function(i) {
      x <- matrix[i, is.finite(matrix[i, ]) & !is.na(matrix[i, ])]
      tibble::tibble(
        unit_id = data$unit_id[[i]], n_repeats = as.integer(length(x)),
        within_response_range = if (length(x)) diff(range(x)) else NA_real_,
        within_response_sd = if (length(x) >= 2L) stats::sd(x) else NA_real_,
        within_response_mad = if (length(x)) stats::median(abs(x - stats::median(x))) else NA_real_
      )
    }))
  }
  list(facet_pair_coverage = coverage, transition_information = transitions,
    within_response_dispersion = dispersion)
}

#' Evaluate observed repeatability or reproducibility across named conditions
#'
#' @param design A validated [audit_design()] result.
#' @param target Explicit configuration identifier(s) or [pair_selector()] spec.
#' @param mode Explicit `"repeatability"` or `"reproducibility"` claim.
#' @param vary One or more named observed facets.
#' @param hold_constant NULL, facet names, or a named list of fixed facet values.
#' @param comparison Pairwise or reference-level comparisons.
#' @param reference_level Explicit reference condition for reference comparisons.
#' @param metrics `"auto"` and/or registered explicit stability metrics.
#' @param unit Analysis unit.
#' @param aggregation Optional computable aggregation rule.
#' @param pooling No pooling, or a context-predeclared weighted pool.
#' @param inference A [pair_inference()] specification.
#'
#' @return A `pair_stability` / `pair_result` object.
#' @examples
#' # A synthetic repeatability workflow is documented in the package vignettes.
#' vignette("getting-started", package = "PAIR")
#' @export
score_stability <- function(
  design,
  target,
  mode,
  vary,
  hold_constant = NULL,
  comparison = c("pairwise", "reference"),
  reference_level = NULL,
  metrics = "auto",
  unit = c("response", "person"),
  aggregation = NULL,
  pooling = c("none", "predeclared"),
  inference = pair_inference()
) {
  pair_assert_evidence_design(design, "stability")
  mode <- pair_match_arg(mode, c("repeatability", "reproducibility"), "mode")
  comparison <- pair_match_arg(comparison, c("pairwise", "reference"), "comparison")
  unit <- pair_match_arg(unit, c("response", "person"), "unit")
  pooling <- pair_match_arg(pooling, c("none", "predeclared"), "pooling")
  aggregation <- pair_resolve_evidence_aggregation(design, unit, aggregation)
  selection <- pair_normalize_metric_selection(metrics, "stability", design$scale, mode)
  wide <- pair_stability_wide(
    design, target, mode, vary, hold_constant, unit, aggregation
  )
  pairs <- pair_stability_pairs(
    wide$conditions, comparison, reference_level, wide$vary
  )
  built <- pair_stability_specs(selection$metrics, design$scale, pairs)
  specs <- built$specs
  contrasts <- list()
  if (pooling == "predeclared") {
    pool <- design$context$metadata$stability_pooling
    if (!is.list(pool) || !is.numeric(pool$weights) || is.null(names(pool$weights)) ||
        !all(names(pool$weights) %in% pairs$pair_label) || sum(pool$weights) <= 0) {
      pair_contract_error(
        "Predeclared pooling requires context metadata `stability_pooling$weights` named by observed condition-pair labels.",
        "pooling"
      )
    }
    weights <- pool$weights / sum(pool$weights)
    base_ids <- names(built$mapping)[vapply(built$mapping, function(x) x$pair_id != "all_repeats", logical(1))]
    base_name <- sub("^condition_pair_[0-9]+_[0-9]+__", "", base_ids)
    for (name in unique(base_name)) {
      ids <- base_ids[base_name == name]
      labels <- vapply(built$mapping[ids], `[[`, character(1), "pair_label")
      keep <- labels %in% names(weights)
      if (!any(keep)) next
      metric <- specs$estimands$metric[match(ids[keep][[1L]], specs$estimands$estimand_id)]
      id <- paste0("predeclared_pool__", name)
      method_id <- specs$estimands$method_id[match(ids[keep][[1L]], specs$estimands$estimand_id)]
      specs$estimands <- vctrs::vec_rbind(specs$estimands, tibble::tibble(
        estimand_id = id, metric = metric, method_id = method_id,
        primary = FALSE, required = FALSE, stratum = "predeclared_pool"
      ))
      contrasts[[id]] <- stats::setNames(weights[labels[keep]], ids[keep])
    }
  }
  estimator_ids <- setdiff(specs$estimands$estimand_id, names(contrasts))
  estimator_estimands <- specs$estimands[specs$estimands$estimand_id %in% estimator_ids, , drop = FALSE]
  estimator <- pair_stability_estimator(
    estimator_estimands, built$mapping, wide$score_columns, design$scale
  )
  plan <- pair_build_analysis_plan(
    design = design,
    question = paste("What observed", mode, "is present across the explicitly named conditions?"),
    module = "stability",
    target = target,
    comparator = NULL,
    scope = paste(comparison, "condition comparisons"),
    unit = unit,
    estimands = specs$estimands,
    methods = specs$methods,
    metric_selection = selection,
    aggregation = aggregation,
    inference = inference,
    conditions = wide$conditions,
    contrasts = contrasts
  )
  counts <- stats::setNames(rep(as.integer(nrow(wide$data)), nrow(plan$estimands)), plan$estimands$estimand_id)
  pair_counts <- counts
  for (id in names(built$mapping)) {
    map <- built$mapping[[id]]
    if (map$pair_id == "all_repeats") {
      n <- sum(rowSums(!is.na(wide$data[unname(wide$score_columns)])) >= 2L)
    } else {
      n <- sum(stats::complete.cases(wide$data[, c(map$column_a, map$column_b), drop = FALSE]))
    }
    counts[[id]] <- as.integer(n)
    pair_counts[[id]] <- as.integer(n)
  }
  diagnostics <- pair_stability_diagnostics(
    wide$data, pairs, wide$score_columns, design$scale
  )
  diagnostics$facet_contract <- tibble::tibble(
    mode = mode,
    vary = paste(wide$vary, collapse = ", "),
    hold_constant = paste(names(wide$hold), collapse = ", "),
    comparison = comparison,
    reference_level = if (is.null(reference_level)) NA_character_ else reference_level,
    pooling = pooling
  )
  diagnostics$assumptions <- pair_assumption_table(list(
    c("named_conditions", "met", paste(wide$conditions, collapse = "; "),
      "Evidence applies to these observed condition levels.", NA_character_),
    c("facet_claim", "met", paste("vary:", paste(wide$vary, collapse = ", ")),
      "Repeatability and reproducibility labels follow the explicit facet contract.", NA_character_),
    c("random_facet_generalization", "not_applicable", "No variance-component model fitted.",
      "Random-facet decomposition remains outside score_stability().", NA_character_)
  ))
  required <- nrow(wide$data)
  available <- max(unlist(counts), na.rm = TRUE)
  missingness <- pair_missingness_for_plan(
    plan, required, available, max(0L, required - available)
  )
  pair_run_common_engine(
    design = design,
    plan = plan,
    prepared = wide$data,
    estimator = estimator,
    counts = list(n_units = counts, n_pairs = pair_counts),
    diagnostics = diagnostics,
    missingness = missingness,
    evidence_claim = list(
      supported = paste("Observed", mode, "evidence across explicitly named condition levels."),
      unsupported = c("random-facet generalizability", "variance components", "ICC", "overall stability score"),
      interpretation_limits = paste(
        "Results describe observed named-condition repeatability/reproducibility only;",
        "they do not estimate a random-facet universe or a generic reliability coefficient."
      )
    ),
    call = match.call(),
    analysis_class = "pair_stability"
  )
}
