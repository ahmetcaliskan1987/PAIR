pair_normalize_difference_diagnostics <- function(diagnostics, scale) {
  contract <- pair_differences_diagnostic_contract(scale)
  if (!is.character(diagnostics) || !length(diagnostics) || anyNA(diagnostics)) {
    pair_contract_error("{.arg diagnostics} must be `auto`, `none`, or registered diagnostic identifiers.", "diagnostics")
  }
  if (identical(diagnostics, "auto")) return(contract$auto)
  if (identical(diagnostics, "none")) return(character())
  diagnostics <- pair_ordered_names(unique(diagnostics))
  if ("category_step_distance" %in% diagnostics) {
    pair_contract_error("category_step_distance is a metric, not a diagnostic.", "diagnostics")
  }
  if (!all(diagnostics %in% contract$auto)) {
    pair_contract_error("Unknown or scale-ineligible difference diagnostic.", "diagnostics")
  }
  diagnostics
}

pair_difference_diagnostics <- function(data, scale, requested) {
  out <- list()
  if (!nrow(data) || !length(requested)) return(out)
  categorical <- scale$type %in% c("binary", "ordinal")
  if (categorical) {
    base <- pair_pair_diagnostics(data, scale)$transition
    if ("conditional_transition_pattern" %in% requested) {
      out$conditional_transition_pattern <- base[, c(
        "target", "comparator", "n", "conditional_on_comparator"
      )]
    }
    if ("spread_compression_pattern" %in% requested) {
      target_n <- table(factor(as.character(data$target), levels = scale$categories))
      comparator_n <- table(factor(as.character(data$comparator), levels = scale$categories))
      out$spread_compression_pattern <- tibble::tibble(
        category = scale$categories,
        target_n = as.integer(target_n),
        comparator_n = as.integer(comparator_n),
        target_proportion = as.double(target_n) / sum(target_n),
        comparator_proportion = as.double(comparator_n) / sum(comparator_n),
        proportion_difference = as.double(target_n) / sum(target_n) -
          as.double(comparator_n) / sum(comparator_n)
      )
    }
    if ("extreme_category_inward_movement" %in% requested) {
      ti <- match(as.character(data$target), scale$categories)
      ci <- match(as.character(data$comparator), scale$categories)
      q <- length(scale$categories)
      if (q < 3L) {
        out$extreme_category_inward_movement <- tibble::tibble(
          movement = "not_applicable_binary", numerator = 0L,
          denominator = 0L, proportion = NA_real_
        )
      } else {
        lower_to_inner <- ci == 1L & ti > 1L & ti < q
        upper_to_inner <- ci == q & ti > 1L & ti < q
        inner_to_lower <- ci > 1L & ci < q & ti == 1L
        inner_to_upper <- ci > 1L & ci < q & ti == q
        numerators <- c(sum(lower_to_inner), sum(upper_to_inner), sum(inner_to_lower), sum(inner_to_upper))
        denominators <- c(sum(ci == 1L), sum(ci == q), sum(ci > 1L & ci < q), sum(ci > 1L & ci < q))
        out$extreme_category_inward_movement <- tibble::tibble(
          movement = c("lower_to_inner", "upper_to_inner", "inner_to_lower", "inner_to_upper"),
          numerator = as.integer(numerators),
          denominator = as.integer(denominators),
          proportion = ifelse(denominators > 0L, numerators / denominators, NA_real_)
        )
      }
    }
  }
  if (pair_scale_contract_key(scale) %in% c("ordinal_equal", "continuous")) {
    target <- if (scale$type == "continuous") as.double(data$target) else pair_score_numeric(data$target, scale)
    comparator <- if (scale$type == "continuous") as.double(data$comparator) else pair_score_numeric(data$comparator, scale)
    d <- target - comparator
    if ("conditional_mean_difference" %in% requested) {
      unique_values <- sort(unique(comparator[is.finite(comparator)]))
      if (length(unique_values) <= 10L) {
        group <- factor(comparator, levels = unique_values, ordered = TRUE)
        grouping <- "exact_comparator_value"
      } else {
        breaks <- unique(as.double(stats::quantile(
          comparator, probs = seq(0, 1, .25), na.rm = TRUE, names = FALSE, type = 7
        )))
        group <- cut(comparator, breaks = breaks, include.lowest = TRUE, ordered_result = TRUE)
        grouping <- "comparator_quartile"
      }
      groups <- levels(group)
      out$conditional_mean_difference <- vctrs::vec_rbind(!!!lapply(groups, function(level) {
        keep <- group == level & is.finite(d)
        tibble::tibble(
          comparator_group = level,
          grouping_rule = grouping,
          n = as.integer(sum(keep)),
          mean_difference = if (sum(keep)) mean(d[keep]) else NA_real_,
          median_difference = if (sum(keep)) stats::median(d[keep]) else NA_real_
        )
      }))
    }
    if ("spread_compression_pattern" %in% requested) {
      out$spread_compression_pattern <- tibble::tibble(
        source = c("target", "comparator"),
        n = c(sum(is.finite(target)), sum(is.finite(comparator))),
        mean = c(mean(target, na.rm = TRUE), mean(comparator, na.rm = TRUE)),
        sd = c(stats::sd(target, na.rm = TRUE), stats::sd(comparator, na.rm = TRUE)),
        range = c(diff(range(target, na.rm = TRUE)), diff(range(comparator, na.rm = TRUE)))
      )
    }
  }
  out
}

#' Evaluate directional and conditional target-minus-comparator differences
#'
#' @inheritParams score_agreement
#' @param diagnostics `"auto"`, `"none"`, or registered separate diagnostic identifiers.
#' @param standardize Optional descriptive standardization; raw differences remain primary.
#' @param by Optional canonical unit fields for stratified estimates.
#'
#' @return A `pair_differences` / `pair_result` object.
#' @examples
#' vignette("getting-started", package = "PAIR")
#' @export
score_differences <- function(
  design,
  target,
  comparator,
  metrics = "auto",
  unit = c("response", "person"),
  aggregation = NULL,
  diagnostics = "auto",
  standardize = c("none", "comparator_sd", "pooled_sd"),
  by = NULL,
  inference = pair_inference()
) {
  pair_assert_evidence_design(design, "differences")
  unit <- pair_match_arg(unit, c("response", "person"), "unit")
  standardize <- pair_match_arg(
    standardize, c("none", "comparator_sd", "pooled_sd"), "standardize"
  )
  aggregation <- pair_resolve_evidence_aggregation(design, unit, aggregation)
  selection <- pair_normalize_metric_selection(metrics, "differences", design$scale)
  diagnostic_selection <- pair_normalize_difference_diagnostics(diagnostics, design$scale)
  if (standardize != "none") {
    if (!pair_scale_contract_key(design$scale) %in% c("ordinal_equal", "continuous")) {
      pair_abort(
        "scale_metric_mismatch",
        "Standardized score differences require a numeric-distance scale contract."
      )
    }
    selection <- pair_selection_add_semantic_metric(
      selection, "standardized_mean_difference", paste0("standardize:", standardize),
      paste0("pair_standardized_mean_difference_", standardize, "_v1"),
      pair_metric_method_text("standardized_mean_difference")
    )
  }
  prepared <- pair_prepare_two_sources(design, target, comparator, unit, aggregation)
  strata <- pair_prepare_strata(prepared$data, by, "by")
  prepared$data <- strata$data
  parts <- pair_scalar_specs(selection$metrics, design$scale, standardize = standardize)
  specs <- pair_add_stratified_estimands(pair_bind_spec_parts(parts), strata$levels)
  specs$estimands$primary[specs$estimands$metric %in% c(
    diagnostic_selection, "standardized_mean_difference"
  )] <- FALSE
  estimator <- pair_make_pair_estimator(
    specs$estimands, design$scale, standardize = standardize
  )
  plan <- pair_build_analysis_plan(
    design = design,
    question = "How does the target score differ directionally and conditionally from the comparator score?",
    module = "differences",
    target = target,
    comparator = comparator,
    scope = if (is.null(by)) "all matched units" else paste("all matched units; by", paste(by, collapse = ", ")),
    unit = unit,
    estimands = specs$estimands,
    methods = specs$methods,
    metric_selection = selection,
    aggregation = aggregation,
    inference = inference,
    strata = by
  )
  n_main <- nrow(prepared$data)
  counts <- stats::setNames(rep(as.integer(n_main), nrow(plan$estimands)), plan$estimands$estimand_id)
  for (i in seq_len(nrow(plan$estimands))) {
    id <- plan$estimands$estimand_id[[i]]
    metric <- plan$estimands$metric[[i]]
    subset <- prepared$data
    if (!is.na(plan$estimands$stratum[[i]])) {
      subset <- subset[subset$.stratum == plan$estimands$stratum[[i]], , drop = FALSE]
    }
    if (metric == "conditional_transition_pattern") {
      parts <- strsplit(id, "__", fixed = TRUE)[[1L]]
      comparator_level <- parts[[length(parts)]]
      counts[[id]] <- sum(as.character(subset$comparator) == comparator_level, na.rm = TRUE)
    } else if (metric == "extreme_category_inward_movement") {
      comparator_index <- match(as.character(subset$comparator), design$scale$categories)
      counts[[id]] <- sum(comparator_index %in% c(1L, length(design$scale$categories)))
    }
  }
  if (length(strata$levels)) {
    for (level in strata$levels) {
      key <- substr(pair_fingerprint_object("PAIR-stratum", level), 1L, 12L)
      ids <- grepl(paste0("^stratum_", key, "__"), names(counts))
      ordinary <- ids & !plan$estimands$metric %in% c(
        "conditional_transition_pattern", "extreme_category_inward_movement"
      )
      counts[ordinary] <- sum(prepared$data$.stratum == level)
    }
  }
  detailed <- pair_difference_diagnostics(prepared$data, design$scale, diagnostic_selection)
  detailed$assumptions <- pair_assumption_table(list(
    c("difference_direction", "met", "All signed quantities use target minus comparator.",
      "Positive and negative values retain the declared source direction.", NA_character_),
    c("numeric_distance", if (pair_scale_contract_key(design$scale) %in% c("ordinal_equal", "continuous")) "met" else "not_applicable",
      pair_scale_contract_key(design$scale),
      "Arithmetic-distance metrics are excluded without an equal-spacing contract.", NA_character_),
    c("diagnostic_separation", "met", paste(diagnostic_selection, collapse = ", "),
      "Diagnostics are not combined into a central-tendency verdict.", NA_character_)
  ))
  missingness <- pair_missingness_for_plan(
    plan, prepared$required, prepared$available, prepared$excluded
  )
  pair_run_common_engine(
    design = design,
    plan = plan,
    prepared = prepared$data,
    estimator = estimator,
    counts = list(n_units = counts, n_pairs = counts),
    diagnostics = detailed,
    missingness = missingness,
    evidence_claim = list(
      supported = "Scale-appropriate directional, conditional, and distributional target-minus-comparator evidence.",
      unsupported = c("bias verdict", "central tendency detected", "validity", "overall audit verdict"),
      interpretation_limits = paste(
        "Differences are descriptive of the declared matched design. Diagnostic patterns remain",
        "separate evidence and do not create a threshold-based classification."
      )
    ),
    call = match.call(),
    analysis_class = "pair_differences"
  )
}
