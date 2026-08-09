pair_group_specs <- function(design, groups) {
  if (!is.character(groups) || !length(groups) || anyNA(groups) || any(!nzchar(groups))) {
    pair_contract_error("groups must contain predeclared context group-variable names.", "groups")
  }
  declared <- design$context$groups
  if (is.null(declared) || !length(declared$specs)) {
    pair_abort("privacy_policy_required", "Group diagnostics require context group specifications and disclosure policy.")
  }
  lookup <- stats::setNames(declared$specs, vapply(declared$specs, `[[`, character(1), "variable"))
  unknown <- setdiff(pair_ordered_names(unique(groups)), names(lookup))
  if (length(unknown)) pair_contract_error("groups contains a variable not declared in the context.", "groups")
  specs <- lookup[pair_ordered_names(unique(groups))]
  if (any(!vapply(specs, `[[`, logical(1), "use_authorized"))) {
    pair_abort("analysis_contract_violation", "Group diagnostics requires a true user authorization attestation.", field = "groups")
  }
  specs
}

pair_group_privacy <- function(design, privacy) {
  context_privacy <- if (is.null(design$context$groups)) NULL else design$context$groups$privacy
  if (is.null(privacy)) privacy <- context_privacy
  if (!inherits(privacy, "pair_privacy_spec")) {
    pair_abort("privacy_policy_required", "Group diagnostics requires an explicit context disclosure-control policy.")
  }
  privacy
}

pair_group_matched <- function(design, target, comparator) {
  aggregation <- pair_aggregation(unit = "response", method = "none")
  prepared <- pair_prepare_two_sources(design, target, comparator, "response", aggregation)
  persons <- design$pair_data$persons
  if (is.null(persons)) pair_contract_error("Group diagnostics requires the canonical persons table.", "groups")
  group_columns <- setdiff(names(persons), c("person_id", names(prepared$data)))
  if (!length(group_columns)) return(tibble::as_tibble(prepared$data))
  lookup <- persons[, c("person_id", group_columns), drop = FALSE]
  out <- merge(prepared$data, lookup, by = "person_id", all.x = TRUE, sort = FALSE)
  tibble::as_tibble(out)
}

pair_group_levels <- function(data, spec) {
  values <- as.character(data[[spec$variable]])
  levels <- pair_ordered_names(unique(values[!is.na(values)]))
  if (length(levels) < 2L || !spec$reference_level %in% levels) {
    pair_abort("analysis_contract_violation", "Group diagnostics requires at least two observed groups including the predeclared reference level.", group = spec$variable)
  }
  levels
}

pair_group_categorical_value <- function(subset, metric, scale, comparator_level = NULL, target_level = NULL) {
  ti <- match(as.character(subset$target), scale$categories)
  ci <- match(as.character(subset$comparator), scale$categories)
  keep <- !is.na(ti) & !is.na(ci)
  ti <- ti[keep]; ci <- ci[keep]
  if (!is.null(comparator_level)) {
    index <- match(comparator_level, scale$categories)
    keep <- ci == index
    ti <- ti[keep]; ci <- ci[keep]
  }
  n <- length(ti)
  if (!n) return(list(value = NA_real_, n = 0L, failure = "empty_stratum"))
  value <- switch(
    metric,
    conditional_higher_rate = mean(ti > ci),
    conditional_equal_rate = mean(ti == ci),
    conditional_lower_rate = mean(ti < ci),
    conditional_transition_probability = mean(ti == match(target_level, scale$categories)),
    NA_real_
  )
  list(value = value, n = n, failure = pair_m4_failure(value, n, n))
}

pair_group_numeric_fit <- function(data, group, reference, scale) {
  keep <- !is.na(data[[group]]) & !is.na(data$target) & !is.na(data$comparator)
  out <- data[keep, , drop = FALSE]
  out$.group <- factor(as.character(out[[group]]), levels = c(reference, setdiff(pair_ordered_names(unique(as.character(out[[group]]))), reference)))
  out$.difference <- pair_score_numeric(out$target, scale) - pair_score_numeric(out$comparator, scale)
  comparator <- pair_score_numeric(out$comparator, scale)
  out$.centered_comparator <- comparator - mean(comparator)
  if (nrow(out) < 3L || length(unique(out$.group)) < 2L || stats::var(out$.centered_comparator) <= 0) {
    return(list(data = out, fit = NULL))
  }
  fit <- tryCatch(stats::lm(.difference ~ .centered_comparator * .group, data = out), error = function(...) NULL)
  list(data = out, fit = fit)
}

pair_group_numeric_value <- function(data, group, reference, metric, level = NULL, scale) {
  fit_data <- pair_group_numeric_fit(data, group, reference, scale)
  if (is.null(fit_data$fit)) return(list(value = NA_real_, n = nrow(fit_data$data), failure = "singular_model"))
  coef <- stats::coef(fit_data$fit)
  if (any(!is.finite(coef))) return(list(value = NA_real_, n = nrow(fit_data$data), failure = "singular_model"))
  levels <- levels(fit_data$data$.group)
  prediction_at <- function(group_level, centered_value) {
    newdata <- data.frame(
      .centered_comparator = centered_value,
      .group = factor(group_level, levels = levels)
    )
    as.double(stats::predict(fit_data$fit, newdata = newdata))
  }
  reference_at_center <- prediction_at(reference, 0)
  level_at_center <- prediction_at(level, 0)
  reference_slope <- prediction_at(reference, 1) - reference_at_center
  level_slope <- prediction_at(level, 1) - level_at_center
  value <- switch(
    metric,
    group_difference_at_center = level_at_center - reference_at_center,
    comparator_slope = reference_slope,
    group_comparator_interaction = level_slope - reference_slope,
    NA_real_
  )
  if (is.null(value) || !is.finite(value)) value <- NA_real_
  list(value = value, n = nrow(fit_data$data), failure = pair_m4_failure(value, nrow(fit_data$data), nrow(fit_data$data)))
}

pair_group_failure_frame <- function(design, target, comparator, specs) {
  configs <- list(target = pair_resolve_selector_for_plan(target, design, "target"), comparator = pair_resolve_selector_for_plan(comparator, design, "comparator"))
  if (any(vapply(configs, function(x) length(x$scoring_config_id) != 1L, logical(1)))) {
    pair_abort("analysis_contract_violation", "Group failure evidence requires one selected configuration per source.")
  }
  responses <- design$pair_data$responses
  persons <- design$pair_data$persons
  rows <- lapply(names(configs), function(role) {
    ratings <- pair_selector_ratings(design, if (role == "target") target else comparator, role)
    out <- merge(responses[, c("response_id", "person_id"), drop = FALSE], ratings[, c("response_id", "rating_status"), drop = FALSE], by = "response_id", all.x = TRUE, sort = FALSE)
    out <- merge(out, persons, by = "person_id", all.x = TRUE, sort = FALSE)
    out$source_role <- role
    out
  })
  tibble::as_tibble(vctrs::vec_rbind(!!!rows))
}

pair_group_cell_id <- function(variable, level, metric, suffix = NULL) {
  pieces <- c("group", variable, level, metric, suffix)
  paste(pieces[!is.na(pieces) & nzchar(pieces)], collapse = "__")
}

pair_group_map_value <- function(data, map, scale) {
  if (!is.null(map$stratum) && !is.na(map$stratum)) {
    data <- data[data$.stratum == map$stratum, , drop = FALSE]
  }
  if (identical(map$type, "contrast")) {
    left <- pair_group_map_value(data, map$left, scale)
    right <- pair_group_map_value(data, map$right, scale)
    if (!is.null(left$failure) || !is.null(right$failure)) {
      return(list(value = NA_real_, n = min(left$n, right$n), failure = "empty_stratum"))
    }
    value <- left$value - right$value
    return(list(value = value, n = min(left$n, right$n), failure = pair_m4_failure(value, min(left$n, right$n), min(left$n, right$n))))
  }
  subset <- data[as.character(data[[map$variable]]) == map$level, , drop = FALSE]
  switch(
    map$type,
    numeric = pair_group_numeric_value(data, map$variable, map$reference, map$metric, map$level, scale),
    categorical = pair_group_categorical_value(subset, map$metric, scale, map$comparator_level, map$target_level),
    failure = {
      x <- subset[subset$source_role == map$role, , drop = FALSE]
      n <- nrow(x); value <- if (n) mean(x$rating_status != "scored") else NA_real_
      list(value = value, n = n, failure = if (n) pair_m4_failure(value, n, n) else "empty_stratum")
    },
    decision = {
      x <- subset[subset$eligible_decision, , drop = FALSE]
      n <- nrow(x); value <- if (n) mean(x$target_decision == x$comparator_decision) else NA_real_
      list(value = value, n = n, failure = if (n) pair_m4_failure(value, n, n) else "empty_stratum")
    }
  )
}

#' Diagnose predeclared group patterns with disclosure control
#'
#' @param design A validated [audit_design()] result.
#' @param target,comparator Explicit paired scoring selectors.
#' @param groups Predeclared person-level group variables.
#' @param evidence One frozen evidence family or deterministic `"auto"`.
#' @param conditional Whether the frozen conditional layer is requested.
#' @param decision_policy Optional validated operational policy for decision evidence.
#' @param by Optional reporting strata fields.
#' @param privacy Optional disclosure policy; `NULL` uses the context policy.
#' @param inference A [pair_inference()] specification.
#'
#' @return A `pair_group_diagnostics` / `pair_result` object.
#' @examples
#' vignette("interpreting-an-audit", package = "PAIR")
#' @export
group_diagnostics <- function(
  design,
  target,
  comparator,
  groups,
  evidence = "auto",
  conditional = TRUE,
  decision_policy = NULL,
  by = NULL,
  privacy = NULL,
  inference = pair_inference()
) {
  pair_m4_require_eligible(design, "groups")
  pair_assert_flag(conditional, "conditional")
  specs <- pair_group_specs(design, groups)
  privacy <- pair_group_privacy(design, privacy)
  if (!is.null(by) && (!is.character(by) || !length(by) || anyNA(by))) {
    pair_contract_error("by must contain explicit reporting fields or be NULL.", "by")
  }
  policy <- if (is.null(decision_policy)) design$context$decision_policy else decision_policy
  if (!is.null(policy) && !inherits(policy, "pair_decision_policy_spec")) pair_contract_error("decision_policy must be a pair_decision_policy specification.", "decision_policy")
  scale_key <- pair_scale_contract_key(design$scale)
  eligible <- if (scale_key %in% c("binary", "ordinal_non_equal", "ordinal_equal")) c("agreement", "differences", "failures") else c("differences", "failures")
  if (!is.null(policy)) eligible <- c(eligible, "decisions")
  evidence <- pair_group_evidence_contract(evidence, eligible)
  if (!evidence %in% eligible) {
    pair_abort(
      "analysis_contract_violation",
      "The selected group evidence family is not eligible for the declared scale and policy design.",
      field = "evidence",
      evidence = evidence,
      scale = scale_key
    )
  }
  matched <- if (evidence %in% c("agreement", "differences")) pair_group_matched(design, target, comparator) else NULL
  raw <- if (evidence == "failures") pair_group_failure_frame(design, target, comparator, specs) else NULL
  if (evidence == "decisions") {
    raw <- pair_decision_prepared(design, target, comparator, policy)$data
    people <- design$pair_data$persons
    raw <- merge(raw, people, by = "person_id", all.x = TRUE, sort = FALSE)
  }
  source_data <- if (is.null(matched)) raw else matched
  strata <- pair_prepare_strata(source_data, by, "by")
  source_data <- strata$data
  rows <- list(); mapping <- list(); base_counts <- numeric()
  add_row <- function(id, metric, map, n, primary = TRUE) {
    map$stratum <- if (is.null(by)) NA_character_ else if (is.null(map$stratum)) current_stratum else map$stratum
    if (!is.na(map$stratum)) {
      id <- paste0("stratum_", substr(pair_fingerprint_object("PAIR-group-stratum", map$stratum), 1L, 12L), "__", id)
    }
    rows[[length(rows) + 1L]] <<- pair_m4_estimand_rows(metric, pair_m4_methods("groups", metric), stats::setNames(id, metric), primary = primary)
    mapping[[id]] <<- map
    base_counts[[id]] <<- as.integer(n)
  }
  for (spec in specs) for (current_stratum in if (is.null(by)) NA_character_ else strata$levels) {
    variable <- spec$variable
    data <- if (is.na(current_stratum)) source_data else source_data[source_data$.stratum == current_stratum, , drop = FALSE]
    levels <- pair_group_levels(data, spec)
    if (evidence == "differences" && scale_key %in% c("ordinal_equal", "continuous")) {
      for (level in levels) {
        n <- sum(as.character(data[[variable]]) == level & !is.na(data$target) & !is.na(data$comparator))
        for (metric in c("group_difference_at_center", "group_comparator_interaction")) {
          if (!conditional) next
          id <- pair_group_cell_id(variable, level, metric)
          add_row(id, metric, list(type = "numeric", variable = variable, reference = spec$reference_level, level = level, metric = metric), n)
        }
      }
      id <- pair_group_cell_id(variable, spec$reference_level, "comparator_slope")
      n <- sum(!is.na(data[[variable]]) & !is.na(data$target) & !is.na(data$comparator))
      add_row(id, "comparator_slope", list(type = "numeric", variable = variable, reference = spec$reference_level, level = spec$reference_level, metric = "comparator_slope"), n)
    } else if (evidence %in% c("agreement", "differences") && scale_key %in% c("binary", "ordinal_non_equal", "ordinal_equal")) {
      comparator_levels <- design$scale$categories
      if (evidence == "agreement") {
        for (level in levels) for (from in comparator_levels) for (to in design$scale$categories) {
          id <- pair_group_cell_id(variable, level, "conditional_transition_probability", paste(from, to, sep = "_to_"))
          n <- sum(as.character(data[[variable]]) == level & as.character(data$comparator) == from, na.rm = TRUE)
          add_row(id, "conditional_transition_probability", list(type = "categorical", variable = variable, level = level, metric = "conditional_transition_probability", comparator_level = from, target_level = to), n)
        }
      } else {
        for (level in levels) for (from in comparator_levels) for (metric in c("conditional_higher_rate", "conditional_equal_rate", "conditional_lower_rate")) {
          id <- pair_group_cell_id(variable, level, metric, from)
          n <- sum(as.character(data[[variable]]) == level & as.character(data$comparator) == from, na.rm = TRUE)
          add_row(id, metric, list(type = "categorical", variable = variable, level = level, metric = metric, comparator_level = from), n)
        }
      }
    } else if (evidence == "failures") {
      for (level in levels) for (role in c("target", "comparator")) {
        id <- pair_group_cell_id(variable, level, "group_failure_rate", role)
        n <- sum(as.character(data[[variable]]) == level & data$source_role == role, na.rm = TRUE)
        add_row(id, "group_failure_rate", list(type = "failure", variable = variable, level = level, role = role, metric = "group_failure_rate"), n)
      }
    } else if (evidence == "decisions") {
      for (level in levels) {
        id <- pair_group_cell_id(variable, level, "group_decision_concordance")
        n <- sum(as.character(data[[variable]]) == level & data$eligible_decision, na.rm = TRUE)
        add_row(id, "group_decision_concordance", list(type = "decision", variable = variable, level = level, metric = "group_decision_concordance"), n)
      }
    }
  }
  # Each non-reference group estimand receives a deterministic contrast against
  # the predeclared reference group with the same frozen conditional cell.
  base_mapping <- mapping
  for (id in names(base_mapping)) {
    map <- base_mapping[[id]]
    if (!map$type %in% c("numeric", "categorical", "failure", "decision")) next
    reference <- if (!is.null(map$reference)) map$reference else {
      spec <- specs[[match(map$variable, vapply(specs, `[[`, character(1), "variable"))]]
      spec$reference_level
    }
    if (identical(map$level, reference)) next
    counterpart <- map
    counterpart$level <- reference
    counterpart_id <- names(base_mapping)[vapply(base_mapping, function(candidate) {
      identical(candidate$type, counterpart$type) && identical(candidate$variable, counterpart$variable) &&
        identical(candidate$level, counterpart$level) && identical(candidate$metric, counterpart$metric) &&
        identical(candidate$comparator_level, counterpart$comparator_level) &&
        identical(candidate$target_level, counterpart$target_level) && identical(candidate$role, counterpart$role) &&
        identical(candidate$stratum, counterpart$stratum)
    }, logical(1))]
    if (length(counterpart_id) != 1L) next
    contrast_id <- paste0(id, "__vs_reference")
    add_row(contrast_id, "reference_group_contrast", list(
      type = "contrast", variable = map$variable, level = map$level,
      left = map, right = base_mapping[[counterpart_id]], metric = "reference_group_contrast"
    ), min(base_counts[[id]], base_counts[[counterpart_id]]), primary = FALSE)
  }
  estimands <- vctrs::vec_rbind(!!!rows)
  metrics <- pair_ordered_names(unique(estimands$metric))
  methods <- pair_m4_methods("groups", metrics)
  estimands$method_id <- pair_m4_metric_registry("groups")$method_id[match(estimands$metric, pair_m4_metric_registry("groups")$metric_id)]
  selection <- pair_m4_metric_selection("groups", metrics, evidence, list(evidence = evidence, conditional = conditional))
  estimator <- function(data, draw_id) {
    values <- stats::setNames(rep(NA_real_, nrow(estimands)), estimands$estimand_id)
    failures <- character()
    for (id in names(mapping)) {
      map <- mapping[[id]]
      result <- pair_group_map_value(data, map, design$scale)
      values[[id]] <- result$value
      if (!is.null(result$failure)) failures[[id]] <- result$failure
    }
    pair_estimator_output(values, failures)
  }
  cells <- tibble::tibble(
    cell_id = estimands$estimand_id, n_eligible = as.double(unname(base_counts[estimands$estimand_id])),
    group_signature = vapply(estimands$estimand_id, function(id) {
      map <- mapping[[id]]; paste0(map$variable, "=", map$level)
    }, character(1))
  )
  partitions <- tibble::tibble(
    partition_id = paste0("partition__", vapply(estimands$estimand_id, function(id) mapping[[id]]$variable, character(1)), "__", estimands$metric),
    cell_id = estimands$estimand_id
  )
  ledger <- pair_suppression_ledger(cells, partitions, privacy)
  plan <- pair_build_analysis_plan(
    design = design,
    question = "How do predeclared, authorized groups differ in the selected descriptive evidence family?",
    module = "groups", target = target, comparator = comparator,
    scope = paste("group diagnostics:", evidence), unit = "response", estimands = estimands,
    methods = methods, metric_selection = selection,
    aggregation = pair_aggregation(unit = "response", method = "none"), inference = inference,
    strata = by
  )
  available <- stats::setNames(as.integer(unname(base_counts[plan$estimands$estimand_id])), plan$estimands$estimand_id)
  diagnostics <- list(
    group_manifest = tibble::as_tibble(vctrs::vec_rbind(!!!lapply(specs, function(x) tibble::tibble(
      variable = x$variable, purpose = x$purpose, reference_level = x$reference_level,
      use_authorized = x$use_authorized, authorization_basis = x$authorization_basis
    )))),
    cell_coverage = cells,
    assumptions = pair_assumption_table(list(
      c("authorization", "met", "User attestation recorded", "PAIR does not grant authorization.", NA_character_),
      c("privacy", "met", paste0("min_cell=", privacy$min_cell), "Disclosure control is not a sample-size adequacy rule.", NA_character_),
      c("fairness_verdict", "not_applicable", "Not produced", "Descriptive group patterns are not fairness, DIF, or legal-impact verdicts.", NA_character_)
    ))
  )
  pair_run_common_engine(
    design, plan, source_data, estimator,
    counts = list(n_units = available, n_pairs = available), diagnostics = diagnostics,
    missingness = pair_m4_missingness(plan, available, available, 0L),
    evidence_claim = list(
      supported = "Privacy-governed descriptive group screening under the selected frozen evidence family.",
      unsupported = c("fairness verdict", "formal DIF", "causal discrimination", "legal disparate impact"),
      interpretation_limits = "Suppression, group coverage, reference choice, item mix, and conditional-model assumptions limit interpretation."
    ),
    privacy_ledger = ledger, call = match.call(), analysis_class = "pair_group_diagnostics"
  )
}
