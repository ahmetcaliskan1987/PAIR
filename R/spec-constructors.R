#' Define the score scale for a PAIR audit
#'
#' @param type One of `"binary"`, `"ordinal"`, or `"continuous"`.
#' @param categories Explicit category labels for binary or ordinal scores.
#' @param positive_category The positive category for a binary scale.
#' @param equal_spacing Whether ordinal categories may be treated as equally spaced.
#' @param limits Optional two-element numeric range for continuous scores.
#' @param label Optional display label.
#'
#' @return A validated `pair_scale_spec` object.
#' @examples
#' pair_scale("binary", c("no", "yes"), positive_category = "yes")
#' @export
pair_scale <- function(
  type,
  categories = NULL,
  positive_category = NULL,
  equal_spacing = FALSE,
  limits = NULL,
  label = NULL
) {
  type <- pair_match_arg(type, c("binary", "ordinal", "continuous"), "type")
  pair_assert_flag(equal_spacing, "equal_spacing")
  pair_assert_scalar_character(label, "label", allow_null = TRUE)

  if (type == "binary") {
    if (!is.character(categories) || length(categories) != 2L || anyNA(categories) ||
        any(!nzchar(categories)) || anyDuplicated(categories)) {
      pair_contract_error("Binary {.arg categories} must contain exactly two unique labels.", "categories")
    }
    pair_assert_scalar_character(positive_category, "positive_category")
    if (!positive_category %in% categories) {
      pair_contract_error("{.arg positive_category} must occur in {.arg categories}.", "positive_category")
    }
    if (equal_spacing) {
      pair_contract_error("{.arg equal_spacing} is meaningful only for ordinal scales.", "equal_spacing")
    }
    if (!is.null(limits)) {
      pair_contract_error("{.arg limits} is available only for continuous scales.", "limits")
    }
  } else if (type == "ordinal") {
    if (!is.character(categories) || length(categories) < 2L || anyNA(categories) ||
        any(!nzchar(categories)) || anyDuplicated(categories)) {
      pair_contract_error("Ordinal {.arg categories} must contain at least two unique ordered labels.", "categories")
    }
    if (!is.null(positive_category)) {
      pair_contract_error("{.arg positive_category} is available only for binary scales.", "positive_category")
    }
    if (!is.null(limits)) {
      pair_contract_error("{.arg limits} is available only for continuous scales.", "limits")
    }
  } else {
    if (!is.null(categories) || !is.null(positive_category) || equal_spacing) {
      pair_contract_error("Continuous scales do not use categories, positive category, or equal spacing.", "type")
    }
    if (!is.null(limits) &&
        (!is.numeric(limits) || length(limits) != 2L || anyNA(limits) ||
         any(!is.finite(limits)) || limits[[1L]] >= limits[[2L]])) {
      pair_contract_error("Continuous {.arg limits} must be two increasing finite numbers.", "limits")
    }
  }

  pair_new_spec(
    list(
      type = type,
      categories = categories,
      positive_category = positive_category,
      equal_spacing = equal_spacing,
      limits = if (is.null(limits)) NULL else as.double(limits),
      label = label
    ),
    "pair_scale_spec"
  )
}

#' Select one source or scoring configuration
#'
#' @param source Source type, normally `"human"` or `"ai"`.
#' @param rater_id,scoring_config_id,model_id,prompt_id,run_id Optional explicit selectors.
#'
#' @return A `pair_selector_spec` object.
#' @examples
#' pair_selector("ai", scoring_config_id = "model-v1")
#' @export
pair_selector <- function(
  source,
  rater_id = NULL,
  scoring_config_id = NULL,
  model_id = NULL,
  prompt_id = NULL,
  run_id = NULL
) {
  pair_assert_choice(source, c("human", "ai"), "source")
  filters <- list(
    rater_id = rater_id,
    scoring_config_id = scoring_config_id,
    model_id = model_id,
    prompt_id = prompt_id,
    run_id = run_id
  )
  for (nm in names(filters)) {
    x <- filters[[nm]]
    if (!is.null(x) && (!is.character(x) || !length(x) || anyNA(x) || any(!nzchar(x)))) {
      pair_contract_error("Selector fields must contain non-empty character values.", nm)
    }
  }
  pair_new_spec(c(list(source = source), filters), "pair_selector_spec")
}

#' Define an operational aggregation rule
#'
#' @param unit Aggregation unit.
#' @param method Computable rule. Human consensus and adjudication are not
#'   aggregation methods; they must be supplied through [pair_reference()].
#' @param min_coverage Optional operational coverage requirement in `[0, 1]`.
#' @param weights Optional finite non-negative weights.
#' @param missing Missing-data rule.
#'
#' @return A `pair_aggregation_spec` object.
#' @examples
#' pair_aggregation(unit = "response", method = "none")
#' @export
pair_aggregation <- function(
  unit = c("response", "person"),
  method = c("none", "sum", "mean", "majority"),
  min_coverage = NULL,
  weights = NULL,
  missing = c("require_complete", "available_with_coverage")
) {
  unit <- pair_match_arg(unit, c("response", "person"), "unit")
  method <- pair_match_arg(method, c("none", "sum", "mean", "majority"), "method")
  missing <- pair_match_arg(missing, c("require_complete", "available_with_coverage"), "missing")
  pair_assert_number(min_coverage, "min_coverage", lower = 0, upper = 1, allow_null = TRUE)
  if (!is.null(weights) &&
      (!is.numeric(weights) || !length(weights) || anyNA(weights) ||
       any(!is.finite(weights)) || any(weights < 0))) {
    pair_contract_error("{.arg weights} must be finite, non-negative numeric values.", "weights")
  }
  pair_new_spec(
    list(
      unit = unit,
      method = method,
      min_coverage = min_coverage,
      weights = weights,
      missing = missing
    ),
    "pair_aggregation_spec"
  )
}

#' Specify an intraclass correlation coefficient estimand
#'
#' `pair_icc()` records the five design decisions required to identify an ICC.
#' It does not calculate an ICC and its specification is independent of any
#' backend package. ICC is available only for continuous scores or ordinal
#' scores with an explicitly justified equal-spacing contract.
#'
#' @param model ICC design model.
#' @param definition Whether systematic rater differences count against
#'   `"absolute_agreement"` or are removed by a `"consistency"` estimand.
#' @param unit Whether the operational result concerns a `"single"` rating or
#'   the `"average"` of ratings.
#' @param target Whether inference concerns the `"named_raters"` in the study
#'   or a wider `"rater_universe"`.
#' @param aggregation A validated [pair_aggregation()] specification. Single
#'   ratings require `method = "none"`; average-rating ICCs require an
#'   unweighted `method = "mean"` rule with explicit minimum coverage.
#'
#' @return A validated `pair_icc_spec` object.
#' @examples
#' pair_icc(
#'   "two_way_random", "absolute_agreement", "single", "rater_universe",
#'   pair_aggregation(method = "none")
#' )
#' @export
pair_icc <- function(model, definition, unit, target, aggregation) {
  pair_assert_choice(
    model,
    c("one_way_random", "two_way_random", "two_way_mixed"),
    "model"
  )
  pair_assert_choice(
    definition,
    c("absolute_agreement", "consistency"),
    "definition"
  )
  pair_assert_choice(unit, c("single", "average"), "unit")
  pair_assert_choice(target, c("named_raters", "rater_universe"), "target")
  if (!inherits(aggregation, "pair_aggregation_spec")) {
    pair_contract_error(
      "{.arg aggregation} must be created by {.fn pair_aggregation}.",
      "aggregation"
    )
  }

  expected_target <- if (model == "two_way_mixed") "named_raters" else "rater_universe"
  if (!identical(target, expected_target)) {
    pair_contract_error(
      "The selected ICC model and {.arg target} make incompatible fixed/random-rater claims.",
      "target"
    )
  }
  if (model == "one_way_random" && definition != "absolute_agreement") {
    pair_contract_error(
      "A one-way random ICC identifies absolute agreement; consistency is not separately estimable.",
      "definition"
    )
  }
  if (!is.null(aggregation$weights)) {
    pair_contract_error(
      "The v0.1 ICC contract does not support weighted operational rating averages.",
      "aggregation"
    )
  }
  if (unit == "single" && aggregation$method != "none") {
    pair_contract_error(
      "A single-rating ICC requires `pair_aggregation(method = \"none\")`.",
      "aggregation"
    )
  }
  if (unit == "single" && !is.null(aggregation$min_coverage)) {
    pair_contract_error(
      "A single-rating ICC cannot carry an average-rating minimum-coverage rule.",
      "aggregation"
    )
  }
  if (unit == "average" &&
      (aggregation$method != "mean" || is.null(aggregation$min_coverage))) {
    pair_contract_error(
      "An average-rating ICC requires an unweighted mean aggregation with explicit minimum coverage.",
      "aggregation"
    )
  }

  canonical <- list(
    model = model,
    definition = definition,
    unit = unit,
    target = target,
    aggregation = aggregation
  )
  icc_id <- paste0(
    "icc_",
    pair_fingerprint_object("PAIR-icc-spec", canonical)
  )
  pair_new_spec(
    c(list(icc_id = icc_id), canonical),
    "pair_icc_spec"
  )
}

pair_validate_icc_scale <- function(icc, scale) {
  if (!inherits(icc, "pair_icc_spec")) {
    pair_contract_error("ICC must be created by {.fn pair_icc}.", "icc")
  }
  if (!inherits(scale, "pair_scale_spec")) {
    pair_contract_error("ICC scale gating requires a validated score scale.", "scale")
  }
  eligible <- scale$type == "continuous" ||
    (scale$type == "ordinal" && isTRUE(scale$equal_spacing))
  if (!eligible) {
    pair_abort(
      "scale_metric_mismatch",
      "ICC requires a continuous or explicitly equal-spacing ordinal score contract.",
      field = "icc",
      scale_type = scale$type,
      equal_spacing = scale$equal_spacing
    )
  }
  invisible(icc)
}

#' Define an uncertainty/inference plan
#'
#' @param method Inference method or deterministic `"auto"` dispatch request.
#' @param level Confidence level.
#' @param reps Bootstrap repetitions. This is an implementation default, not a
#'   methodological adequacy threshold.
#' @param clusters Cluster identifier(s), or `"auto"`.
#' @param strata Optional stratification identifiers.
#' @param seed Integer seed or `"auto"`.
#' @param keep_draws Whether bootstrap draws should be retained.
#' @param max_failure_rate Implementation failure tolerance, not a
#'   psychometric threshold.
#'
#' @return A `pair_inference` specification.
#' @examples
#' pair_inference(method = "none")
#' @export
pair_inference <- function(
  method = c("auto", "cluster_bootstrap", "parametric_bootstrap", "analytic", "none"),
  level = .95,
  reps = 2000L,
  clusters = "auto",
  strata = NULL,
  seed = "auto",
  keep_draws = FALSE,
  max_failure_rate = .05
) {
  method <- pair_match_arg(
    method,
    c("auto", "cluster_bootstrap", "parametric_bootstrap", "analytic", "none"),
    "method"
  )
  pair_assert_number(level, "level", lower = 0, upper = 1, lower_open = TRUE, upper_open = TRUE)
  pair_assert_integerish(reps, "reps")
  if (!is.character(clusters) || !length(clusters) || anyNA(clusters) || any(!nzchar(clusters))) {
    pair_contract_error("{.arg clusters} must be `\"auto\"` or explicit identifiers.", "clusters")
  }
  if (length(clusters) > 1L && method == "cluster_bootstrap") {
    pair_contract_error(
      "Crossed multiway bootstrap is not implemented in v0.1; use one supported cluster hierarchy.",
      "clusters"
    )
  }
  if (!is.null(strata) && (!is.character(strata) || !length(strata) || anyNA(strata))) {
    pair_contract_error("{.arg strata} must contain explicit identifiers.", "strata")
  }
  if (!(identical(seed, "auto") ||
        (is.numeric(seed) && length(seed) == 1L && !is.na(seed) && seed == floor(seed)))) {
    pair_contract_error("{.arg seed} must be `\"auto\"` or one integer.", "seed")
  }
  pair_assert_flag(keep_draws, "keep_draws")
  pair_assert_number(max_failure_rate, "max_failure_rate", lower = 0, upper = 1, upper_open = TRUE)

  pair_new_spec(
    list(
      method = method,
      level = as.double(level),
      reps = as.integer(reps),
      clusters = clusters,
      strata = strata,
      seed = if (identical(seed, "auto")) seed else as.integer(seed),
      keep_draws = keep_draws,
      max_failure_rate = as.double(max_failure_rate)
    ),
    "pair_inference"
  )
}

#' Define a decision rule
#'
#' @param cuts Ordered finite cut scores.
#' @param boundary Which side owns a cut: `"lower_inclusive"` or
#'   `"upper_inclusive"`.
#' @param unit Decision unit, `"response"` or `"person"`.
#' @param labels Decision category labels of length `length(cuts) + 1`.
#' @param rounding_rule Operational rounding rule applied before classification.
#' @param rounding_digits Non-negative precision for a rounding rule.
#' @param missing Operational missing/no-score policy; never silently defaults
#'   to complete-case deletion.
#' @param no_score_label Label used by the `"no_score_category"` policy.
#' @param higher_is_positive Whether increasing categories represent a more
#'   positive operational decision.
#' @param positive_category Explicit positive decision category. If omitted it
#'   is deterministically the high or low endpoint according to
#'   `higher_is_positive`.
#' @param aggregation Optional validated aggregation rule.
#' @param aggregation_provenance Required inert provenance when aggregation is used.
#' @param cut_sweep Optional predeclared [pair_cut_sweep()] specification.
#'
#' @return A `pair_decision_policy_spec` object.
#' @examples
#' pair_decision_policy(3, "lower_inclusive", "response", c("not_pass", "pass"))
#' @export
pair_decision_policy <- function(
  cuts,
  boundary,
  unit,
  labels,
  rounding_rule = c("none", "round", "floor", "ceiling"),
  rounding_digits = NULL,
  missing = c("error", "no_score_category", "manual_review", "complete_case"),
  no_score_label = NULL,
  higher_is_positive = TRUE,
  positive_category = NULL,
  aggregation = NULL,
  aggregation_provenance = NULL,
  cut_sweep = NULL
) {
  if (!is.numeric(cuts) || !length(cuts) || anyNA(cuts) || any(!is.finite(cuts)) ||
      is.unsorted(cuts, strictly = TRUE)) {
    pair_contract_error("{.arg cuts} must be strictly increasing finite numbers.", "cuts")
  }
  pair_assert_choice(boundary, c("lower_inclusive", "upper_inclusive"), "boundary")
  pair_assert_choice(unit, c("response", "person"), "unit")
  if (!is.character(labels) || length(labels) != length(cuts) + 1L || anyNA(labels) ||
      any(!nzchar(labels)) || anyDuplicated(labels)) {
    pair_contract_error("{.arg labels} must have one more entry than {.arg cuts}.", "labels")
  }
  rounding_rule <- pair_match_arg(rounding_rule, c("none", "round", "floor", "ceiling"), "rounding_rule")
  missing <- pair_match_arg(
    missing,
    c("error", "no_score_category", "manual_review", "complete_case"),
    "missing"
  )
  pair_assert_flag(higher_is_positive, "higher_is_positive")
  if (rounding_rule == "none" && !is.null(rounding_digits)) {
    pair_contract_error("`rounding_digits` must be `NULL` when rounding is disabled.", "rounding_digits")
  }
  if (rounding_rule != "none") {
    pair_assert_integerish(rounding_digits, "rounding_digits", lower = 0L)
  }
  pair_assert_scalar_character(no_score_label, "no_score_label", allow_null = TRUE)
  if (missing == "no_score_category" && is.null(no_score_label)) {
    pair_contract_error("The no-score category policy requires {.arg no_score_label}.", "no_score_label")
  }
  if (missing != "no_score_category" && !is.null(no_score_label)) {
    pair_contract_error("{.arg no_score_label} is only valid for the no-score category policy.", "no_score_label")
  }
  if (is.null(positive_category)) {
    positive_category <- if (higher_is_positive) labels[[length(labels)]] else labels[[1L]]
  }
  pair_assert_scalar_character(positive_category, "positive_category")
  if (!positive_category %in% labels) {
    pair_contract_error("{.arg positive_category} must occur in {.arg labels}.", "positive_category")
  }
  if (!is.null(aggregation) && !inherits(aggregation, "pair_aggregation_spec")) {
    pair_contract_error("{.arg aggregation} must be a validated aggregation specification.", "aggregation")
  }
  if (!is.null(aggregation) && is.null(aggregation_provenance)) {
    pair_contract_error("Operational aggregation requires {.arg aggregation_provenance}.", "aggregation_provenance")
  }
  if (is.null(aggregation) && !is.null(aggregation_provenance)) {
    pair_contract_error("Aggregation provenance cannot be supplied without aggregation.", "aggregation_provenance")
  }
  if (!is.null(aggregation_provenance)) {
    pair_validate_metadata(aggregation_provenance, "aggregation_provenance")
  }
  if (!is.null(cut_sweep) && !inherits(cut_sweep, "pair_cut_sweep_spec")) {
    pair_contract_error("{.arg cut_sweep} must be created by {.fn pair_cut_sweep}.", "cut_sweep")
  }
  if (!is.null(cut_sweep) && cut_sweep$registration != "predeclared") {
    pair_abort(
      "cut_sweep_not_registered",
      "Decision-policy cut sweeps must be registered as predeclared.",
      field = "cut_sweep"
    )
  }
  pair_new_spec(
    list(
      cuts = as.double(cuts), boundary = boundary, unit = unit,
      boundary_definition = if (boundary == "lower_inclusive") {
        "score_equal_to_cut_is_assigned_to_lower_category"
      } else {
        "score_equal_to_cut_is_assigned_to_upper_category"
      },
      labels = labels,
      rounding_rule = rounding_rule,
      rounding_digits = if (is.null(rounding_digits)) NULL else as.integer(rounding_digits),
      rounding_stage = "before_classification",
      missing = missing,
      no_score_label = no_score_label,
      higher_is_positive = higher_is_positive,
      positive_category = positive_category,
      aggregation = aggregation,
      aggregation_provenance = aggregation_provenance,
      cut_sweep = cut_sweep
    ),
    "pair_decision_policy_spec"
  )
}

#' Define disclosure-control policy
#'
#' @param min_cell User/context supplied minimum reportable cell count. It is a
#'   disclosure rule, not a sample-size adequacy threshold.
#' @param suppress_complements Whether complementary cells are suppressed.
#' @param display_ids Whether output may display source identifiers.
#'
#' @return A `pair_privacy_spec` object.
#' @examples
#' pair_privacy(min_cell = 10)
#' @export
pair_privacy <- function(min_cell, suppress_complements = TRUE, display_ids = FALSE) {
  pair_assert_integerish(min_cell, "min_cell")
  pair_assert_flag(suppress_complements, "suppress_complements")
  pair_assert_flag(display_ids, "display_ids")
  pair_new_spec(
    list(
      min_cell = as.integer(min_cell),
      suppress_complements = suppress_complements,
      display_ids = display_ids
    ),
    "pair_privacy_spec"
  )
}

#' Define provenance-aware reference construction
#'
#' @param role Comparator, operational reference, or criterion-supported gold standard.
#' @param construction Reference-construction route.
#' @param selector Optional [pair_selector()] selecting an already produced score.
#' @param aggregation Optional computable aggregation rule.
#' @param construction_provenance Required provenance for externally produced
#'   consensus and adjudication scores.
#' @param rationale User-supplied rationale.
#' @param criterion_evidence Criterion evidence required for `gold_standard`.
#'
#' @return A `pair_reference_spec` object.
#' @examples
#' pair_reference(
#'   "comparator", "single_rater",
#'   selector = pair_selector("human", scoring_config_id = "human"),
#'   rationale = "Predeclared comparator for a synthetic example."
#' )
#' @export
pair_reference <- function(
  role,
  construction,
  selector = NULL,
  aggregation = NULL,
  construction_provenance = NULL,
  rationale,
  criterion_evidence = NULL
) {
  pair_assert_choice(role, c("comparator", "operational_reference", "gold_standard"), "role")
  constructions <- c(
    "single_rater", "computed_mean", "computed_majority",
    "external_consensus", "external_adjudication", "other_precomputed"
  )
  pair_assert_choice(construction, constructions, "construction")
  pair_assert_scalar_character(rationale, "rationale")
  if (!is.null(selector) && !inherits(selector, "pair_selector_spec")) {
    pair_contract_error("{.arg selector} must be a validated selector.", "selector")
  }
  if (!is.null(aggregation) && !inherits(aggregation, "pair_aggregation_spec")) {
    pair_contract_error("{.arg aggregation} must be a validated aggregation rule.", "aggregation")
  }
  computed <- c("computed_mean", "computed_majority")
  external <- c("external_consensus", "external_adjudication", "other_precomputed")
  if (construction == "single_rater" && is.null(selector)) {
    pair_contract_error("Single-rater reference construction requires {.arg selector}.", "selector")
  }
  if (construction == "single_rater" && !is.null(aggregation)) {
    pair_contract_error("Single-rater reference construction cannot apply aggregation.", "aggregation")
  }
  if (construction %in% computed && is.null(aggregation)) {
    pair_contract_error("Computed reference construction requires {.arg aggregation}.", "aggregation")
  }
  if (construction == "computed_mean" && !identical(aggregation$method, "mean")) {
    pair_contract_error("`computed_mean` requires `pair_aggregation(method = \"mean\")`.", "aggregation")
  }
  if (construction == "computed_majority" && !identical(aggregation$method, "majority")) {
    pair_contract_error("`computed_majority` requires `pair_aggregation(method = \"majority\")`.", "aggregation")
  }
  if (construction %in% external && !is.null(aggregation)) {
    pair_abort(
      "invalid_reference_provenance",
      "Externally constructed consensus/adjudication is not a PAIR aggregation rule.",
      field = "aggregation"
    )
  }
  if (construction %in% external) {
    required <- c(
      "process_id", "protocol_version", "participant_roles",
      "resolution_rule", "constructed_at", "source_rating_linkage"
    )
    valid <- is.list(construction_provenance) &&
      all(required %in% names(construction_provenance)) &&
      all(vapply(
        construction_provenance[required],
        function(x) !is.null(x) && length(x) && !all(is.na(x)),
        logical(1)
      ))
    if (!valid || is.null(selector)) {
      pair_abort(
        "invalid_reference_provenance",
        "Precomputed consensus/adjudication requires a selector and complete construction provenance.",
        field = "construction_provenance",
        required_fields = required
      )
    }
  }
  if (role == "gold_standard" &&
      !inherits(criterion_evidence, "pair_criterion_evidence_spec")) {
    pair_abort(
      "gold_standard_evidence_required",
      "A gold-standard role requires a validated pair_criterion_evidence specification.",
      field = "criterion_evidence"
    )
  }
  if (!is.null(construction_provenance)) {
    pair_validate_metadata(construction_provenance, "construction_provenance")
  }
  if (!is.null(criterion_evidence) &&
      !inherits(criterion_evidence, "pair_criterion_evidence_spec")) {
    pair_contract_error(
      "{.arg criterion_evidence} must be created by {.fn pair_criterion_evidence}.",
      "criterion_evidence"
    )
  }
  pair_new_spec(
    list(
      role = role, construction = construction, selector = selector,
      aggregation = aggregation, construction_provenance = construction_provenance,
      rationale = rationale, criterion_evidence = criterion_evidence
    ),
    "pair_reference_spec"
  )
}

#' Define a G-study or design facet
#'
#' @param name Canonical facet name.
#' @param role `"fixed"`, `"random"`, or `"replicate"`.
#' @param universe Explicit universe/generalization statement.
#' @param levels Optional declared levels.
#' @param sampling_unit Whether the facet defines a sampling unit.
#'
#' @return A `pair_facet_spec` object.
#' @examples
#' pair_facet("item_id", "random", "target item universe")
#' @export
pair_facet <- function(name, role, universe, levels = NULL, sampling_unit = FALSE) {
  pair_assert_scalar_character(name, "name")
  pair_assert_choice(role, c("fixed", "random", "replicate"), "role")
  pair_assert_scalar_character(universe, "universe")
  if (!is.null(levels) && (!is.character(levels) || anyNA(levels) || any(!nzchar(levels)))) {
    pair_contract_error("{.arg levels} must contain non-empty character labels.", "levels")
  }
  pair_assert_flag(sampling_unit, "sampling_unit")
  pair_new_spec(
    list(name = name, role = role, universe = universe, levels = levels, sampling_unit = sampling_unit),
    "pair_facet_spec"
  )
}

#' Define an expected robustness response
#'
#' @param condition_id Condition identifier(s).
#' @param expected_behavior `"invariant"` or `"change"`.
#' @param expected_direction Expected direction for change conditions.
#' @param construct_review_status Explicit construct review status.
#' @param rationale Rationale for the expectation.
#' @param family_id Optional perturbation-family identifier.
#'
#' @return A `pair_robustness_expectation_spec` object.
#' @examples
#' pair_robustness_expectation(
#'   "condition-1", "invariant", "not_applicable", "approved",
#'   "Synthetic construct review."
#' )
#' @export
pair_robustness_expectation <- function(
  condition_id,
  expected_behavior,
  expected_direction = "not_applicable",
  construct_review_status,
  rationale,
  family_id = NULL
) {
  if (!is.character(condition_id) || !length(condition_id) || anyNA(condition_id) || any(!nzchar(condition_id))) {
    pair_contract_error("{.arg condition_id} must contain explicit identifiers.", "condition_id")
  }
  pair_assert_choice(expected_behavior, c("invariant", "change", "increase", "decrease"), "expected_behavior")
  if (expected_behavior == "increase") {
    expected_behavior <- "change"
    expected_direction <- "higher"
  } else if (expected_behavior == "decrease") {
    expected_behavior <- "change"
    expected_direction <- "lower"
  }
  pair_assert_choice(expected_direction, c("higher", "lower", "either", "not_applicable"), "expected_direction")
  if (expected_behavior == "invariant" && expected_direction != "not_applicable") {
    pair_contract_error("Invariant expectations require `expected_direction = \"not_applicable\"`.", "expected_direction")
  }
  if (expected_behavior == "change" && expected_direction == "not_applicable") {
    pair_contract_error("Change expectations require `higher`, `lower`, or `either` direction.", "expected_direction")
  }
  pair_assert_choice(
    construct_review_status,
    c("approved", "rejected", "not_reviewed"),
    "construct_review_status"
  )
  pair_assert_scalar_character(rationale, "rationale")
  pair_assert_scalar_character(family_id, "family_id", allow_null = TRUE)
  pair_new_spec(
    list(
      condition_id = condition_id,
      expected_behavior = expected_behavior,
      expected_direction = expected_direction,
      construct_review_status = construct_review_status,
      rationale = rationale,
      family_id = family_id
    ),
    "pair_robustness_expectation_spec"
  )
}

#' Register a versioned acceptance criterion
#'
#' @param id Stable criterion identifier.
#' @param module PAIR module name.
#' @param estimand Exact estimand identifier.
#' @param metric Exact metric identifier.
#' @param scope Explicit analysis scope.
#' @param operator Comparison operator.
#' @param threshold Optional threshold.
#' @param tolerance Optional tolerance.
#' @param uncertainty_rule Explicit uncertainty rule.
#' @param min_coverage Required minimum coverage.
#' @param missing_policy Explicit missing-data policy.
#' @param rationale,owner,version User-owned registration metadata.
#' @param registered_at Registration timestamp.
#' @param registration User declaration: `"predeclared"` or `"post_hoc"`.
#'
#' @return A `pair_acceptance_criterion_spec` object. It is not evaluated in M1.
#' @examples
#' pair_acceptance_criterion(
#'   id = "agreement-1", module = "agreement", estimand = "exact_agreement",
#'   metric = "exact_agreement", scope = "synthetic example", operator = ">=",
#'   threshold = 0.8, uncertainty_rule = "point_estimate", min_coverage = 0.8,
#'   missing_policy = "report_separately", rationale = "Example only",
#'   owner = "audit owner", version = "1", registered_at = "2026-01-01",
#'   registration = "predeclared"
#' )
#' @export
pair_acceptance_criterion <- function(
  id,
  module,
  estimand,
  metric,
  scope,
  operator,
  threshold = NULL,
  tolerance = NULL,
  uncertainty_rule,
  min_coverage,
  missing_policy,
  rationale,
  owner,
  version,
  registered_at,
  registration = c("predeclared", "post_hoc")
) {
  scalar_fields <- list(
    id = id, module = module, estimand = estimand, metric = metric,
    scope = scope, operator = operator, uncertainty_rule = uncertainty_rule,
    missing_policy = missing_policy, rationale = rationale, owner = owner,
    version = version
  )
  for (nm in names(scalar_fields)) {
    pair_assert_scalar_character(scalar_fields[[nm]], nm)
  }
  pair_assert_choice(
    module,
    c(
      "agreement", "differences", "stability", "robustness", "relations",
      "groups", "decisions", "generalizability"
    ),
    "module"
  )
  pair_assert_choice(operator, c(">=", ">", "<=", "<", "==", "within"), "operator")
  pair_assert_choice(
    uncertainty_rule,
    c("point_estimate", "lower_ci", "upper_ci", "confidence_interval", "equivalence_interval"),
    "uncertainty_rule"
  )
  registration <- pair_match_arg(registration, c("predeclared", "post_hoc"), "registration")
  if (is.null(threshold) && is.null(tolerance)) {
    pair_contract_error("At least one of {.arg threshold} or {.arg tolerance} is required.", "threshold")
  }
  for (nm in c("threshold", "tolerance")) {
    x <- get(nm)
    if (!is.null(x) && (!is.numeric(x) || !length(x) || anyNA(x) || any(!is.finite(x)))) {
      pair_contract_error("Criterion thresholds/tolerances must be finite numeric values.", nm)
    }
  }
  if ((operator == "within" || uncertainty_rule == "equivalence_interval") && is.null(tolerance)) {
    pair_contract_error("Within/equivalence criteria require {.arg tolerance}.", "tolerance")
  }
  pair_assert_number(min_coverage, "min_coverage", lower = 0, upper = 1)
  if (!(inherits(registered_at, c("POSIXct", "POSIXlt", "Date")) ||
        (pair_is_scalar_character(registered_at) && nzchar(registered_at)))) {
    pair_contract_error("{.arg registered_at} must be an explicit date/time value.", "registered_at")
  }
  out <- pair_new_spec(
    c(
      scalar_fields,
      list(
        threshold = threshold, tolerance = tolerance,
        min_coverage = as.double(min_coverage), registered_at = registered_at,
        registration = registration
      )
    ),
    "pair_acceptance_criterion_spec"
  )
  if (registration == "post_hoc") {
    pair_warn(
      "post_hoc_criterion",
      "Acceptance criterion {.val {id}} is recorded as post-hoc.",
      criterion_id = id
    )
  }
  out
}
