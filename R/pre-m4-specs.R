# Pre-M4 contract objects. These constructors freeze metadata and activation
# contracts only; they do not calculate M4 evidence.

pair_assert_timestamp <- function(x, name) {
  valid <- inherits(x, c("POSIXct", "POSIXlt", "Date")) ||
    (pair_is_scalar_character(x) && nzchar(x))
  if (!valid) {
    pair_contract_error(
      "{.arg {name}} must be an explicit date/time value.",
      name
    )
  }
  invisible(x)
}

#' Register an external criterion
#'
#' `pair_criterion()` records a criterion's observable contract. It does not
#' establish criterion validity or gold-standard status.
#'
#' @param criterion_id Stable criterion identifier.
#' @param unit Criterion observation unit, `"response"` or `"person"`.
#' @param scale A validated [pair_scale()] specification.
#' @param expected_direction Expected association direction.
#' @param timing Declared temporal relation to the target score.
#' @param source Source identity.
#' @param provenance Inert source provenance.
#' @param independence_status Declared source independence status.
#' @param independence_rationale Rationale for the independence declaration.
#' @param construct_rationale Construct-alignment rationale.
#' @param version Criterion-definition version.
#' @param aggregation Optional target [pair_aggregation()] contract. Person-unit
#'   criteria require a person-unit aggregation contract.
#' @param target_relation Whether the criterion is external, partially derived,
#'   algebraically derived from the target, or unknown.
#' @param metadata Inert metadata.
#'
#' @return A validated `pair_criterion_spec` object.
#' @examples
#' pair_criterion(
#'   "criterion-1", "response", pair_scale("continuous"), "higher",
#'   "before_target", "synthetic external source", list(id = "source-1"),
#'   "independent", "Independent collection.", "Related construct.", "1"
#' )
#' @export
pair_criterion <- function(
  criterion_id,
  unit,
  scale,
  expected_direction = c("unspecified", "higher", "lower"),
  timing,
  source,
  provenance,
  independence_status = c("independent", "partially_independent", "not_independent", "unknown"),
  independence_rationale,
  construct_rationale,
  version,
  aggregation = NULL,
  target_relation = c("independent_source", "partially_derived", "algebraic_derivative", "unknown"),
  metadata = list()
) {
  pair_assert_scalar_character(criterion_id, "criterion_id")
  pair_assert_choice(unit, c("response", "person"), "unit")
  if (!inherits(scale, "pair_scale_spec")) {
    pair_contract_error("{.arg scale} must be created by {.fn pair_scale}.", "scale")
  }
  expected_direction <- pair_match_arg(
    expected_direction, c("unspecified", "higher", "lower"), "expected_direction"
  )
  pair_assert_choice(
    timing,
    c("before_target", "concurrent", "after_target", "historical", "other"),
    "timing"
  )
  pair_assert_scalar_character(source, "source")
  pair_validate_metadata(provenance, "provenance")
  independence_status <- pair_match_arg(
    independence_status,
    c("independent", "partially_independent", "not_independent", "unknown"),
    "independence_status"
  )
  pair_assert_scalar_character(independence_rationale, "independence_rationale")
  pair_assert_scalar_character(construct_rationale, "construct_rationale")
  pair_assert_scalar_character(version, "version")
  target_relation <- pair_match_arg(
    target_relation,
    c("independent_source", "partially_derived", "algebraic_derivative", "unknown"),
    "target_relation"
  )
  if (!is.null(aggregation) && !inherits(aggregation, "pair_aggregation_spec")) {
    pair_contract_error("{.arg aggregation} must be created by {.fn pair_aggregation}.", "aggregation")
  }
  if (unit == "person" && (is.null(aggregation) || aggregation$unit != "person")) {
    pair_contract_error("Person-unit criteria require a person-unit target aggregation contract.", "aggregation")
  }
  if (unit == "response" && !is.null(aggregation) && aggregation$unit != "response") {
    pair_contract_error("Response-unit criteria cannot use person-unit target aggregation.", "aggregation")
  }
  pair_validate_metadata(metadata)
  pair_new_spec(
    list(
      criterion_id = criterion_id,
      unit = unit,
      scale = scale,
      positive_category = scale$positive_category,
      expected_direction = expected_direction,
      timing = timing,
      source = source,
      provenance = provenance,
      independence_status = independence_status,
      independence_rationale = independence_rationale,
      construct_rationale = construct_rationale,
      version = version,
      aggregation = aggregation,
      target_relation = target_relation,
      metadata = metadata
    ),
    "pair_criterion_spec"
  )
}

#' Declare an authorized group-diagnostics variable
#'
#' PAIR records the user's declaration and provenance; it does not grant legal
#' or ethical authorization.
#'
#' @param variable Canonical persons-table group variable.
#' @param purpose Declared diagnostic purpose.
#' @param reference_level Predeclared reference group.
#' @param use_authorized User attestation that this use is authorized.
#' @param authorization_basis Basis for the attestation.
#' @param authorization_provenance Inert authorization provenance.
#' @param metadata Inert metadata.
#'
#' @return A validated `pair_group_spec` object.
#' @examples
#' pair_group("group", "Synthetic review", "A", TRUE, "Example authorization",
#'   list(protocol_id = "synthetic-groups-v1"))
#' @export
pair_group <- function(
  variable,
  purpose,
  reference_level,
  use_authorized,
  authorization_basis,
  authorization_provenance,
  metadata = list()
) {
  pair_assert_scalar_character(variable, "variable")
  pair_assert_scalar_character(purpose, "purpose")
  pair_assert_scalar_character(reference_level, "reference_level")
  pair_assert_flag(use_authorized, "use_authorized")
  pair_assert_scalar_character(authorization_basis, "authorization_basis")
  pair_validate_metadata(authorization_provenance, "authorization_provenance")
  pair_validate_metadata(metadata)
  pair_new_spec(
    list(
      group_id = variable,
      variable = variable,
      purpose = purpose,
      reference_level = reference_level,
      use_authorized = use_authorized,
      authorization_basis = authorization_basis,
      authorization_provenance = authorization_provenance,
      metadata = metadata
    ),
    "pair_group_spec"
  )
}

#' Register a predeclared decision cut sweep
#'
#' @param values Explicit finite cut values. PAIR never optimizes or selects a cut.
#' @param rationale,owner,source Registration metadata.
#' @param registered_at Registration timestamp.
#' @param version Sweep-definition version.
#' @param registration Must be `"predeclared"` for production eligibility.
#' @param provenance Inert provenance.
#'
#' @return A validated `pair_cut_sweep_spec` object.
#' @examples
#' pair_cut_sweep(c(2, 3), "Sensitivity analysis", "audit owner", "protocol",
#'   "2026-01-01", "1")
#' @export
pair_cut_sweep <- function(
  values,
  rationale,
  owner,
  source,
  registered_at,
  version,
  registration = c("predeclared", "post_hoc"),
  provenance = list()
) {
  if (!is.numeric(values) || !length(values) || anyNA(values) ||
      any(!is.finite(values)) || is.unsorted(values, strictly = TRUE)) {
    pair_contract_error("{.arg values} must be unique, increasing finite cuts.", "values")
  }
  for (nm in c("rationale", "owner", "source", "version")) {
    pair_assert_scalar_character(get(nm), nm)
  }
  pair_assert_timestamp(registered_at, "registered_at")
  registration <- pair_match_arg(registration, c("predeclared", "post_hoc"), "registration")
  pair_validate_metadata(provenance, "provenance")
  pair_new_spec(
    list(
      values = as.double(values),
      range = range(as.double(values)),
      spacing = if (length(values) < 2L) NA_real_ else {
        increments <- diff(values)
        if (length(unique(increments)) == 1L) increments[[1L]] else NA_real_
      },
      rationale = rationale,
      owner = owner,
      source = source,
      registered_at = registered_at,
      registration = registration,
      version = version,
      provenance = provenance,
      analysis_label = "predeclared_sensitivity_analysis",
      optimization_permitted = FALSE
    ),
    "pair_cut_sweep_spec"
  )
}

#' Record structural evidence for a declared gold-standard reference
#'
#' This constructor checks completeness only. It does not certify scientific
#' criterion validity or gold-standard quality.
#'
#' @param criterion_id,source_identity Criterion and source identity.
#' @param evidence_provenance Inert evidence provenance.
#' @param independence_status Declared independence status.
#' @param independence_rationale Rationale for the declaration.
#' @param timing_relation,timing_rationale Timing declaration and rationale.
#' @param construct_alignment_rationale Construct-alignment rationale.
#' @param positive_class,positive_class_source Positive-class declaration.
#' @param version Evidence version.
#' @param metadata Inert evidence metadata.
#'
#' @return A validated `pair_criterion_evidence_spec` object.
#' @examples
#' pair_criterion_evidence(
#'   "criterion-1", "synthetic source", list(id = "evidence-1"),
#'   "independent", "Independent source.", "before_target", "Collected earlier.",
#'   "Aligned construct.", "pass", "registered protocol", "1"
#' )
#' @export
pair_criterion_evidence <- function(
  criterion_id,
  source_identity,
  evidence_provenance,
  independence_status = c("independent", "partially_independent", "not_independent", "unknown"),
  independence_rationale,
  timing_relation = c("before_target", "concurrent", "after_target", "historical", "other"),
  timing_rationale,
  construct_alignment_rationale,
  positive_class,
  positive_class_source,
  version,
  metadata = list()
) {
  pair_assert_scalar_character(criterion_id, "criterion_id")
  pair_assert_scalar_character(source_identity, "source_identity")
  pair_validate_metadata(evidence_provenance, "evidence_provenance")
  independence_status <- pair_match_arg(
    independence_status,
    c("independent", "partially_independent", "not_independent", "unknown"),
    "independence_status"
  )
  pair_assert_scalar_character(independence_rationale, "independence_rationale")
  timing_relation <- pair_match_arg(
    timing_relation,
    c("before_target", "concurrent", "after_target", "historical", "other"),
    "timing_relation"
  )
  for (nm in c(
    "timing_rationale", "construct_alignment_rationale", "positive_class",
    "positive_class_source", "version"
  )) {
    pair_assert_scalar_character(get(nm), nm)
  }
  pair_validate_metadata(metadata)
  pair_new_spec(
    list(
      criterion_id = criterion_id,
      source_identity = source_identity,
      evidence_provenance = evidence_provenance,
      independence_status = independence_status,
      independence_rationale = independence_rationale,
      timing_relation = timing_relation,
      timing_rationale = timing_rationale,
      construct_alignment_rationale = construct_alignment_rationale,
      positive_class = positive_class,
      positive_class_source = positive_class_source,
      version = version,
      metadata = metadata,
      validation_scope = "structural_completeness_only"
    ),
    "pair_criterion_evidence_spec"
  )
}

pair_validate_cut_sweep_request <- function(policy, requested) {
  if (!inherits(policy, "pair_decision_policy_spec")) {
    pair_contract_error("Cut-sweep validation requires a decision policy.", "policy")
  }
  if (is.null(requested)) return(invisible(NULL))
  if (!is.numeric(requested) || anyNA(requested) || any(!is.finite(requested))) {
    pair_contract_error("Requested cut sweep must contain finite numeric cuts.", "cut_sweep")
  }
  if (is.null(policy$cut_sweep) || policy$cut_sweep$registration != "predeclared") {
    pair_abort(
      "cut_sweep_not_registered",
      "A non-null cut sweep requires a predeclared registered policy sweep.",
      field = "cut_sweep"
    )
  }
  if (!all(requested %in% policy$cut_sweep$values)) {
    pair_abort(
      "cut_sweep_not_registered",
      "Requested cut values must be a subset of the registered sweep.",
      field = "cut_sweep",
      requested = requested,
      registered = policy$cut_sweep$values
    )
  }
  invisible(as.double(requested))
}
