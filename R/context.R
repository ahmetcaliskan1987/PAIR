pair_default_provenance_requirements <- function() {
  tibble::tibble(
    field = c(
      "provider", "model_id", "model_version", "interface",
      "prompt_id", "prompt_version", "rubric_id", "rubric_version",
      "temperature", "top_p", "seed", "retry_policy", "parsing_policy",
      "fallback_policy", "scored_at", "batch_id", "preprocessing_version"
    ),
    requirement = c(
      rep("recommended", 17L)
    )
  )
}

pair_normalize_provenance_requirements <- function(x) {
  if (is.null(x)) {
    return(pair_default_provenance_requirements())
  }
  allowed <- c("required", "recommended", "not_applicable")
  if (is.list(x) && !is.data.frame(x)) {
    if (is.null(names(x)) || any(!nzchar(names(x)))) {
      pair_contract_error("Provenance requirements must be named by field.", "provenance_requirements")
    }
    x <- tibble::tibble(field = names(x), requirement = unlist(x, use.names = FALSE))
  }
  if (!is.data.frame(x) || !all(c("field", "requirement") %in% names(x))) {
    pair_contract_error(
      "{.arg provenance_requirements} must map fields to required/recommended/not_applicable.",
      "provenance_requirements"
    )
  }
  out <- tibble::as_tibble(x)[, c("field", "requirement")]
  if (!is.character(out$field) || !is.character(out$requirement) ||
      anyNA(out$field) || anyNA(out$requirement) || any(!nzchar(out$field)) ||
      anyDuplicated(out$field) || any(!out$requirement %in% allowed)) {
    pair_contract_error("Invalid provenance requirement declaration.", "provenance_requirements")
  }
  out[order(out$field, method = "radix"), , drop = FALSE]
}

pair_normalize_groups <- function(groups) {
  if (is.null(groups)) {
    return(NULL)
  }
  if (inherits(groups, "pair_group_spec")) {
    return(list(specs = list(groups), privacy = NULL))
  }
  if (is.list(groups) && length(groups) &&
      all(vapply(groups, inherits, logical(1), what = "pair_group_spec"))) {
    return(list(specs = groups, privacy = NULL))
  }
  if (!is.list(groups) || is.null(groups$specs)) {
    pair_contract_error(
      "{.arg groups} must contain validated `pair_group_spec` objects and optional `privacy`.",
      "groups"
    )
  }
  specs <- pair_normalize_spec_collection(groups$specs, "pair_group_spec", "groups$specs")
  if (!length(specs)) {
    pair_contract_error("At least one validated group specification is required.", "groups")
  }
  ids <- vapply(specs, `[[`, character(1), "group_id")
  if (anyDuplicated(ids)) {
    pair_contract_error("Group specification identifiers must be unique.", "groups")
  }
  if (!is.null(groups$privacy) && !inherits(groups$privacy, "pair_privacy_spec")) {
    pair_contract_error("Group privacy must be defined by {.fn pair_privacy}.", "groups")
  }
  list(specs = specs, privacy = groups$privacy)
}

pair_normalize_spec_collection <- function(x, class, name) {
  if (is.null(x)) {
    return(list())
  }
  if (inherits(x, class)) {
    return(list(x))
  }
  if (!is.list(x) || !all(vapply(x, inherits, logical(1), what = class))) {
    pair_contract_error("{.arg {name}} must contain validated {.cls {class}} objects.", name)
  }
  x
}

pair_context_unresolved <- function(groups, external_criteria, facets, robustness) {
  out <- tibble::tibble(
    decision = character(), module = character(), blocking = logical(),
    reason_code = character(), detail = character()
  )
  if (!is.null(groups) && is.null(groups$privacy)) {
    out <- vctrs::vec_rbind(
      out,
      tibble::tibble(
        decision = "group_privacy_policy", module = "groups", blocking = TRUE,
        reason_code = "privacy_policy_required",
        detail = "Group variables were declared without a disclosure-control policy."
      )
    )
  }
  if (!is.null(groups) && any(!vapply(groups$specs, `[[`, logical(1), "use_authorized"))) {
    unauthorized <- vapply(
      groups$specs[!vapply(groups$specs, `[[`, logical(1), "use_authorized")],
      `[[`, character(1), "group_id"
    )
    out <- vctrs::vec_rbind(
      out,
      tibble::tibble(
        decision = paste0("group_authorization:", unauthorized), module = "groups", blocking = TRUE,
        reason_code = "analysis_contract_violation",
        detail = "PAIR records authorization attestations but cannot grant authorization; unauthorized group use is blocked."
      )
    )
  }
  if (length(facets) && any(!vapply(facets, function(x) nzchar(x$universe), logical(1)))) {
    out <- vctrs::vec_rbind(
      out,
      tibble::tibble(
        decision = "facet_universe", module = "generalizability", blocking = TRUE,
        reason_code = "analysis_contract_violation",
        detail = "Every facet needs an explicit universe declaration."
      )
    )
  }
  if (!is.null(external_criteria) && !length(external_criteria)) {
    out <- vctrs::vec_rbind(
      out,
      tibble::tibble(
        decision = "external_criteria", module = "relations", blocking = TRUE,
        reason_code = "analysis_contract_violation",
        detail = "External criteria were declared without a criterion definition."
      )
    )
  }
  if (length(external_criteria)) {
    leakage <- vapply(
      external_criteria,
      function(x) x$target_relation == "algebraic_derivative",
      logical(1)
    )
    if (any(leakage)) {
      out <- vctrs::vec_rbind(
        out,
        tibble::tibble(
          decision = paste0(
            "criterion_target_leakage:",
            vapply(external_criteria[leakage], `[[`, character(1), "criterion_id")
          ),
          module = "relations", blocking = TRUE,
          reason_code = "criterion_target_leakage",
          detail = "An algebraic derivative of the audited target cannot serve as external relational evidence."
        )
      )
    }
  }
  if (length(robustness) && any(vapply(
    robustness,
    function(x) x$construct_review_status != "approved",
    logical(1)
  ))) {
    out <- vctrs::vec_rbind(
      out,
      tibble::tibble(
        decision = "construct_review", module = "robustness", blocking = TRUE,
        reason_code = "analysis_contract_violation",
        detail = "Only a pre-existing approved construct review makes a robustness expectation eligible."
      )
    )
  }
  out
}

pair_allowed_terminology <- function(reference) {
  neutral <- c(
    "agreement", "difference", "discordance", "source_positive",
    "source_negative", "expected_change_detection_rate", "direction_compliance"
  )
  gold_terms <- c(
    "sensitivity", "specificity", "accuracy", "ppv", "npv",
    "false_positive", "false_negative", "false_positive_rate",
    "false_negative_rate", "criterion_sensitivity", "criterion_specificity",
    "criterion_accuracy", "criterion_ppv", "criterion_npv",
    "criterion_false_positive_rate", "criterion_false_negative_rate"
  )
  role <- if (is.null(reference)) "none" else reference$role
  allowed <- switch(
    role,
    none = neutral,
    comparator = neutral,
    operational_reference = c(neutral, "reference_positive", "reference_negative"),
    gold_standard = c(neutral, "reference_positive", "reference_negative")
  )
  list(
    reference_role = role,
    allowed = unique(allowed),
    conditionally_allowed = if (identical(role, "gold_standard")) gold_terms else character(),
    prohibited_without_evidence = c(
      "bias", "fairness", "validity", "sensitivity", "specificity",
      "accuracy", "ppv", "npv", "false_positive", "false_negative",
      "false_positive_rate", "false_negative_rate"
    ),
    classification_design_required = identical(role, "gold_standard"),
    evidence_validation_scope = if (identical(role, "gold_standard")) {
      "structural_completeness_only"
    } else {
      "not_applicable"
    }
  )
}

pair_gold_terminology_available <- function(context, classification_design = FALSE) {
  if (!inherits(context, "pair_context")) return(FALSE)
  evidence <- if (is.null(context$reference)) NULL else context$reference$criterion_evidence
  identical(context$reference$role, "gold_standard") &&
    inherits(evidence, "pair_criterion_evidence_spec") &&
    nzchar(evidence$positive_class) &&
    isTRUE(classification_design)
}

pair_analysis_terminology <- function(context, classification_design = FALSE) {
  if (!inherits(context, "pair_context")) {
    pair_contract_error("Analysis terminology requires a validated context.", "context")
  }
  terms <- context$allowed_terminology$allowed
  if (pair_gold_terminology_available(context, classification_design)) {
    terms <- unique(c(terms, context$allowed_terminology$conditionally_allowed))
  }
  terms
}

pair_validate_criterion_selection <- function(criteria, criterion_ids = NULL) {
  if (!is.list(criteria) ||
      !all(vapply(criteria, inherits, logical(1), what = "pair_criterion_spec"))) {
    pair_contract_error("Criterion selection requires validated specifications.", "criteria")
  }
  if (!is.null(criterion_ids)) {
    selected <- vapply(criteria, `[[`, character(1), "criterion_id") %in% criterion_ids
    criteria <- criteria[selected]
  }
  if (!length(criteria)) {
    pair_contract_error("Criterion selection cannot be empty.", "criteria")
  }
  units <- unique(vapply(criteria, `[[`, character(1), "unit"))
  aggregation_ids <- unique(vapply(criteria, function(x) {
    if (is.null(x$aggregation)) "none" else pair_fingerprint_object("PAIR-criterion-aggregation", x$aggregation)
  }, character(1)))
  if (length(units) != 1L || length(aggregation_ids) != 1L) {
    pair_abort(
      "criterion_unit_mismatch",
      "Criteria selected in one relations call must share one unit and target aggregation contract.",
      criterion_ids = vapply(criteria, `[[`, character(1), "criterion_id"),
      units = units
    )
  }
  invisible(criteria)
}

pair_new_context <- function(fields, status = c("complete", "incomplete")) {
  status <- match.arg(status)
  fields$schema_version <- pair_contract_version("context_schema")
  fields$status <- status
  fields$context_id <- NULL
  fields <- fields[c(
    "schema_version", "status", setdiff(names(fields), c("schema_version", "status"))
  )]
  context_id <- paste0("ctx_", pair_fingerprint_object("PAIR-context", fields))
  fields$context_id <- context_id
  fields <- fields[c("context_id", setdiff(names(fields), "context_id"))]
  structure(fields, class = "pair_context")
}

#' Declare the interpretation and governance context for an audit
#'
#' @param purpose,construct,population,intended_use Explicit audit declarations.
#' @param stakes One of `"low"`, `"moderate"`, or `"high"`.
#' @param ai_role One of `"research"`, `"quality_assurance"`, `"second_rater"`,
#'   `"primary"`, or `"sole"`.
#' @param scale A validated [pair_scale()] specification.
#' @param reference Optional [pair_reference()] specification.
#' @param aggregation Optional [pair_aggregation()] policy.
#' @param decision_policy Optional [pair_decision_policy()] policy.
#' @param groups Optional validated [pair_group()] specifications and
#'   [pair_privacy()] policy.
#' @param external_criteria Optional validated [pair_criterion()] specifications.
#' @param facets Optional [pair_facet()] specifications.
#' @param robustness Optional [pair_robustness_expectation()] specifications.
#' @param acceptance_criteria Registered [pair_acceptance_criterion()] objects.
#' @param provenance_requirements Field-level required/recommended/not-applicable policy.
#' @param plan_status `"exploratory"` or `"confirmatory"`.
#' @param metadata Inert JSON-like metadata.
#'
#' @return A complete `pair_context` object. The incomplete context used by
#'   [audit_design()] is an explicit CLI fallback and is not produced here.
#' @examples
#' audit_context(
#'   "Synthetic audit", "synthetic construct", "synthetic population",
#'   "documentation", "low", "research", pair_scale("continuous")
#' )
#' @export
audit_context <- function(
  purpose,
  construct,
  population,
  intended_use,
  stakes,
  ai_role,
  scale,
  reference = NULL,
  aggregation = NULL,
  decision_policy = NULL,
  groups = NULL,
  external_criteria = NULL,
  facets = NULL,
  robustness = NULL,
  acceptance_criteria = list(),
  provenance_requirements = NULL,
  plan_status = c("exploratory", "confirmatory"),
  metadata = list()
) {
  for (nm in c("purpose", "construct", "population", "intended_use")) {
    pair_assert_scalar_character(get(nm), nm)
  }
  pair_assert_choice(stakes, c("low", "moderate", "high"), "stakes")
  pair_assert_choice(
    ai_role,
    c("research", "quality_assurance", "second_rater", "primary", "sole"),
    "ai_role"
  )
  if (!inherits(scale, "pair_scale_spec")) {
    pair_contract_error("{.arg scale} must be created by {.fn pair_scale}.", "scale")
  }
  if (!is.null(reference) && !inherits(reference, "pair_reference_spec")) {
    pair_contract_error("{.arg reference} must be created by {.fn pair_reference}.", "reference")
  }
  if (!is.null(aggregation) && !inherits(aggregation, "pair_aggregation_spec")) {
    pair_contract_error("{.arg aggregation} must be created by {.fn pair_aggregation}.", "aggregation")
  }
  if (!is.null(decision_policy) && !inherits(decision_policy, "pair_decision_policy_spec")) {
    pair_contract_error(
      "{.arg decision_policy} must be created by {.fn pair_decision_policy}.",
      "decision_policy"
    )
  }
  plan_status <- pair_match_arg(plan_status, c("exploratory", "confirmatory"), "plan_status")
  groups <- pair_normalize_groups(groups)
  if (!is.null(external_criteria)) {
    external_criteria <- pair_normalize_spec_collection(
      external_criteria,
      "pair_criterion_spec",
      "external_criteria"
    )
  }
  facets <- pair_normalize_spec_collection(facets, "pair_facet_spec", "facets")
  robustness <- pair_normalize_spec_collection(
    robustness,
    "pair_robustness_expectation_spec",
    "robustness"
  )
  if (!is.null(external_criteria)) {
    criterion_ids <- vapply(external_criteria, `[[`, character(1), "criterion_id")
    if (anyDuplicated(criterion_ids)) {
      pair_contract_error("External criterion identifiers must be unique.", "external_criteria")
    }
  }
  robustness_ids <- unique(unlist(lapply(robustness, `[[`, "condition_id"), use.names = FALSE))
  n_robustness_ids <- sum(lengths(lapply(robustness, `[[`, "condition_id")))
  if (length(robustness_ids) != n_robustness_ids) {
    pair_contract_error("Robustness condition identifiers must be unique across specifications.", "robustness")
  }
  acceptance_criteria <- pair_normalize_spec_collection(
    acceptance_criteria,
    "pair_acceptance_criterion_spec",
    "acceptance_criteria"
  )
  pair_validate_metadata(metadata)
  provenance_requirements <- pair_normalize_provenance_requirements(provenance_requirements)
  unresolved <- pair_context_unresolved(groups, external_criteria, facets, robustness)
  issues <- pair_issue_table()
  if (stakes == "high" && ai_role %in% c("primary", "sole")) {
    issues <- pair_bind_issues(
      issues,
      pair_issue(
        "high_stakes_ai_role", "context", module = "context",
        message = "A high-stakes primary/sole AI role requires explicit governance review."
      )
    )
  }
  if (nrow(unresolved)) {
    issues <- pair_bind_issues(
      issues,
      pair_issue(
        "context_unresolved", "context", module = "context",
        entity_ids = unresolved$decision,
        message = "The context contains module-specific unresolved decisions."
      )
    )
  }

  out <- pair_new_context(
    list(
      purpose = purpose,
      construct = construct,
      population = population,
      intended_use = intended_use,
      stakes = stakes,
      ai_role = ai_role,
      scale = scale,
      reference = reference,
      aggregation = aggregation,
      decision_policy = decision_policy,
      groups = groups,
      external_criteria = external_criteria,
      facets = facets,
      robustness = robustness,
      acceptance_criteria = acceptance_criteria,
      provenance_requirements = provenance_requirements,
      plan_status = plan_status,
      allowed_terminology = pair_allowed_terminology(reference),
      unresolved = unresolved,
      issues = issues,
      metadata = metadata
    ),
    status = "complete"
  )
  pair_signal_issues(issues, strict = FALSE)
  out
}

pair_incomplete_context <- function(scale) {
  pair_new_context(
    list(
      purpose = NA_character_, construct = NA_character_, population = NA_character_,
      intended_use = NA_character_, stakes = NA_character_, ai_role = NA_character_,
      scale = scale, reference = NULL, aggregation = NULL, decision_policy = NULL,
      groups = NULL, external_criteria = NULL, facets = list(), robustness = list(),
      acceptance_criteria = list(),
      provenance_requirements = pair_default_provenance_requirements(),
      plan_status = "exploratory",
      allowed_terminology = pair_allowed_terminology(NULL),
      unresolved = tibble::tibble(
        decision = "audit_context", module = "all", blocking = FALSE,
        reason_code = "context_incomplete",
        detail = "CLI fallback context: interpretation and governance declarations are incomplete."
      ),
      issues = pair_issue(
        "context_incomplete", "context", module = "all",
        message = "No audit context was supplied; a persistent incomplete CLI context was created."
      ),
      metadata = list(origin = "audit_design_cli_fallback")
    ),
    status = "incomplete"
  )
}

#' @export
print.pair_context <- function(x, ...) {
  cat("<pair_context>", x$status, "\n")
  cat("  id: ", x$context_id, "\n", sep = "")
  cat("  scale: ", x$scale$type, "\n", sep = "")
  cat("  unresolved: ", nrow(x$unresolved), "\n", sep = "")
  invisible(x)
}
