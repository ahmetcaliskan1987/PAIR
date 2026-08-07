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
  if (is.character(groups)) {
    if (!length(groups) || anyNA(groups) || any(!nzchar(groups))) {
      pair_contract_error("{.arg groups} must contain explicit variables.", "groups")
    }
    return(list(variables = unique(groups), privacy = NULL))
  }
  if (!is.list(groups) || is.null(groups$variables) ||
      !is.character(groups$variables) || !length(groups$variables) ||
      anyNA(groups$variables) || any(!nzchar(groups$variables))) {
    pair_contract_error(
      "{.arg groups} must be a character vector or a list with `variables` and optional `privacy`.",
      "groups"
    )
  }
  if (!is.null(groups$privacy) && !inherits(groups$privacy, "pair_privacy_spec")) {
    pair_contract_error("Group privacy must be defined by {.fn pair_privacy}.", "groups")
  }
  list(variables = unique(groups$variables), privacy = groups$privacy)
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
  if (length(robustness) && any(vapply(
    robustness,
    function(x) !nzchar(x$construct_review_status),
    logical(1)
  ))) {
    out <- vctrs::vec_rbind(
      out,
      tibble::tibble(
        decision = "construct_review", module = "robustness", blocking = TRUE,
        reason_code = "analysis_contract_violation",
        detail = "Robustness expectations require construct review."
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
  role <- if (is.null(reference)) "none" else reference$role
  allowed <- switch(
    role,
    none = neutral,
    comparator = neutral,
    operational_reference = c(neutral, "reference_positive", "reference_negative"),
    gold_standard = c(
      neutral, "reference_positive", "reference_negative", "sensitivity",
      "specificity", "false_positive", "false_negative"
    )
  )
  list(
    reference_role = role,
    allowed = unique(allowed),
    prohibited_without_evidence = c("bias", "fairness", "validity")
  )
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
#' @param groups Optional group variables and [pair_privacy()] policy.
#' @param external_criteria Optional inert external-criterion declaration.
#' @param facets Optional [pair_facet()] specifications.
#' @param robustness Optional [pair_robustness_expectation()] specifications.
#' @param acceptance_criteria Registered [pair_acceptance_criterion()] objects.
#' @param provenance_requirements Field-level required/recommended/not-applicable policy.
#' @param plan_status `"exploratory"` or `"confirmatory"`.
#' @param metadata Inert JSON-like metadata.
#'
#' @return A complete `pair_context` object. The incomplete context used by
#'   [audit_design()] is an explicit CLI fallback and is not produced here.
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
  facets <- pair_normalize_spec_collection(facets, "pair_facet_spec", "facets")
  robustness <- pair_normalize_spec_collection(
    robustness,
    "pair_robustness_expectation_spec",
    "robustness"
  )
  acceptance_criteria <- pair_normalize_spec_collection(
    acceptance_criteria,
    "pair_acceptance_criterion_spec",
    "acceptance_criteria"
  )
  pair_validate_metadata(metadata)
  if (!is.null(external_criteria) && !pair_is_inert_value(external_criteria)) {
    pair_contract_error("{.arg external_criteria} must be an inert declaration.", "external_criteria")
  }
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
