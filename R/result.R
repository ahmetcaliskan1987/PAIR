pair_safe_call <- function(call) {
  if (is.null(call)) return(NA_character_)
  if (is.character(call) && length(call) == 1L) return(call)
  paste(deparse(call, width.cutoff = 500L), collapse = " ")
}

pair_context_snapshot <- function(context) {
  list(
    context_id = context$context_id,
    status = context$status,
    purpose = context$purpose,
    construct = context$construct,
    population = context$population,
    intended_use = context$intended_use,
    stakes = context$stakes,
    ai_role = context$ai_role,
    scale = context$scale,
    reference = pair_reference_policy_snapshot(NULL, context),
    aggregation = context$aggregation,
    decision_policy = context$decision_policy,
    groups = context$groups,
    external_criteria = context$external_criteria,
    robustness = context$robustness,
    acceptance_criteria = context$acceptance_criteria,
    allowed_terminology = context$allowed_terminology,
    plan_status = context$plan_status,
    unresolved = context$unresolved,
    provenance_requirements = context$provenance_requirements
  )
}

pair_design_snapshot <- function(design, plan, estimates) {
  list(
    design_id = design$design_id,
    data_fingerprint = design$data_fingerprint,
    scale = design$scale,
    counts = design$inventory,
    n_units = stats::setNames(estimates$n_units, estimates$estimand_id),
    n_pairs = stats::setNames(estimates$n_pairs, estimates$estimand_id),
    n_clusters = stats::setNames(estimates$n_clusters, estimates$estimand_id),
    cluster_definition = stats::setNames(estimates$cluster_definition, estimates$estimand_id),
    aggregation = plan$aggregation,
    pair_coverage = design$coverage,
    dependency = design$dependency
  )
}

pair_normalize_assumptions <- function(assumptions) {
  prototype <- pair_result_schema()$table_prototypes$assumptions
  if (is.null(assumptions)) return(prototype)
  required <- names(prototype)
  if (!is.data.frame(assumptions) || !all(required %in% names(assumptions))) {
    pair_contract_error("Diagnostics assumptions do not satisfy the result contract.", "assumptions")
  }
  out <- tibble::as_tibble(assumptions)[, required]
  if (any(!out$status %in% pair_result_schema()$assumption_status)) {
    pair_contract_error("Unknown assumption status.", "assumptions")
  }
  out
}

pair_normalize_diagnostics <- function(diagnostics) {
  if (is.null(diagnostics)) diagnostics <- list()
  if (!is.list(diagnostics) || is.data.frame(diagnostics)) {
    pair_contract_error("Diagnostics must be a named list of tables.", "diagnostics")
  }
  diagnostics$assumptions <- pair_normalize_assumptions(diagnostics$assumptions)
  diagnostics <- diagnostics[c("assumptions", setdiff(names(diagnostics), "assumptions"))]
  diagnostics
}

pair_normalize_estimates <- function(estimates, methods) {
  required <- names(pair_result_schema()$table_prototypes$estimates)
  if (!is.data.frame(estimates) || !all(required %in% names(estimates))) {
    pair_contract_error("Estimates do not satisfy the common result schema.", "estimates")
  }
  out <- tibble::as_tibble(estimates)[, required]
  if (!nrow(out) || anyNA(out$estimand_id) || anyDuplicated(out$estimand_id)) {
    pair_contract_error("Result estimand IDs must be non-missing and unique.", "estimates")
  }
  if (!all(out$status %in% pair_result_schema()$estimate_status)) {
    pair_contract_error("Unknown estimate status.", "estimates")
  }
  noncomplete <- out$status != "complete"
  if (any(noncomplete & is.na(out$reason_code))) {
    pair_contract_error("Every non-complete estimate requires a reason code.", "reason_code")
  }
  privacy <- out$status == "suppressed"
  if (any(privacy & out$reason_code != "privacy_suppression")) {
    pair_contract_error("Suppressed estimates require the privacy_suppression reason.", "reason_code")
  }
  protected_columns <- c(
    "estimate", "std_error", "conf_low", "conf_high",
    "n_units", "n_pairs", "n_clusters"
  )
  if (any(privacy) && any(vapply(out[privacy, protected_columns, drop = FALSE], function(x) {
    any(!is.na(x))
  }, logical(1)))) {
    pair_contract_error(
      "Suppressed estimates must redact estimates, uncertainty, and sensitive denominators.",
      "estimates"
    )
  }
  if (any(!privacy & out$reason_code == "privacy_suppression", na.rm = TRUE)) {
    pair_contract_error("Privacy suppression reason is reserved for suppressed estimates.", "reason_code")
  }
  estimability_reasons <- out$reason_code[!is.na(out$reason_code) & !privacy]
  if (length(estimability_reasons)) {
    invisible(lapply(estimability_reasons, pair_assert_estimability_reason))
  }
  if (!all(out$method_id %in% methods$method_id)) {
    pair_contract_error("Estimate method IDs must resolve in provenance methods.", "method_id")
  }
  out[pair_order_utf8(out$estimand_id), , drop = FALSE]
}

pair_normalize_result_issues <- function(issues) {
  required <- names(pair_result_schema()$table_prototypes$issues)
  if (is.null(issues)) return(pair_issue_table())
  if (!is.data.frame(issues) || !all(required %in% names(issues))) {
    pair_contract_error("Issues do not satisfy the common result schema.", "issues")
  }
  out <- tibble::as_tibble(issues)[, required]
  if (nrow(out) && any(!out$code %in% pair_condition_registry()$code)) {
    pair_contract_error("Result issues contain an unregistered condition code.", "issues")
  }
  if (nrow(out) && any(!out$severity %in% c("warning", "info"))) {
    pair_contract_error("Errors cannot be stored as result issues.", "issues")
  }
  out
}

pair_result_status <- function(estimates, estimands) {
  primary_ids <- estimands$estimand_id[estimands$primary]
  required_ids <- estimands$estimand_id[estimands$required]
  primary <- estimates[match(primary_ids, estimates$estimand_id), , drop = FALSE]
  required <- estimates[match(required_ids, estimates$estimand_id), , drop = FALSE]
  point_available <- is.finite(primary$estimate) & !is.na(primary$estimate) &
    primary$status %in% c("complete", "estimate_only")
  if (!length(point_available) || !any(point_available)) {
    reasons <- primary$reason_code[!is.na(primary$reason_code)]
    reason <- if (length(reasons)) reasons[[1L]] else "insufficient_units"
    return(list(status = "not_estimable", reason_code = reason))
  }
  incomplete <- required$status != "complete"
  if (any(incomplete)) {
    reason <- required$reason_code[which(incomplete)][[1L]]
    return(list(status = "partial", reason_code = reason))
  }
  list(status = "complete", reason_code = NA_character_)
}

pair_analysis_identity <- function(design, plan, methods) {
  paste0("analysis_", pair_fingerprint_object(
    "PAIR-analysis",
    list(
      design_id = design$design_id,
      plan_id = plan$plan_id,
      estimand_contract = pair_contract_version("estimand_contract"),
      backend_registry = pair_contract_version("backend_registry"),
      methods = methods[, c("method_id", "backend_id", "backend_version", "backend_parameters")]
    )
  ))
}

pair_assert_no_canonical_data <- function(result) {
  contains <- function(x) {
    if (inherits(x, "pair_data")) return(TRUE)
    if (!is.list(x)) return(FALSE)
    any(vapply(x, contains, logical(1)))
  }
  if (contains(result)) {
    pair_contract_error("A pair_result cannot contain canonical student data.", "result")
  }
  invisible(result)
}

pair_new_result <- function(
  design,
  plan,
  estimates,
  diagnostics,
  missingness,
  acceptance_evaluation,
  issues,
  evidence_claim,
  bootstrap,
  privacy_ledger = NULL,
  call = NULL,
  analysis_class = NULL
) {
  if (!inherits(design, "pair_design") || !inherits(plan, "pair_analysis_plan")) {
    pair_contract_error("Result assembly requires a validated design and analysis plan.")
  }
  if (is.data.frame(estimates) && "status" %in% names(estimates) &&
      any(estimates$status == "suppressed") && is.null(privacy_ledger)) {
    pair_contract_error("Suppressed estimates require the authoritative privacy ledger.", "privacy_ledger")
  }
  if (!identical(design$design_id, plan$design_id)) {
    pair_contract_error("Analysis plan and design identities do not match.", "design")
  }
  methods <- pair_normalize_methods(plan$methods)
  estimates <- pair_normalize_estimates(estimates, methods)
  diagnostics <- pair_normalize_diagnostics(diagnostics)
  issues <- pair_normalize_result_issues(issues)
  if (!is.data.frame(missingness)) {
    pair_contract_error("Missingness must be an estimand-specific table.", "missingness")
  }
  if (!"estimand_id" %in% names(missingness) || anyNA(missingness$estimand_id) ||
      anyDuplicated(missingness$estimand_id) ||
      !setequal(missingness$estimand_id, estimates$estimand_id)) {
    pair_contract_error("Missingness requires one row for every result estimand.", "missingness")
  }
  if (!is.data.frame(acceptance_evaluation) ||
      !identical(names(acceptance_evaluation), names(pair_acceptance_table()))) {
    pair_contract_error("Acceptance evaluation does not satisfy the result schema.", "acceptance_evaluation")
  }
  if (nrow(acceptance_evaluation) &&
      (anyDuplicated(acceptance_evaluation$criterion_id) ||
       any(!acceptance_evaluation$verdict %in% pair_result_schema()$acceptance_status))) {
    pair_contract_error("Acceptance rows contain duplicate criteria or invalid verdicts.", "acceptance_evaluation")
  }
  if (!is.list(evidence_claim) ||
      !all(c("supported", "unsupported", "interpretation_limits") %in% names(evidence_claim))) {
    pair_contract_error("Evidence claim requires supported, unsupported, and interpretation_limits.", "evidence_claim")
  }
  state <- pair_result_status(estimates, plan$estimands)
  analysis_id <- pair_analysis_identity(design, plan, methods)
  artifacts <- list()
  if (!is.null(privacy_ledger)) {
    if (!inherits(privacy_ledger, "pair_suppression_ledger")) {
      pair_contract_error("Result privacy ledger has an invalid class.", "privacy_ledger")
    }
    artifacts$privacy_ledger <- privacy_ledger
  }
  if (isTRUE(plan$inference$request$keep_draws)) {
    artifacts$bootstrap_draws <- bootstrap$draws
    artifacts$draw_source_id <- bootstrap$draw_source_id
    artifacts$resample_manifests <- bootstrap$manifests
  }
  provenance <- list(
    pair_version = as.character(utils::packageVersion("PAIR")),
    r_version = as.character(getRversion()),
    generated_at = format(Sys.time(), tz = "UTC", usetz = TRUE),
    methods = methods,
    method_registry_version = pair_contract_version("method_registry"),
    backend_registry_version = pair_contract_version("backend_registry"),
    selected_backends = unique(methods[, c("backend_id", "backend_version")]),
    seed = bootstrap$provenance$seed,
    rngkind = bootstrap$provenance$rngkind,
    requested_reps = bootstrap$provenance$requested_reps,
    valid_reps = bootstrap$provenance$valid_reps,
    failed_reps = bootstrap$provenance$failed_reps,
    per_estimand_reps = bootstrap$provenance$per_estimand,
    draw_source_id = bootstrap$draw_source_id,
    contracts = plan$contracts,
    result_schema_version = pair_contract_version("result_schema"),
    config = list(inference = plan$inference$request, aggregation = plan$aggregation)
  )
  result <- list(
    analysis = plan$module,
    analysis_id = analysis_id,
    schema_version = pair_contract_version("result_schema"),
    status = state$status,
    reason_code = state$reason_code,
    call = pair_safe_call(call),
    context = pair_context_snapshot(design$context),
    design = pair_design_snapshot(design, plan, estimates),
    plan = plan,
    estimates = estimates,
    diagnostics = diagnostics,
    missingness = tibble::as_tibble(missingness),
    acceptance_evaluation = tibble::as_tibble(acceptance_evaluation),
    issues = issues,
    evidence_claim = evidence_claim,
    provenance = provenance,
    artifacts = artifacts
  )
  if (!identical(names(result), pair_result_schema()$top_level_fields)) {
    pair_contract_error("Internal result field order diverged from the schema.")
  }
  classes <- c(analysis_class, "pair_result")
  classes <- unique(classes[!is.na(classes) & nzchar(classes)])
  result <- structure(result, class = classes)
  pair_assert_no_canonical_data(result)
  result
}

#' Extract estimates from a PAIR result
#' @param x A PAIR result.
#' @param ... Reserved for future methods.
#' @return The stored estimates table; no calculation is performed.
#' @examples
#' vignette("getting-started", package = "PAIR")
#' @export
estimates <- function(x, ...) UseMethod("estimates")

#' @export
estimates.pair_result <- function(x, ...) x$estimates

#' Extract diagnostics from a PAIR result
#' @inheritParams estimates
#' @return The stored diagnostics list.
#' @examples
#' vignette("interpreting-an-audit", package = "PAIR")
#' @export
diagnostics <- function(x, ...) UseMethod("diagnostics")

#' @export
diagnostics.pair_result <- function(x, ...) x$diagnostics

#' Extract issues from a PAIR result
#' @inheritParams estimates
#' @return The stored machine-readable issues table.
#' @examples
#' vignette("interpreting-an-audit", package = "PAIR")
#' @export
issues <- function(x, ...) UseMethod("issues")

#' @export
issues.pair_result <- function(x, ...) x$issues

#' Extract warnings from a PAIR result
#' @inheritParams estimates
#' @return Exactly the rows of `issues(x)` whose severity is `"warning"`.
#' @examples
#' vignette("interpreting-an-audit", package = "PAIR")
#' @export
pair_warnings <- function(x, ...) UseMethod("pair_warnings")

#' @export
pair_warnings.pair_result <- function(x, ...) {
  x$issues[x$issues$severity == "warning", , drop = FALSE]
}

#' Extract criterion-level acceptance evaluations
#' @inheritParams estimates
#' @return The stored acceptance-evaluation table.
#' @examples
#' vignette("interpreting-an-audit", package = "PAIR")
#' @export
acceptance <- function(x, ...) UseMethod("acceptance")

#' @export
acceptance.pair_result <- function(x, ...) x$acceptance_evaluation

#' @export
print.pair_result <- function(x, ...) {
  cat("<pair_result:", x$analysis, "> ", x$status, "\n", sep = "")
  cat("  id: ", x$analysis_id, "\n", sep = "")
  cat("  scale: ", x$design$scale$type, "\n", sep = "")
  shown <- x$estimates[, c("estimand_id", "estimate", "conf_low", "conf_high", "status")]
  print(shown, row.names = FALSE)
  cat("  issues: ", nrow(x$issues), "\n", sep = "")
  invisible(x)
}

#' @export
summary.pair_result <- function(object, ...) {
  structure(
    list(
      analysis = object$analysis,
      analysis_id = object$analysis_id,
      status = object$status,
      reason_code = object$reason_code,
      estimates = object$estimates,
      assumptions = object$diagnostics$assumptions,
      acceptance_evaluation = object$acceptance_evaluation,
      issues = object$issues,
      interpretation_limits = object$evidence_claim$interpretation_limits
    ),
    class = "summary.pair_result"
  )
}

#' @export
as.data.frame.pair_result <- function(x, row.names = NULL, optional = FALSE, ...) {
  as.data.frame(x$estimates, row.names = row.names, optional = optional)
}
