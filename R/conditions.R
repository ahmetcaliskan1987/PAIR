.pair_condition_registry <- tibble::tibble(
  code = c(
    "schema_missing_table",
    "schema_missing_column",
    "duplicate_rating",
    "foreign_key_violation",
    "scale_value_mismatch",
    "scale_metric_mismatch",
    "analysis_contract_violation",
    "gold_standard_evidence_required",
    "privacy_policy_required",
    "backend_not_available",
    "backend_failure",
    "invalid_reference_provenance",
    "invalid_metadata",
    "id_coercion_collision",
    "invalid_timestamp",
    "rating_status_score_mismatch",
    "response_id_derivation_failed",
    "rating_id_derivation_failed",
    "schema_type_mismatch",
    "invalid_not_applicable",
    "estimand_not_estimable",
    "inference_not_estimable",
    "context_incomplete",
    "id_numeric_coercion_unacknowledged",
    "ordered_factor_order_mismatch",
    "timestamp_timezone_unspecified",
    "sparse_category",
    "incomplete_provenance",
    "source_specific_missingness",
    "bootstrap_failures",
    "post_hoc_criterion",
    "gstudy_singular",
    "high_stakes_ai_role",
    "context_unresolved",
    "privacy_suppression",
    "robustness_expectation_conflict",
    "criterion_unit_mismatch",
    "cut_sweep_not_registered",
    "criterion_target_leakage",
    "gstudy_control_unsupported",
    "gstudy_composite_unsupported",
    "gstudy_fixed_facet_unsupported",
    "gstudy_replicate_unsupported",
    "gstudy_duplicate_run_unaggregated",
    "duplicate_rating_condition_mapping"
  ),
  default_severity = c(
    rep("error", 20L),
    rep("warning", 14L),
    "info",
    rep("error", 3L),
    "warning",
    rep("error", 6L)
  ),
  strict_eligible = code %in% c(
    "id_numeric_coercion_unacknowledged",
    "ordered_factor_order_mismatch"
  ),
  registry_version = pair_contract_version("condition_registry")
)

#' Return the versioned condition-code registry
#'
#' @return A tibble containing M0 condition metadata.
#' @noRd
pair_condition_registry <- function() {
  .pair_condition_registry
}

#' Return condition codes eligible for strict-mode promotion
#'
#' @return A character vector of condition codes.
#' @noRd
pair_strict_condition_codes <- function() {
  .pair_condition_registry$code[.pair_condition_registry$strict_eligible]
}

pair_assert_condition_code <- function(code) {
  if (!is.character(code) || length(code) != 1L || is.na(code)) {
    stop("`code` must be one non-missing character value.", call. = FALSE)
  }
  if (!code %in% .pair_condition_registry$code) {
    stop(sprintf("Unknown PAIR condition code: %s", code), call. = FALSE)
  }
  invisible(code)
}

pair_format_condition_message <- function(message, .envir) {
  if (!is.character(message) || length(message) != 1L || is.na(message)) {
    stop("`message` must be one non-missing character value.", call. = FALSE)
  }
  cli::format_message(message, .envir = .envir)
}

pair_condition_classes <- function(code, type) {
  pair_assert_condition_code(code)
  if (!type %in% c("error", "warning", "message")) {
    stop("Unknown PAIR condition type.", call. = FALSE)
  }

  parent <- paste0("pair_", type)
  c(paste0(parent, "_", code), parent, "pair_condition")
}

#' Signal a typed PAIR error
#'
#' @param code A registered condition code.
#' @param message A cli-formatted message.
#' @param ... Machine-readable condition metadata.
#' @param call The call to report.
#'
#' @return Never returns.
#' @noRd
pair_abort <- function(
  code,
  message,
  ...,
  call = rlang::caller_env()
) {
  pair_assert_condition_code(code)
  rlang::abort(
    message = pair_format_condition_message(message, parent.frame()),
    class = pair_condition_classes(code, "error"),
    code = code,
    registry_version = pair_contract_version("condition_registry"),
    ...,
    call = call
  )
}

#' Signal a typed PAIR warning
#'
#' @inheritParams pair_abort
#'
#' @return Invisibly returns `NULL` after signaling.
#' @noRd
pair_warn <- function(
  code,
  message,
  ...,
  call = rlang::caller_env()
) {
  pair_assert_condition_code(code)
  rlang::warn(
    message = pair_format_condition_message(message, parent.frame()),
    class = pair_condition_classes(code, "warning"),
    code = code,
    registry_version = pair_contract_version("condition_registry"),
    ...,
    call = call
  )
}

#' Signal a typed PAIR informational message
#'
#' @inheritParams pair_abort
#'
#' @return Invisibly returns `NULL` after signaling.
#' @noRd
pair_inform <- function(
  code,
  message,
  ...,
  call = rlang::caller_env()
) {
  pair_assert_condition_code(code)
  rlang::inform(
    message = pair_format_condition_message(message, parent.frame()),
    class = pair_condition_classes(code, "message"),
    code = code,
    registry_version = pair_contract_version("condition_registry"),
    ...
  )
}
