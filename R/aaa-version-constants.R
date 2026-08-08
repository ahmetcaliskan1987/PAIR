# Single source of truth for PAIR contract, schema, and fingerprint versions.
.pair_contract_versions <- list(
  condition_registry = 2L,
  spec_schema = 2L,
  context_schema = 1L,
  canonical_schema = 1L,
  design_schema = 1L,
  design_contract = 1L,
  analysis_plan_schema = 2L,
  analysis_plan_contract = 2L,
  estimand_contract = 2L,
  backend_registry = 3L,
  method_registry = 2L,
  inference_validation_registry = 1L,
  inference_contract = 1L,
  resample_contract = 1L,
  rng_contract = 1L,
  acceptance_contract = 1L,
  result_schema = 1L,
  canonicalization = 1L,
  fingerprint = 1L,
  fingerprint_algorithm = "sha256"
)

#' Return PAIR's internal contract versions
#'
#' This is internal infrastructure, not a user-facing compatibility API.
#'
#' @return A named list of version constants.
#' @noRd
pair_contract_versions <- function() {
  .pair_contract_versions
}

#' Return one PAIR internal contract version
#'
#' @param name A scalar name in the version registry.
#'
#' @return The requested version value.
#' @noRd
pair_contract_version <- function(name) {
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("`name` must be one non-missing character value.", call. = FALSE)
  }

  value <- .pair_contract_versions[[name]]
  if (is.null(value)) {
    stop(sprintf("Unknown PAIR contract version: %s", name), call. = FALSE)
  }

  value
}
