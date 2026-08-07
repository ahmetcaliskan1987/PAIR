#' Return the M0 fingerprint specification
#'
#' M0 defines the hash primitive and version metadata only. Canonical byte
#' construction belongs to M1 and is intentionally absent here.
#'
#' @return A named list describing the fingerprint primitive.
#' @noRd
pair_fingerprint_spec <- function() {
  list(
    version = pair_contract_version("fingerprint"),
    canonicalization_version = pair_contract_version("canonicalization"),
    algorithm = pair_contract_version("fingerprint_algorithm"),
    prefixes = c(
      data = "PAIR-data",
      context = "PAIR-context",
      design = "PAIR-design",
      analysis = "PAIR-analysis"
    )
  )
}

#' Hash raw bytes using PAIR's fingerprint primitive
#'
#' @param payload A raw vector. M0 does not construct canonical payloads.
#'
#' @return A lowercase hexadecimal SHA-256 string.
#' @noRd
pair_sha256 <- function(payload) {
  if (!is.raw(payload)) {
    stop("`payload` must be a raw vector.", call. = FALSE)
  }

  digest::digest(
    payload,
    algo = pair_contract_version("fingerprint_algorithm"),
    serialize = FALSE
  )
}
