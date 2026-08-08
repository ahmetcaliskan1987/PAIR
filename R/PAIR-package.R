#' PAIR: Psychometric Auditing of Human and Automated Scores
#'
#' PAIR is a design-aware psychometric evidence-auditing framework for
#' pre-generated human and automated scores. The current development version
#' implements the M1 context, canonical-data, validation, fingerprint, and
#' design contracts plus the M2 canonical analysis-plan, common-result,
#' deterministic resampling, and criterion-level acceptance infrastructure.
#' The pre-M3 contract baseline additionally defines ICC specifications,
#' deterministic metric selection, and optional-adapter mappings. Evidence
#' modules, G-study fitting, and the Shiny interface remain intentionally
#' outside this milestone.
#'
#' @keywords internal
#' @name PAIR-package
#' @aliases PAIR
#' @importFrom cli format_message
#' @importFrom digest digest
#' @importFrom graphics plot
#' @importFrom rlang abort caller_env inform warn
#' @importFrom stats setNames
#' @importFrom tibble as_tibble tibble
#' @importFrom utils packageVersion
#' @importFrom vctrs new_data_frame
"_PACKAGE"
