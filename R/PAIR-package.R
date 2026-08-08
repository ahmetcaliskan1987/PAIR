#' PAIR: Psychometric Auditing of Human and Automated Scores
#'
#' PAIR is a design-aware psychometric evidence-auditing framework for
#' pre-generated human and automated scores. The current development version
#' implements the M1 context, canonical-data, validation, fingerprint, and
#' design contracts plus the M2 canonical analysis-plan, common-result,
#' deterministic resampling, and criterion-level acceptance infrastructure.
#' The M3 stable-modules-A layer implements scale-aware agreement, differences,
#' and observed repeatability/reproducibility evidence on top of the frozen
#' context, design, inference, acceptance, ICC, and optional-adapter contracts.
#' The M5 experimental layer adds only frozen complete-crossing G-study
#' templates through an optional `lme4` backend. The optional local Shiny
#' presentation layer delegates all analysis and disclosure control to the
#' same validated R engine. D-study fitting remains intentionally outside this
#' version.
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
