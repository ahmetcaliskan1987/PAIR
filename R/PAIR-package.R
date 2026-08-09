#' PAIR: Psychometric Auditing of Human and Automated Scores
#'
#' PAIR is a design-aware psychometric evidence-auditing framework for
#' pre-generated human and automated scores. It does not call an AI scoring
#' system, construct an overall AI quality score, or issue an automated
#' approval decision. Stable v0.1 workflows record context, canonical data, and
#' observable design before producing scale-aware agreement, differences,
#' repeatability/reproducibility, robustness, relations, group, and operational
#' decision-concordance evidence. Experimental `score_gstudy()` supports only
#' the frozen complete-crossing, all-random current-design templates through an
#' optional `lme4` backend; D-study fitting is outside v0.1.
#'
#' A result with status `not_estimable` has a valid analysis plan but cannot be
#' calculated for the observed data; inspect its machine-readable `reason_code`.
#' A `suppressed` estimate is intentionally redacted by the declared disclosure
#' policy. `context_incomplete` is a persistent warning from the documented CLI
#' fallback; the Shiny workflow requires a complete context.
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
