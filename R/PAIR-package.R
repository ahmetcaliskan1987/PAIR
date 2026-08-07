#' PAIR: Psychometric Auditing of Human and Automated Scores
#'
#' PAIR is a design-aware psychometric evidence-auditing framework for
#' pre-generated human and automated scores. The current development version
#' contains only the M0 infrastructure skeleton. Evidence analyses and the
#' Shiny interface are intentionally not implemented yet.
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
