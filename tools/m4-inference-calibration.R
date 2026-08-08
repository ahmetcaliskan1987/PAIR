#!/usr/bin/env Rscript

# Reproducible M4 inference calibration.  The generators, truths, and
# estimators in this file are standalone base-R reference implementations;
# they never call PAIR production metric code.  M4 integration is checked by
# testthat separately.

args <- commandArgs(trailingOnly = TRUE)
quick <- "--quick" %in% args
family_flag <- which(args == "--family")
family_id <- if (!length(family_flag)) NULL else args[[family_flag[[1L]] + 1L]]
if (length(family_flag) && (length(args) < family_flag[[1L]] + 1L || !nzchar(family_id))) {
  stop("--family requires one validation_id", call. = FALSE)
}
trials <- if (quick) 60L else 300L
reps <- if (quick) 199L else 499L
n <- if (quick) 60L else 200L
nominal <- .95
option_value <- function(flag, default = NULL) {
  index <- which(args == flag)
  if (!length(index)) return(default)
  if (length(index) != 1L || length(args) < index[[1L]] + 1L) {
    stop(paste(flag, "requires one value"), call. = FALSE)
  }
  args[[index[[1L]] + 1L]]
}
integer_option <- function(flag, default, allow_zero = FALSE) {
  value <- option_value(flag, default)
  value <- suppressWarnings(as.integer(value))
  if (is.na(value) || (!allow_zero && value < 1L) || (allow_zero && value < 0L)) {
    stop(paste(flag, "must be an integer in range"), call. = FALSE)
  }
  value
}
trials <- integer_option("--trials", trials)
reps <- integer_option("--reps", reps)
n <- integer_option("--n", n)
trial_offset <- integer_option("--trial-offset", 0L, allow_zero = TRUE)

interval <- function(data, estimator, seed, cluster = NULL) {
  set.seed(seed)
  if (is.null(cluster)) cluster <- seq_len(nrow(data))
  # A standalone cluster-index cache keeps calibration practical without
  # sharing any production resampling code.
  index_by_key <- split(seq_len(nrow(data)), as.character(cluster))
  keys <- names(index_by_key)
  draws <- replicate(reps, {
    chosen <- sample(keys, length(keys), replace = TRUE)
    sampled_rows <- index_by_key[chosen]
    draw <- data[unlist(sampled_rows, use.names = FALSE), , drop = FALSE]
    draw$.bootstrap_cluster_instance <- rep(seq_along(sampled_rows), lengths(sampled_rows))
    estimator(draw)
  })
  draws <- draws[is.finite(draws)]
  if (length(draws) < .95 * reps) return(c(NA_real_, NA_real_))
  as.double(stats::quantile(draws, c(.025, .975), names = FALSE, type = 7))
}

weighted_original_mean <- function(x, value) {
  key <- if (".bootstrap_cluster_instance" %in% names(x)) x$.bootstrap_cluster_instance else x$original
  means <- tapply(value, key, mean)
  mean(means)
}

families <- list(
  list(
    validation_id = "robustness_weighted_proportion_v1", metric = "expected_change_detection_rate",
    truth = .8, design = "100 original clusters; two perturbations/original; per-original weighted proportion",
    generator = function() {
      original <- rep(seq_len(n / 2L), each = 2L)
      data.frame(original = original, detected = stats::rbinom(length(original), 1, .8))
    }, estimator = function(x) weighted_original_mean(x, x$detected), cluster = "original"
  ),
  list(
    validation_id = "robustness_weighted_distance_v1", metric = "mean_signed_change",
    truth = .35, design = "100 original clusters; two perturbations/original; per-original weighted distance",
    generator = function() {
      original <- rep(seq_len(n / 2L), each = 2L)
      data.frame(original = original, difference = .35 + stats::rnorm(length(original), sd = .8))
    }, estimator = function(x) weighted_original_mean(x, x$difference), cluster = "original"
  ),
  list(
    validation_id = "relations_correlation_v1", metric = "pearson_correlation",
    truth = .6, design = "independent response clusters; external continuous criterion correlation",
    generator = function() {
      criterion <- stats::rnorm(n)
      data.frame(target = .6 * criterion + sqrt(1 - .6^2) * stats::rnorm(n), criterion)
    }, estimator = function(x) stats::cor(x$target, x$criterion)
  ),
  list(
    validation_id = "group_lm_bootstrap_v1", metric = "group_difference_at_center",
    truth = .4, design = "independent person clusters; centered D ~ comparator * group",
    generator = function() {
      group <- rep(c("A", "B"), each = n / 2L)
      comparator <- stats::rnorm(n)
      difference <- .4 * (group == "B") + .2 * comparator + .1 * comparator * (group == "B") + stats::rnorm(n, sd = .7)
      data.frame(group, comparator, difference)
    }, estimator = function(x) {
      x$group <- stats::relevel(factor(x$group), "A")
      x$centered <- x$comparator - mean(x$comparator)
      unname(stats::coef(stats::lm(difference ~ centered * group, data = x))[["groupB"]])
    }
  ),
  list(
    validation_id = "group_tabular_bootstrap_v1", metric = "conditional_higher_rate",
    truth = .7, design = "independent response clusters; categorical conditional target-higher proportion",
    generator = function() data.frame(higher = stats::rbinom(n, 1, .7)),
    estimator = function(x) mean(x$higher)
  ),
  list(
    validation_id = "group_contrast_bootstrap_v1", metric = "reference_group_contrast",
    truth = .2, design = "independent person clusters; B-minus-A conditional proportion contrast",
    generator = function() {
      group <- rep(c("A", "B"), each = n / 2L)
      data.frame(group, higher = stats::rbinom(n, 1, ifelse(group == "A", .5, .7)))
    }, estimator = function(x) mean(x$higher[x$group == "B"]) - mean(x$higher[x$group == "A"])
  ),
  list(
    validation_id = "group_proportion_bootstrap_v1", metric = "group_failure_rate",
    truth = .1, design = "independent person clusters; source-specific operational failure proportion",
    generator = function() data.frame(failure = stats::rbinom(n, 1, .1)),
    estimator = function(x) mean(x$failure)
  ),
  list(
    validation_id = "decision_proportion_bootstrap_v1", metric = "decision_concordance_rate",
    truth = .8, design = "independent person decision clusters; paired operational concordance",
    generator = function() {
      reference <- stats::rbinom(n, 1, .5); flip <- stats::rbinom(n, 1, .2)
      data.frame(reference, target = ifelse(flip == 1, 1 - reference, reference))
    }, estimator = function(x) mean(x$target == x$reference)
  ),
  list(
    validation_id = "decision_transition_bootstrap_v1", metric = "decision_transition_probability",
    truth = .8, design = "independent person decision clusters; target-positive conditional on reference-positive",
    generator = function() {
      reference <- stats::rbinom(n, 1, .5)
      target <- stats::rbinom(n, 1, ifelse(reference == 1, .8, .2))
      data.frame(reference, target)
    }, estimator = function(x) mean(x$target[x$reference == 1])
  ),
  list(
    validation_id = "decision_gold_proportion_bootstrap_v1", metric = "criterion_sensitivity",
    truth = .8, design = "independent person decision clusters; criterion-truth sensitivity",
    generator = function() {
      truth <- stats::rbinom(n, 1, .4)
      target <- stats::rbinom(n, 1, ifelse(truth == 1, .8, .1))
      data.frame(truth, target)
    }, estimator = function(x) mean(x$target[x$truth == 1])
  ),
  list(
    validation_id = "decision_cut_sweep_bootstrap_v1", metric = "cut_sweep_sensitivity_analysis",
    truth = .8, design = "independent person decision clusters; registered fixed cut sensitivity analysis",
    generator = function() {
      reference_score <- stats::rbinom(n, 1, .5)
      flip <- stats::rbinom(n, 1, .2)
      data.frame(reference_score, target_score = ifelse(flip == 1, 1 - reference_score, reference_score))
    }, estimator = function(x) mean((x$target_score > .5) == (x$reference_score > .5))
  )
)

for (index in seq_along(families)) families[[index]]$family_index <- index

if (!is.null(family_id)) {
  families <- Filter(function(x) identical(x$validation_id, family_id), families)
  if (!length(families)) stop("Unknown M4 inference validation_id", call. = FALSE)
}

run_family <- function(family, index) {
  estimates <- widths <- rep(NA_real_, trials)
  complete <- covered <- rep(FALSE, trials)
  for (trial in seq_len(trials)) {
    global_trial <- trial_offset + trial
    set.seed(840000L + 1000L * index + global_trial)
    data <- family$generator()
    estimates[[trial]] <- family$estimator(data)
    cluster <- if (!is.null(family$cluster)) data[[family$cluster]] else NULL
    ci <- interval(data, family$estimator, 940000L + 10000L * index + global_trial, cluster)
    complete[[trial]] <- all(is.finite(ci))
    covered[[trial]] <- complete[[trial]] && ci[[1L]] <= family$truth && family$truth <= ci[[2L]]
    widths[[trial]] <- diff(ci)
  }
  successes <- sum(covered)
  mc <- stats::binom.test(successes, trials, conf.level = .95)$conf.int
  data.frame(
    validation_id = family$validation_id, metric = family$metric, design = family$design,
    n_units = n, trials = trials, bootstrap_reps = reps, nominal = nominal,
    coverage = successes / trials, mc_low = unname(mc[[1L]]), mc_high = unname(mc[[2L]]),
    mean_bias = mean(estimates - family$truth, na.rm = TRUE),
    mean_interval_width = mean(widths, na.rm = TRUE), failure_rate = mean(!complete),
    covered_trials = successes, completed_trials = sum(complete), trial_offset = trial_offset,
    gate = if (mc[[1L]] <= nominal && nominal <= mc[[2L]] && mean(!complete) <= .05) "pass" else "fail",
    stringsAsFactors = FALSE
  )
}

output <- do.call(rbind, Map(run_family, families, vapply(families, `[[`, integer(1), "family_index")))
write.csv(output, row.names = FALSE, quote = TRUE)
if (any(output$gate != "pass")) {
  message("One or more M4 inference families did not meet the registry gate; auto inference remains disabled.")
}
