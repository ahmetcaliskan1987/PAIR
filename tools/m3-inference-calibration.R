#!/usr/bin/env Rscript

# Reproducible M3 percentile-bootstrap coverage calibration.
# The generators, analytic truths, and estimators here are independent of PAIR's
# production metric implementations. Production plumbing and adapter equivalence
# are checked separately by the M3 testthat suite.

args <- commandArgs(trailingOnly = TRUE)
quick <- "--quick" %in% args
trials <- if (quick) 60L else 300L
reps <- if (quick) 199L else 499L
n <- if (quick) 60L else 200L
nominal <- .95

percentile_interval <- function(data, estimator, seed) {
  set.seed(seed)
  draws <- replicate(reps, {
    index <- sample.int(nrow(data), nrow(data), replace = TRUE)
    estimator(data[index, , drop = FALSE])
  })
  draws <- draws[is.finite(draws)]
  if (length(draws) < reps * .95) return(c(NA_real_, NA_real_))
  as.double(stats::quantile(draws, c(.025, .975), names = FALSE, type = 7))
}

kappa_estimator <- function(x) {
  tab <- table(factor(x$target, 0:1), factor(x$comparator, 0:1))
  po <- sum(diag(tab)) / sum(tab)
  pe <- sum(rowSums(tab) * colSums(tab)) / sum(tab)^2
  if (pe >= 1) return(NA_real_)
  (po - pe) / (1 - pe)
}

ac1_estimator <- function(x) {
  pa <- mean(x$target == x$comparator)
  category_one <- mean(c(x$target, x$comparator) == 1)
  pe <- 2 * category_one * (1 - category_one)
  if (pe >= 1) return(NA_real_)
  (pa - pe) / (1 - pe)
}

ccc_estimator <- function(x) {
  denominator <- stats::var(x$target) + stats::var(x$comparator) +
    (mean(x$target) - mean(x$comparator))^2
  if (!is.finite(denominator) || denominator <= 0) return(NA_real_)
  2 * stats::cov(x$target, x$comparator) / denominator
}

rc95_estimator <- function(x) {
  row_mean <- (x$first + x$second) / 2
  residual_ss <- (x$first - row_mean)^2 + (x$second - row_mean)^2
  sw2 <- sum(residual_ss) / nrow(x)
  if (!is.finite(sw2) || sw2 <= 0) return(NA_real_)
  stats::qnorm(.975) * sqrt(2) * sqrt(sw2)
}

icc_a1_estimator <- function(x) {
  ratings <- cbind(x$target, x$comparator)
  subjects <- nrow(ratings); raters <- ncol(ratings)
  grand <- mean(ratings)
  ms_subject <- raters * sum((rowMeans(ratings) - grand)^2) / (subjects - 1)
  ms_rater <- subjects * sum((colMeans(ratings) - grand)^2) / (raters - 1)
  residual <- ratings - rowMeans(ratings) - rep(colMeans(ratings), each = subjects) + grand
  ms_error <- sum(residual^2) / ((subjects - 1) * (raters - 1))
  denominator <- ms_subject + (raters - 1) * ms_error +
    raters * (ms_rater - ms_error) / subjects
  if (!is.finite(denominator) || denominator <= 0) return(NA_real_)
  (ms_subject - ms_error) / denominator
}

families <- list(
  list(
    validation_id = "m3-percentile-numeric-v1",
    metric = "mean_signed_difference",
    truth = .3,
    generator = function() {
      comparator <- stats::rnorm(n)
      data.frame(target = comparator + .3 + stats::rnorm(n, sd = .6), comparator)
    },
    estimator = function(x) mean(x$target - x$comparator)
  ),
  list(
    validation_id = "m3-percentile-proportion-v1",
    metric = "exact_agreement",
    truth = .85,
    generator = function() {
      comparator <- stats::rbinom(n, 1, .5)
      flip <- stats::rbinom(n, 1, .15)
      data.frame(target = ifelse(flip == 1, 1 - comparator, comparator), comparator)
    },
    estimator = function(x) mean(x$target == x$comparator)
  ),
  list(
    validation_id = "m3-percentile-kappa-v1",
    metric = "cohen_kappa",
    truth = .70,
    generator = function() {
      comparator <- stats::rbinom(n, 1, .5)
      flip <- stats::rbinom(n, 1, .15)
      data.frame(target = ifelse(flip == 1, 1 - comparator, comparator), comparator)
    },
    estimator = kappa_estimator
  ),
  list(
    validation_id = "m3-percentile-association-v1",
    metric = "lin_ccc",
    truth = 2 / 2.25,
    generator = function() {
      comparator <- stats::rnorm(n)
      data.frame(target = comparator + stats::rnorm(n, sd = .5), comparator)
    },
    estimator = ccc_estimator
  ),
  list(
    validation_id = "m3-percentile-rc95-v1",
    metric = "repeatability_coefficient",
    truth = stats::qnorm(.975) * sqrt(2) * .4,
    generator = function() {
      latent <- stats::rnorm(n)
      data.frame(
        first = latent + stats::rnorm(n, sd = .4),
        second = latent + stats::rnorm(n, sd = .4)
      )
    },
    estimator = rc95_estimator
  ),
  list(
    validation_id = "m3-percentile-ac-v1",
    metric = "gwet_ac1",
    truth = .70,
    generator = function() {
      comparator <- stats::rbinom(n, 1, .5)
      flip <- stats::rbinom(n, 1, .15)
      data.frame(target = ifelse(flip == 1, 1 - comparator, comparator), comparator)
    },
    estimator = ac1_estimator
  ),
  list(
    validation_id = "m3-percentile-icc-v1",
    metric = "icc",
    truth = 1 / 1.09,
    generator = function() {
      latent <- stats::rnorm(n)
      data.frame(
        target = latent + stats::rnorm(n, sd = .3),
        comparator = latent + stats::rnorm(n, sd = .3)
      )
    },
    estimator = icc_a1_estimator
  )
)

run_family <- function(family, family_index) {
  estimates <- widths <- rep(NA_real_, trials)
  covered <- complete <- rep(FALSE, trials)
  for (trial in seq_len(trials)) {
    set.seed(810000L + 1000L * family_index + trial)
    data <- family$generator()
    estimates[[trial]] <- family$estimator(data)
    interval <- percentile_interval(
      data, family$estimator,
      seed = 910000L + 10000L * family_index + trial
    )
    complete[[trial]] <- all(is.finite(interval))
    covered[[trial]] <- complete[[trial]] &&
      interval[[1L]] <= family$truth && family$truth <= interval[[2L]]
    widths[[trial]] <- diff(interval)
  }
  successes <- sum(covered)
  mc <- stats::binom.test(successes, trials, conf.level = .95)$conf.int
  coverage <- successes / trials
  failure_rate <- mean(!complete)
  data.frame(
    validation_id = family$validation_id,
    metric = family$metric,
    design = "independent response cluster; paired percentile bootstrap",
    n_units = n,
    trials = trials,
    bootstrap_reps = reps,
    nominal = nominal,
    coverage = coverage,
    mc_low = unname(mc[[1L]]),
    mc_high = unname(mc[[2L]]),
    mean_bias = mean(estimates - family$truth, na.rm = TRUE),
    mean_interval_width = mean(widths, na.rm = TRUE),
    failure_rate = failure_rate,
    gate = if (mc[[1L]] <= nominal && nominal <= mc[[2L]] && failure_rate <= .05) "pass" else "fail",
    stringsAsFactors = FALSE
  )
}

output <- do.call(rbind, Map(run_family, families, seq_along(families)))
write.csv(output, row.names = FALSE, quote = TRUE)
if (any(output$gate != "pass")) quit(status = 2L)
