test_that("binary agreement matches a hand-calculable 2 by 2 fixture", {
  result <- suppressWarnings(score_agreement(
    m3_binary_design(), "ai", "human", inference = pair_inference(method = "none")
  ))

  expect_s3_class(result, "pair_agreement")
  expect_s3_class(result, "pair_result")
  expect_equal(m3_estimate(result, "exact_agreement"), .8, tolerance = 1e-15)
  expect_equal(m3_estimate(result, "cohen_kappa"), .6, tolerance = 1e-15)
  cells <- result$estimates[result$estimates$metric == "confusion_2x2", ]
  expect_equal(cells$estimate, c(.4, .1, .1, .4), tolerance = 1e-15)
  expect_true(all(cells$n_pairs == 10L))
  expect_identical(result$status, "complete")
  expect_identical(result$analysis, "agreement")
  expect_false(any(grepl("valid|reliable|accurate|quality score", result$evidence_claim$supported, ignore.case = TRUE)))
})

test_that("ordinal agreement uses locked order weights and category-step units", {
  design <- m3_ordinal_design(FALSE)
  result <- suppressWarnings(score_agreement(
    design, "ai", "human",
    metrics = c("auto", "category_step_distance"),
    inference = pair_inference(method = "none")
  ))
  target <- c(1, 2, 2, 3, 2, 3)
  comparator <- c(1, 1, 2, 2, 3, 3)
  independent_kappa <- function(power) {
    tab <- table(factor(target, 1:3), factor(comparator, 1:3))
    w <- 1 - (abs(outer(1:3, 1:3, "-")) / 2)^power
    po <- sum(w * tab) / sum(tab)
    pe <- sum(w * outer(rowSums(tab), colSums(tab)) / sum(tab)^2)
    (po - pe) / (1 - pe)
  }

  expect_equal(m3_estimate(result, "exact_agreement"), .5)
  expect_equal(m3_estimate(result, "adjacent_agreement"), 1)
  expect_equal(m3_estimate(result, "linear_weighted_kappa"), independent_kappa(1), tolerance = 1e-15)
  expect_equal(m3_estimate(result, "quadratic_weighted_kappa"), independent_kappa(2), tolerance = 1e-15)
  expect_equal(m3_estimate(result, "category_step_distance"), .5, tolerance = 1e-15)
  expect_false(any(result$estimates$metric %in% c("mae", "rmse", "lin_ccc", "icc")))
  method <- result$provenance$methods[
    result$provenance$methods$method_id == "pair_category_step_distance_v1", ]
  expect_match(method$metric_definition, "canonical ordered-category indices")
  expect_match(method$estimator_or_model, "abs")
})

test_that("continuous agreement matches independent arithmetic", {
  result <- suppressWarnings(score_agreement(
    m3_continuous_design(), "ai", "human", inference = pair_inference(method = "none")
  ))
  target <- c(1.2, 1.8, 3.1, 4.4, 4.5)
  comparator <- 1:5
  difference <- target - comparator
  ccc <- 2 * stats::cov(target, comparator) /
    (stats::var(target) + stats::var(comparator) + (mean(target) - mean(comparator))^2)
  limit <- stats::qnorm(.975) * stats::sd(difference)

  expect_equal(m3_estimate(result, "mean_paired_difference"), mean(difference), tolerance = 1e-15)
  expect_equal(m3_estimate(result, "mae"), mean(abs(difference)), tolerance = 1e-15)
  expect_equal(m3_estimate(result, "rmse"), sqrt(mean(difference^2)), tolerance = 1e-15)
  expect_equal(m3_estimate(result, "lin_ccc"), ccc, tolerance = 1e-15)
  expect_equal(m3_estimate(result, "bland_altman_mean_difference"), mean(difference), tolerance = 1e-15)
  expect_equal(m3_estimate(result, "bland_altman_loa_lower"), mean(difference) - limit, tolerance = 1e-15)
  expect_equal(m3_estimate(result, "bland_altman_loa_upper"), mean(difference) + limit, tolerance = 1e-15)
  expect_named(diagnostics(result), c("assumptions", "bland_altman"))
})

test_that("Cohen and weighted kappas agree with irr golden references", {
  skip_if_not_installed("irr", minimum_version = "0.85")
  binary <- suppressWarnings(score_agreement(
    m3_binary_design(), "ai", "human", inference = pair_inference(method = "none")
  ))
  binary_matrix <- cbind(
    c("no", "no", "no", "no", "yes", "no", "yes", "yes", "yes", "yes"),
    rep(c("no", "yes"), each = 5L)
  )
  expect_equal(
    m3_estimate(binary, "cohen_kappa"),
    irr::kappa2(binary_matrix, weight = "unweighted")$value,
    tolerance = 1e-12
  )

  ordinal <- suppressWarnings(score_agreement(
    m3_ordinal_design(), "ai", "human", inference = pair_inference(method = "none")
  ))
  ordinal_matrix <- cbind(
    c(1, 2, 2, 3, 2, 3), c(1, 1, 2, 2, 3, 3)
  )
  expect_equal(
    m3_estimate(ordinal, "linear_weighted_kappa"),
    irr::kappa2(ordinal_matrix, weight = "equal")$value,
    tolerance = 1e-12
  )
  expect_equal(
    m3_estimate(ordinal, "quadratic_weighted_kappa"),
    irr::kappa2(ordinal_matrix, weight = "squared")$value,
    tolerance = 1e-12
  )
})

test_that("explicit Gwet adapters equal their locked irrCAC calls", {
  skip_if_not_installed("irrCAC", minimum_version = "1.4")
  binary <- suppressWarnings(score_agreement(
    m3_binary_design(), "ai", "human", metrics = "gwet_ac1",
    inference = pair_inference(method = "none")
  ))
  x <- cbind(
    match(c("no", "no", "no", "no", "yes", "no", "yes", "yes", "yes", "yes"), c("no", "yes")),
    match(rep(c("no", "yes"), each = 5L), c("no", "yes"))
  )
  golden <- irrCAC::gwet.ac1.raw(x, weights = "unweighted", categ.labels = 1:2)
  expect_equal(m3_estimate(binary, "gwet_ac1"), golden$est$coeff.val, tolerance = 1e-12)
  expect_identical(golden$est$coeff.name, "AC1")

  for (metric in c("gwet_ac2_linear", "gwet_ac2_quadratic")) {
    result <- suppressWarnings(score_agreement(
      m3_ordinal_design(), "ai", "human", metrics = metric,
      inference = pair_inference(method = "none")
    ))
    ordinal <- cbind(c(1, 2, 2, 3, 2, 3), c(1, 1, 2, 2, 3, 3))
    weight <- if (metric == "gwet_ac2_linear") "linear" else "quadratic"
    golden <- irrCAC::gwet.ac1.raw(ordinal, weights = weight, categ.labels = 1:3)
    expect_equal(m3_estimate(result, metric), golden$est$coeff.val, tolerance = 1e-12)
    expect_identical(golden$est$coeff.name, "AC2")
    expect_identical(golden$est$w.name, weight)
  }
})

test_that("explicit ICC uses the support-matrix adapter and independent golden formulas", {
  skip_if_not_installed("irr", minimum_version = "0.85")
  design <- m3_continuous_design()
  spec <- pair_icc(
    "two_way_random", "absolute_agreement", "single", "rater_universe",
    pair_aggregation(method = "none")
  )
  result <- suppressWarnings(score_agreement(
    design, "ai", "human", metrics = "mae", icc = spec,
    inference = pair_inference(method = "none")
  ))
  matrix <- cbind(c(1.2, 1.8, 3.1, 4.4, 4.5), 1:5)
  irr_value <- irr::icc(matrix, model = "twoway", type = "agreement", unit = "single")

  n <- nrow(matrix); k <- ncol(matrix)
  grand <- mean(matrix)
  ms_subject <- k * sum((rowMeans(matrix) - grand)^2) / (n - 1)
  ms_rater <- n * sum((colMeans(matrix) - grand)^2) / (k - 1)
  residual <- matrix - rowMeans(matrix) - rep(colMeans(matrix), each = n) + grand
  ms_error <- sum(residual^2) / ((n - 1) * (k - 1))
  independent_icc_a1 <- (ms_subject - ms_error) /
    (ms_subject + (k - 1) * ms_error + k * (ms_rater - ms_error) / n)

  expect_equal(m3_estimate(result, "icc"), irr_value$value, tolerance = 1e-12)
  expect_equal(m3_estimate(result, "icc"), independent_icc_a1, tolerance = 1e-12)
  expect_match(result$provenance$methods$backend_id[result$estimates$method_id[result$estimates$estimand_id == "icc"] == result$provenance$methods$method_id], "irr_icc")
  expect_identical(result$plan$metric_selection$request[[2L]], paste0("icc:", spec$icc_id))
})
