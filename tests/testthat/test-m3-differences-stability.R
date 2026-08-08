test_that("categorical differences preserve target-minus-comparator direction", {
  result <- suppressWarnings(score_differences(
    m3_binary_design(), "ai", "human", inference = pair_inference(method = "none")
  ))

  expect_s3_class(result, "pair_differences")
  expect_equal(m3_estimate(result, "higher_proportion"), .1, tolerance = 1e-15)
  expect_equal(m3_estimate(result, "equal_proportion"), .8, tolerance = 1e-15)
  expect_equal(m3_estimate(result, "lower_proportion"), .1, tolerance = 1e-15)
  transition <- result$estimates[result$estimates$metric == "transition_probabilities", ]
  expect_equal(transition$estimate, c(.4, .1, .1, .4), tolerance = 1e-15)
  conditional <- diagnostics(result)$conditional_transition_pattern
  expect_equal(conditional$conditional_on_comparator, c(.8, .2, .2, .8), tolerance = 1e-15)
  expect_identical(
    diagnostics(result)$extreme_category_inward_movement$movement,
    "not_applicable_binary"
  )
  expect_false(any(grepl("central tendency|bias detected", result$evidence_claim$supported, ignore.case = TRUE)))
})

test_that("ordinal diagnostics remain separate and step distance is explicit", {
  auto <- suppressWarnings(score_differences(
    m3_ordinal_design(FALSE), "ai", "human", inference = pair_inference(method = "none")
  ))
  explicit <- suppressWarnings(score_differences(
    m3_ordinal_design(FALSE), "ai", "human", metrics = "category_step_distance",
    diagnostics = "none", inference = pair_inference(method = "none")
  ))

  expect_false("category_step_distance" %in% auto$estimates$metric)
  expect_equal(m3_estimate(explicit, "category_step_distance"), .5)
  expect_named(
    diagnostics(auto),
    c("assumptions", "conditional_transition_pattern", "spread_compression_pattern", "extreme_category_inward_movement")
  )
  expect_false(any(c("central_tendency", "verdict", "quality_score") %in% names(diagnostics(auto))))
  extreme <- diagnostics(auto)$extreme_category_inward_movement
  expect_equal(extreme$numerator, c(1L, 1L, 0L, 1L))
  expect_equal(extreme$denominator, c(2L, 2L, 2L, 2L))
})

test_that("continuous differences and standardization match independent formulas", {
  result <- suppressWarnings(score_differences(
    m3_continuous_design(), "ai", "human", standardize = "comparator_sd",
    inference = pair_inference(method = "none")
  ))
  target <- c(1.2, 1.8, 3.1, 4.4, 4.5)
  comparator <- 1:5
  d <- target - comparator
  slope <- stats::cov(target, comparator) / stats::var(comparator)
  intercept <- mean(target) - slope * mean(comparator)
  ba_slope <- stats::cov(d, (target + comparator) / 2) /
    stats::var((target + comparator) / 2)

  expect_equal(m3_estimate(result, "mean_signed_difference"), mean(d), tolerance = 1e-15)
  expect_equal(m3_estimate(result, "median_signed_difference"), stats::median(d), tolerance = 1e-15)
  expect_equal(m3_estimate(result, "mae"), mean(abs(d)), tolerance = 1e-15)
  expect_equal(m3_estimate(result, "rmse"), sqrt(mean(d^2)), tolerance = 1e-15)
  expect_equal(m3_estimate(result, "calibration_slope"), slope, tolerance = 1e-15)
  expect_equal(m3_estimate(result, "calibration_intercept"), intercept, tolerance = 1e-15)
  expect_equal(m3_estimate(result, "spread_compression_pattern"), stats::sd(target) / stats::sd(comparator), tolerance = 1e-15)
  expect_equal(m3_estimate(result, "bland_altman_trend"), ba_slope, tolerance = 1e-15)
  expect_equal(
    m3_estimate(result, "standardized_mean_difference"),
    mean(d) / stats::sd(comparator), tolerance = 1e-15
  )
  expect_true("conditional_mean_difference" %in% names(diagnostics(result)))
  expect_match(
    result$provenance$methods$backend_parameters[[which(result$provenance$methods$method_id ==
      "pair_standardized_mean_difference_comparator_sd_v1")]]$denominator,
    "comparator_sd"
  )
})

test_that("acceptance criteria use the same estimate and draw contract", {
  criterion <- suppressWarnings(pair_acceptance_criterion(
    id = "mean-difference-tolerance", module = "differences",
    estimand = "mean_signed_difference", metric = "mean_signed_difference",
    scope = "all matched units", operator = "within", threshold = 0,
    tolerance = c(-.5, .5), uncertainty_rule = "equivalence_interval",
    min_coverage = .9, missing_policy = "require_complete",
    rationale = "Synthetic M3 acceptance integration", owner = "tests",
    version = "1", registered_at = "2026-08-08T00:00:00Z",
    registration = "predeclared"
  ))
  design <- m3_continuous_design(list(
    acceptance_criteria = list(criterion), plan_status = "confirmatory"
  ))
  result <- suppressWarnings(score_differences(
    design, "ai", "human", metrics = "mean_signed_difference",
    inference = pair_inference(reps = 199L, seed = 91L, keep_draws = TRUE)
  ))

  expect_equal(nrow(acceptance(result)), 1L)
  expect_identical(acceptance(result)$criterion_id, "mean-difference-tolerance")
  expect_identical(acceptance(result)$verdict, "met")
  expect_identical(acceptance(result)$draw_source_id, result$provenance$draw_source_id)
  expect_true(is.matrix(result$artifacts$bootstrap_draws))
  expect_equal(
    acceptance(result)$estimate,
    m3_estimate(result, "mean_signed_difference"), tolerance = 1e-15
  )
})

test_that("repeatability coefficient and observed dispersion match hand calculations", {
  result <- suppressWarnings(score_stability(
    m3_stability_design(), "ai", mode = "repeatability", vary = "run_id",
    metrics = c("auto", "repeatability_coefficient"),
    inference = pair_inference(method = "none")
  ))
  differences <- c(1 - 1.2, 2 - 1.8, 3 - 3.3, 4 - 3.7)
  sw2 <- sum(differences^2 / 2) / 4
  rc95 <- stats::qnorm(.975) * sqrt(2) * sqrt(sw2)

  expect_s3_class(result, "pair_stability")
  expect_equal(m3_estimate(result, "repeatability_coefficient"), rc95, tolerance = 1e-14)
  expect_equal(m3_estimate(result, "condition_pair_1_2__response_switch_rate"), 1)
  expect_equal(m3_estimate(result, "condition_pair_1_2__facet_pair_coverage"), 1)
  dispersion <- diagnostics(result)$within_response_dispersion
  expect_equal(dispersion$within_response_range, abs(differences), tolerance = 1e-15)
  expect_equal(dispersion$within_response_sd, abs(differences) / sqrt(2), tolerance = 1e-15)
  expect_equal(dispersion$within_response_mad, abs(differences) / 2, tolerance = 1e-15)
  expect_false(any(result$estimates$metric %in% c("icc", "variance_components")))
  expect_false(any(result$provenance$methods$backend_id %in% c("lme4", "irr_icc")))
  expect_true(all(result$plan$conditions == c("run_id=run1", "run_id=run2")))
})

test_that("stability reference comparison and reproducibility labels are explicit", {
  scores <- rbind(
    run1 = c(1, 2, 3, 4),
    run2 = c(1.1, 2.2, 2.8, 4.1),
    run3 = c(.9, 2.1, 3.2, 3.8)
  )
  design <- m3_stability_design(scores = scores)
  result <- suppressWarnings(score_stability(
    design, "ai", mode = "reproducibility", vary = "run_id",
    comparison = "reference", reference_level = "run1",
    inference = pair_inference(method = "none")
  ))

  expect_equal(length(unique(sub("__.*", "", result$estimates$estimand_id))), 2L)
  expect_identical(diagnostics(result)$facet_contract$mode, "reproducibility")
  expect_identical(diagnostics(result)$facet_contract$reference_level, "run1")
  expect_identical(diagnostics(result)$facet_contract$pooling, "none")
  expect_match(result$evidence_claim$supported, "reproducibility")
  expect_match(result$evidence_claim$unsupported[[1L]], "random-facet")
})
