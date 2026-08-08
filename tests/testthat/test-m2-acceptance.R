test_that("predeclared point criterion can be met", {
  criterion <- m2_fixture_criterion(threshold = 0.5)
  result <- m2_run_fixture(m2_fixture_design(criteria = list(criterion)))

  expect_identical(acceptance(result)$verdict, "met")
  expect_identical(acceptance(result)$registration, "predeclared")
  expect_true(is.na(acceptance(result)$reason_code))
})

test_that("predeclared point criterion can be not met", {
  criterion <- m2_fixture_criterion(threshold = 1.5)
  result <- m2_run_fixture(m2_fixture_design(criteria = list(criterion)))

  expect_identical(acceptance(result)$verdict, "not_met")
  expect_false(any(c("passed", "failed") %in% names(result)))
})

test_that("CI criterion uses the same joint draw source", {
  criterion <- m2_fixture_criterion(threshold = 0.5, uncertainty_rule = "lower_ci")
  result <- m2_run_fixture(m2_fixture_design(criteria = list(criterion)))
  evaluation <- acceptance(result)

  expect_identical(evaluation$verdict, "met")
  expect_identical(evaluation$draw_source_id, result$provenance$draw_source_id)
  expect_identical(evaluation$estimand_id, "difference")
  expect_equal(
    result$artifacts$bootstrap_draws[, "difference"],
    result$artifacts$bootstrap_draws[, "target_mean"] -
      result$artifacts$bootstrap_draws[, "comparator_mean"]
  )
})

test_that("unavailable required inference makes acceptance indeterminate", {
  criterion <- m2_fixture_criterion(threshold = 0.5, uncertainty_rule = "lower_ci")
  design <- m2_fixture_design(criteria = list(criterion))
  plan <- m2_fixture_plan(
    design,
    pair_inference(reps = 20L, seed = 1L, keep_draws = TRUE, max_failure_rate = 0.04)
  )
  result <- m2_run_fixture(design, plan, m2_failure_estimator(1L))

  expect_identical(acceptance(result)$verdict, "indeterminate")
  expect_identical(acceptance(result)$reason_code, "required_inference_not_available")
})

test_that("coverage and missing policy are criterion-specific gates", {
  criterion <- m2_fixture_criterion(threshold = 0.5)
  design <- m2_fixture_design(criteria = list(criterion))
  plan <- m2_fixture_plan(design)
  missingness <- PAIR:::pair_default_missingness(plan, list(n_units = 6L))
  missingness$coverage[missingness$estimand_id == "difference"] <- 0.5
  result <- m2_run_fixture(design, plan, missingness = missingness)

  expect_identical(acceptance(result)$verdict, "indeterminate")
  expect_identical(acceptance(result)$reason_code, "minimum_coverage_not_met")

  missingness$coverage <- 1
  missingness$missing_policy[missingness$estimand_id == "difference"] <- "available_with_coverage"
  result2 <- m2_run_fixture(design, plan, missingness = missingness)
  expect_identical(acceptance(result2)$reason_code, "missing_policy_mismatch")
})

test_that("post-hoc criterion is never formally evaluated", {
  criterion <- m2_fixture_criterion(
    threshold = -999,
    uncertainty_rule = "point_estimate",
    registration = "post_hoc"
  )
  result <- m2_run_fixture(m2_fixture_design(criteria = list(criterion)))

  expect_identical(acceptance(result)$verdict, "not_evaluated")
  expect_identical(acceptance(result)$reason_code, "post_hoc_criterion")
  expect_true("post_hoc_criterion" %in% result$issues$code)
  expect_false(acceptance(result)$verdict %in% c("met", "not_met"))
})

test_that("unmatched criteria are not relabeled as formal verdicts", {
  criterion <- m2_fixture_criterion(threshold = 0.5)
  criterion$scope <- "different scope"
  design <- m2_fixture_design(criteria = list(criterion))
  result <- m2_run_fixture(design)

  expect_equal(nrow(acceptance(result)), 0L)
})

test_that("unknown uncertainty rule is a typed contract error at registration", {
  expect_error(
    pair_acceptance_criterion(
      id = "bad", module = "differences", estimand = "difference",
      metric = "mean_difference", scope = "all", operator = ">=",
      threshold = 0, uncertainty_rule = "invented_rule", min_coverage = 0.8,
      missing_policy = "require_complete", rationale = "test", owner = "test",
      version = "1", registered_at = "2026-01-01", registration = "predeclared"
    ),
    class = "pair_error_analysis_contract_violation"
  )
})
