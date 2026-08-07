test_that("partial bootstrap failures are retained and warned below limit", {
  design <- m2_fixture_design()
  plan <- m2_fixture_plan(
    design,
    pair_inference(reps = 20L, seed = 33L, keep_draws = TRUE, max_failure_rate = 0.10)
  )
  result <- m2_run_fixture(design, plan, m2_failure_estimator(1L))

  expect_identical(result$status, "complete")
  expect_true(all(result$estimates$status == "complete"))
  expect_true(all(result$provenance$per_estimand_reps$failed_reps == 1L))
  expect_true("bootstrap_failures" %in% result$issues$code)
  expect_true("bootstrap_failures" %in% pair_warnings(result)$code)
  failures <- result$issues$details[[match("bootstrap_failures", result$issues$code)]]$failures
  expect_true(all(c("draw_id", "estimand_id", "reason_code") %in% names(failures)))
  expect_true(all(failures$reason_code == "zero_variance"))
})

test_that("bootstrap failure limit preserves point estimates and makes result partial", {
  design <- m2_fixture_design()
  plan <- m2_fixture_plan(
    design,
    pair_inference(reps = 20L, seed = 33L, keep_draws = TRUE, max_failure_rate = 0.04)
  )
  result <- m2_run_fixture(design, plan, m2_failure_estimator(1L))

  expect_identical(result$status, "partial")
  expect_identical(result$reason_code, "bootstrap_failure_limit")
  expect_true(all(is.finite(result$estimates$estimate)))
  expect_true(all(result$estimates$status == "estimate_only"))
  expect_true(all(result$estimates$reason_code == "bootstrap_failure_limit"))
  expect_true(all(is.na(result$estimates$conf_low)))
})

test_that("draw failure registry rejects unlabeled degeneracy", {
  expect_error(
    PAIR:::pair_estimator_output(c(a = NA_real_)),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    PAIR:::pair_estimator_output(c(a = NA_real_), c(a = "unknown_failure")),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("unexpected backend warnings are translated to one typed error", {
  estimator <- function(data, draw_id) {
    warning("untranslated backend warning")
    c(target_mean = 1, comparator_mean = 0)
  }
  expect_error(
    m2_run_fixture(estimator = estimator),
    class = "pair_error_backend_failure"
  )
})

test_that("valid estimability reason registry contains the frozen baseline", {
  expect_true(all(c(
    "no_matched_pairs", "insufficient_units", "insufficient_clusters",
    "single_observed_category", "zero_variance", "empty_stratum",
    "bootstrap_failure_limit", "singular_model",
    "nonidentifiable_variance_component",
    "multiway_inference_not_supported_v0_1"
  ) %in% PAIR:::pair_estimability_reason_codes()))
})
