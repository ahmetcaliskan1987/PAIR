test_that("test-only repeated calibration preserves a known joint contrast", {
  design <- m2_fixture_design()
  prepared <- m2_fixture_prepared(design)
  observed <- numeric(8)
  covered <- logical(8)
  for (i in seq_len(8L)) {
    prepared$target <- prepared$comparator + 1 + c(-.2, .1, .2, -.1, .05, -.05)
    plan <- m2_fixture_plan(
      design,
      pair_inference(reps = 48L, seed = 100L + i, keep_draws = TRUE)
    )
    result <- m2_run_fixture(design, plan, prepared = prepared)
    row <- estimates(result)[estimates(result)$estimand_id == "difference", ]
    observed[[i]] <- row$estimate
    covered[[i]] <- row$conf_low <= 1 && row$conf_high >= 1
  }

  expect_equal(observed, rep(1, 8), tolerance = 1e-12)
  expect_true(all(covered))
})

test_that("simulation fixtures do not open unvalidated production auto inference", {
  design <- m2_fixture_design()
  plan <- m2_fixture_plan(design, methods = m2_fixture_methods(FALSE))
  result <- m2_run_fixture(design, plan)

  expect_identical(plan$inference$dispatch, "metric_validation_required")
  expect_identical(result$status, "partial")
  expect_true(all(result$estimates$reason_code == "inference_contract_not_validated"))
})
