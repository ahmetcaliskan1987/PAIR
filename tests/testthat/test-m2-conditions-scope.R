test_that("M1 condition registry and strict allowlist remain frozen", {
  registry <- PAIR:::pair_condition_registry()
  expect_true(all(registry$registry_version == 5L))
  expect_identical(
    PAIR:::pair_strict_condition_codes(),
    c("id_numeric_coercion_unacknowledged", "ordered_factor_order_mismatch")
  )
  expect_false(any(c(
    "context_incomplete", "incomplete_provenance", "bootstrap_failures",
    "estimand_not_estimable", "inference_not_estimable", "post_hoc_criterion"
  ) %in% PAIR:::pair_strict_condition_codes()))
})

test_that("common-engine issues signal once per public boundary key", {
  design <- m2_fixture_design()
  plan <- m2_fixture_plan(
    design,
    pair_inference(reps = 20L, seed = 1L, max_failure_rate = 0.10)
  )
  captured <- capture_pair_warnings(
    PAIR:::pair_run_common_engine(
      design, plan, m2_fixture_prepared(design), m2_failure_estimator(1L),
      counts = list(n_units = 6L, n_pairs = 6L), signal = TRUE
    )
  )

  expect_identical(sum(captured$codes == "bootstrap_failures"), 1L)
  expect_true("bootstrap_failures" %in% captured$value$issues$code)
})

test_that("warnings accessor has issues as its only source", {
  design <- m2_fixture_design()
  plan <- m2_fixture_plan(
    design,
    pair_inference(reps = 20L, seed = 1L, max_failure_rate = 0.10)
  )
  result <- m2_run_fixture(design, plan, m2_failure_estimator(1L))

  expect_identical(pair_warnings(result), issues(result)[issues(result)$severity == "warning", ])
  expect_false("warnings" %in% names(result))
})

test_that("M4 adds frozen stable modules without later evidence, UI, or result constructor APIs", {
  exports <- getNamespaceExports("PAIR")
  expect_true(all(c(
    "estimates", "diagnostics", "issues", "pair_warnings", "acceptance",
    "score_agreement", "score_differences", "score_stability",
    "score_robustness", "score_relations", "group_diagnostics",
    "decision_concordance"
  ) %in% exports))
  expect_false(any(c(
    "score_gstudy", "score_dstudy",
    "pair_result", "pair_analysis_plan", "run_app"
  ) %in% exports))
})

test_that("M4 source contains no compiled, Shiny, later evidence, or parallel engine", {
  root <- testthat::test_path("..", "..")
  expect_false(dir.exists(file.path(root, "src")))
  expect_false(file.exists(file.path(root, "R", "shiny.R")))
  score_exports <- grep("^score_", getNamespaceExports("PAIR"), value = TRUE)
  expect_setequal(score_exports, c(
    "score_agreement", "score_differences", "score_stability",
    "score_robustness", "score_relations"
  ))
  expect_false(any(c("shiny", "lme4", "parallel") %in% loadedNamespaces()))
})
