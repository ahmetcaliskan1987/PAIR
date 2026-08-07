test_that("pair_result implements the exact common top-level schema", {
  result <- m2_run_fixture()
  schema <- PAIR:::pair_result_schema()

  expect_s3_class(result, "pair_result")
  expect_identical(names(result), schema$top_level_fields)
  expect_identical(names(result$estimates), names(schema$table_prototypes$estimates))
  expect_identical(
    names(result$acceptance_evaluation),
    names(schema$table_prototypes$acceptance)
  )
  expect_identical(result$status, "complete")
  expect_true(is.na(result$reason_code))
})

test_that("method IDs are foreign keys into complete method provenance", {
  result <- m2_run_fixture()

  expect_true(all(result$estimates$method_id %in% result$provenance$methods$method_id))
  expect_true(all(c(
    "metric_definition", "weights_or_categories", "estimator_or_model",
    "missing_data_rule", "ci_method", "backend_id", "backend_version",
    "backend_parameters"
  ) %in% names(result$provenance$methods)))
})

test_that("methodology fields have lossless result locations", {
  result <- m2_run_fixture()

  expect_identical(result$plan$question, "What is the test-only dependent mean contrast?")
  expect_true(all(!is.na(result$estimates$n_units)))
  expect_true(all(!is.na(result$estimates$n_pairs)))
  expect_true(all(!is.na(result$estimates$n_clusters)))
  expect_true(all(nzchar(result$estimates$cluster_definition)))
  expect_true(all(nzchar(result$estimates$aggregation_level)))
  expect_true(all(nzchar(result$estimates$reference_policy)))
  expect_true("assumptions" %in% names(result$diagnostics))
  expect_true("interpretation_limits" %in% names(result$evidence_claim))
})

test_that("accessors return stored objects without recomputation", {
  result <- m2_run_fixture()

  expect_identical(estimates(result), result$estimates)
  expect_identical(diagnostics(result), result$diagnostics)
  expect_identical(issues(result), result$issues)
  expect_identical(acceptance(result), result$acceptance_evaluation)
  expect_identical(pair_warnings(result), result$issues[result$issues$severity == "warning", ])
  expect_identical(as.data.frame(result), as.data.frame(result$estimates))
  expect_identical(summary(result)$interpretation_limits, result$evidence_claim$interpretation_limits)
})

test_that("analysis identity is deterministic and backend-sensitive", {
  design <- m2_fixture_design()
  first <- m2_run_fixture(design)
  second <- m2_run_fixture(design)
  changed_methods <- m2_fixture_methods()
  changed_methods$backend_version <- "2"
  changed <- m2_run_fixture(design, m2_fixture_plan(design, methods = changed_methods))

  expect_identical(first$analysis_id, second$analysis_id)
  expect_match(first$analysis_id, "^analysis_[0-9a-f]{64}$")
  expect_false(identical(first$analysis_id, changed$analysis_id))
})

test_that("valid point degeneracy returns not_estimable rather than error", {
  estimator <- function(data, draw_id) PAIR:::pair_estimator_output(
    c(target_mean = NA_real_, comparator_mean = NA_real_),
    c(target_mean = "zero_variance", comparator_mean = "zero_variance")
  )
  result <- m2_run_fixture(estimator = estimator)

  expect_identical(result$status, "not_estimable")
  expect_identical(result$reason_code, "zero_variance")
  expect_true(all(result$estimates$status == "not_estimable"))
  expect_true(all(result$estimates$reason_code == "zero_variance"))
})

test_that("result contains no canonical pair_data or raw response payload", {
  result <- m2_run_fixture()
  contains_pair_data <- function(x) {
    if (inherits(x, "pair_data")) return(TRUE)
    is.list(x) && any(vapply(x, contains_pair_data, logical(1)))
  }
  expect_false(contains_pair_data(result))
  expect_false(any(c("responses", "ratings", "scoring_configs") %in% names(result)))
})

test_that("provenance is complete for common-engine reproducibility", {
  result <- m2_run_fixture()
  expect_true(all(c(
    "pair_version", "r_version", "methods", "method_registry_version",
    "backend_registry_version", "selected_backends", "seed", "rngkind",
    "requested_reps", "valid_reps", "failed_reps", "per_estimand_reps",
    "draw_source_id", "contracts", "config"
  ) %in% names(result$provenance)))
  expect_identical(result$provenance$requested_reps, 64L)
  expect_identical(sum(result$provenance$valid_reps, result$provenance$failed_reps), 64L)
})
