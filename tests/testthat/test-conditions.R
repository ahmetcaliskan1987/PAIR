test_that("condition registry is versioned and has unique codes", {
  registry <- PAIR:::pair_condition_registry()

  expect_s3_class(registry, "tbl_df")
  expect_true(all(registry$registry_version == 5L))
  expect_false(anyDuplicated(registry$code) > 0L)
  expect_true(all(registry$default_severity %in% c("error", "warning", "info")))
  expect_true(all(c(
    "robustness_expectation_conflict", "criterion_unit_mismatch",
    "cut_sweep_not_registered", "criterion_target_leakage",
    "gstudy_control_unsupported", "gstudy_composite_unsupported",
    "gstudy_fixed_facet_unsupported", "gstudy_replicate_unsupported",
    "gstudy_duplicate_run_unaggregated", "duplicate_rating_condition_mapping"
  ) %in% registry$code))
})

test_that("strict promotion allowlist is frozen for v0.1", {
  expect_identical(
    PAIR:::pair_strict_condition_codes(),
    c(
      "id_numeric_coercion_unacknowledged",
      "ordered_factor_order_mismatch"
    )
  )

  never_strict <- c(
    "context_incomplete",
    "incomplete_provenance",
    "estimand_not_estimable",
    "inference_not_estimable",
    "bootstrap_failures"
  )
  expect_false(any(never_strict %in% PAIR:::pair_strict_condition_codes()))
})

test_that("typed errors carry stable class and metadata", {
  condition <- rlang::catch_cnd(
    PAIR:::pair_abort(
      "schema_missing_table",
      "Required table is missing.",
      table = "ratings"
    )
  )

  expect_s3_class(condition, "pair_error_schema_missing_table")
  expect_s3_class(condition, "pair_error")
  expect_s3_class(condition, "pair_condition")
  expect_identical(condition$code, "schema_missing_table")
  expect_identical(condition$registry_version, 5L)
  expect_identical(condition$table, "ratings")
})

test_that("typed warnings carry stable class and metadata", {
  condition <- rlang::catch_cnd(
    PAIR:::pair_warn(
      "context_incomplete",
      "Context is incomplete.",
      module = "core"
    )
  )

  expect_s3_class(condition, "pair_warning_context_incomplete")
  expect_s3_class(condition, "pair_warning")
  expect_identical(condition$code, "context_incomplete")
  expect_identical(condition$module, "core")
})

test_that("unknown condition codes cannot be signaled", {
  expect_error(
    PAIR:::pair_abort("unknown-code", "No."),
    "Unknown PAIR condition code"
  )
})
