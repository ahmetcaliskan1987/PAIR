test_that("Pre-M5 contract versions have one source of truth", {
  versions <- PAIR:::pair_contract_versions()

  expect_named(
    versions,
    c(
      "condition_registry",
      "spec_schema",
      "context_schema",
      "canonical_schema",
      "design_schema",
      "design_contract",
      "analysis_plan_schema",
      "analysis_plan_contract",
      "estimand_contract",
      "backend_registry",
      "method_registry",
      "inference_validation_registry",
      "inference_contract",
      "resample_contract",
      "rng_contract",
      "acceptance_contract",
      "result_schema",
      "canonicalization",
      "fingerprint",
      "fingerprint_algorithm",
      "gstudy_control_contract",
      "gstudy_template_contract"
    )
  )
  expect_identical(versions$condition_registry, 4L)
  expect_identical(versions$spec_schema, 3L)
  expect_identical(versions$context_schema, 2L)
  expect_identical(versions$canonical_schema, 2L)
  expect_identical(versions$design_schema, 1L)
  expect_identical(versions$design_contract, 2L)
  expect_identical(versions$analysis_plan_schema, 2L)
  expect_identical(versions$analysis_plan_contract, 3L)
  expect_identical(versions$estimand_contract, 4L)
  expect_identical(versions$backend_registry, 4L)
  expect_identical(versions$method_registry, 4L)
  expect_identical(versions$inference_validation_registry, 3L)
  expect_identical(versions$result_schema, 2L)
  expect_identical(versions$canonicalization, 1L)
  expect_identical(versions$fingerprint, 1L)
  expect_identical(versions$fingerprint_algorithm, "sha256")
  expect_identical(versions$gstudy_control_contract, 1L)
  expect_identical(versions$gstudy_template_contract, 1L)
})

test_that("returned version lists cannot mutate namespace constants", {
  versions <- PAIR:::pair_contract_versions()
  versions$canonical_schema <- 999L

  expect_identical(
    PAIR:::pair_contract_version("canonical_schema"),
    2L
  )
})

test_that("unknown version names fail explicitly", {
  expect_error(
    PAIR:::pair_contract_version("not-a-version"),
    "Unknown PAIR contract version"
  )
})
