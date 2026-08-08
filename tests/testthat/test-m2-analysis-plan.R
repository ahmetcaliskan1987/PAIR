test_that("analysis plans are canonical, versioned, and deterministic", {
  design <- m2_fixture_design()
  first <- m2_fixture_plan(design)
  second <- m2_fixture_plan(design)

  expect_s3_class(first, "pair_analysis_plan")
  expect_identical(first, second)
  expect_match(first$plan_id, "^plan_[0-9a-f]{64}$")
  expect_identical(first$design_id, design$design_id)
  expect_identical(first$data_fingerprint, design$data_fingerprint)
  expect_identical(first$schema_version, 2L)
  expect_identical(first$contract_version, 2L)
  expect_true(all(c(
    "question", "module", "target", "comparator", "scope", "unit",
    "reference_policy", "estimands", "metric_selection", "aggregation", "inference",
    "selectors", "strata", "conditions", "contracts", "methods"
  ) %in% names(first)))
  expect_true(all(c(
    "estimand", "backend_registry", "method_registry", "inference",
    "resample", "rng", "acceptance"
  ) %in% names(first$contracts)))
})

test_that("semantic method or backend changes alter plan identity", {
  design <- m2_fixture_design()
  first <- m2_fixture_plan(design)
  changed <- m2_fixture_methods()
  changed$backend_version <- "2"
  second <- m2_fixture_plan(design, methods = changed)

  expect_false(identical(first$plan_id, second$plan_id))
})

test_that("plan estimands and contrasts are normalized independent of input order", {
  design <- m2_fixture_design()
  methods <- m2_fixture_methods()
  estimands <- m2_fixture_estimands()
  build <- function(index) PAIR:::pair_build_analysis_plan(
    design = design,
    question = "What is the test-only dependent mean contrast?",
    module = "differences",
    target = "ai", comparator = "human", scope = "all",
    estimands = estimands[index, ], methods = methods,
    inference = pair_inference(reps = 32L, seed = 9L),
    contrasts = list(difference = c(comparator_mean = -1, target_mean = 1))
  )

  expect_identical(build(1:3)$plan_id, build(3:1)$plan_id)
})

test_that("analysis plan rejects invalid contracts but preserves valid inference refusal", {
  design <- m2_fixture_design()
  expect_error(
    PAIR:::pair_build_analysis_plan(
      design, "question", "differences", NULL, "human", "all",
      estimands = m2_fixture_estimands(), methods = m2_fixture_methods()
    ),
    class = "pair_error_analysis_contract_violation"
  )

  plan <- m2_fixture_plan(design, methods = m2_fixture_methods(FALSE))
  expect_identical(plan$inference$status, "not_estimable")
  expect_identical(plan$inference$reason_code, "inference_contract_not_validated")
})

test_that("auto inference dispatches by frozen observable design", {
  independent <- m2_fixture_plan(m2_fixture_design(repeated_person = FALSE))
  person <- m2_fixture_plan(m2_fixture_design(repeated_person = TRUE))
  expect_identical(independent$inference$cluster, "response_id")
  expect_identical(independent$inference$decision, "independent_response")
  expect_identical(person$inference$cluster, "person_id")

  item_facet <- pair_facet("item_id", "random", "sampled items", sampling_unit = TRUE)
  item <- m2_fixture_plan(m2_fixture_design(facets = list(item_facet)))
  expect_identical(item$inference$cluster, "item_id")

  nested_facets <- list(
    pair_facet("person_id", "random", "sampled persons", sampling_unit = TRUE),
    pair_facet("school_id", "random", "sampled schools", sampling_unit = TRUE)
  )
  nested <- m2_fixture_plan(m2_fixture_design(facets = nested_facets))
  expect_identical(nested$inference$cluster, "school_id")
  expect_identical(nested$inference$decision, "nested_higher_cluster")
})

test_that("crossed sampled person and item universes refuse multiway CI", {
  facets <- list(
    pair_facet("person_id", "random", "sampled persons", sampling_unit = TRUE),
    pair_facet("item_id", "random", "sampled items", sampling_unit = TRUE)
  )
  plan <- m2_fixture_plan(m2_fixture_design(facets = facets))

  expect_identical(plan$inference$status, "not_estimable")
  expect_null(plan$inference$cluster)
  expect_identical(
    plan$inference$reason_code,
    "multiway_inference_not_supported_v0_1"
  )
})

test_that("explicit crossed cluster bootstrap remains a typed contract error", {
  expect_error(
    pair_inference(
      method = "cluster_bootstrap",
      clusters = c("person_id", "item_id")
    ),
    class = "pair_error_analysis_contract_violation"
  )
})
