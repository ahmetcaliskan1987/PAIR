test_that("canonical schema prototype has frozen table order", {
  schema <- PAIR:::pair_canonical_schema()

  expect_s3_class(schema, "pair_schema_prototype")
  expect_identical(schema$schema_version, 3L)
  expect_identical(schema$canonicalization_version, 2L)
  expect_identical(
    schema$table_order,
    c(
      "responses",
      "ratings",
      "scoring_configs",
      "persons",
      "items",
      "criteria",
      "conditions", "scoring_conditions", "rating_conditions"
    )
  )
  expect_identical(names(schema$tables), schema$table_order)
})

test_that("canonical table prototypes expose baseline keys and fields", {
  schema <- PAIR:::pair_canonical_schema()

  expect_identical(schema$tables$responses$primary_key, "response_id")
  expect_identical(schema$tables$ratings$primary_key, "rating_id")
  expect_identical(schema$tables$scoring_conditions$primary_key, "condition_id")
  expect_identical(schema$tables$rating_conditions$primary_key, "rating_id")
  expect_identical(
    schema$tables$scoring_configs$primary_key,
    "scoring_config_id"
  )
  expect_true(
    all(
      c("response_id", "person_id", "item_id") %in%
        names(schema$tables$responses$prototype)
    )
  )
  expect_true(
    all(
      c("score_origin", "construction_process_id") %in%
        names(schema$tables$scoring_configs$prototype)
    )
  )
  expect_s3_class(schema$tables$ratings$prototype, "tbl_df")
  expect_equal(nrow(schema$tables$ratings$prototype), 0L)
})

test_that("canonical schema records reference-construction origins", {
  origins <- PAIR:::pair_canonical_schema()$allowed_values$score_origin

  expect_true("external_consensus" %in% origins)
  expect_true("external_adjudication" %in% origins)
  expect_false("consensus" %in% origins)
  expect_false("adjudicated" %in% origins)
})

test_that("result schema maps required methodology fields", {
  schema <- PAIR:::pair_result_schema()
  estimate_names <- names(schema$table_prototypes$estimates)

  expect_s3_class(schema, "pair_result_schema_prototype")
  expect_identical(schema$schema_version, 2L)
  expect_true(
    all(
      c(
        "n_units",
        "n_pairs",
        "n_clusters",
        "cluster_definition",
        "aggregation_level",
        "reference_policy",
        "method_id",
        "status",
        "reason_code"
      ) %in% estimate_names
    )
  )
  expect_true("plan" %in% schema$top_level_fields)
  expect_true("evidence_claim" %in% schema$top_level_fields)
  expect_true("not_estimable" %in% schema$result_status)
  expect_true("estimate_only" %in% schema$estimate_status)
  expect_true("suppressed" %in% schema$estimate_status)
  expect_identical(
    schema$warning_source,
    "issues[severity == 'warning', ]"
  )
})
