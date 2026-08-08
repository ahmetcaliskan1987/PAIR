test_that("audit_design produces the frozen pair_design contract", {
  design <- audit_design(pair_fixture_data(), context = pair_fixture_context())
  required <- c(
    "design_id", "schema_version", "data_fingerprint", "context", "pair_data",
    "scale", "inventory", "pair_map", "coverage", "missingness", "structure",
    "dependency", "eligible_modules", "blocked_modules", "issues",
    "normalization_log", "arguments"
  )

  expect_s3_class(design, "pair_design")
  expect_true(all(required %in% names(design)))
  expect_match(design$design_id, "^design_[0-9a-f]{64}$")
  expect_identical(
    design$design_id,
    "design_21d5db78af9a5eb241d997a2f5534f386fc5365a24339dfc2c6de83f0468dcd3"
  )
  expect_identical(design$data_fingerprint, design$pair_data$fingerprint)
  expect_equal(nrow(design$pair_map), 2L)
})

test_that("CLI context fallback remains a warning under strict mode", {
  expect_warning(
    design <- audit_design(
      pair_fixture_data(), context = NULL, scale = pair_fixture_scale(), strict = TRUE
    ),
    class = "pair_warning_context_incomplete"
  )

  expect_identical(design$context$status, "incomplete")
  expect_true("context_incomplete" %in% design$issues$code)
})

test_that("scale/category mismatch is a typed semantic error", {
  data <- pair_fixture_data(score = c(1, 3, 1, 2))

  expect_error(
    audit_design(data, context = pair_fixture_context()),
    class = "pair_error_scale_value_mismatch"
  )
})

test_that("factor-order mismatch normalizes or promotes by strict contract", {
  score <- ordered(c("1", "2", "1", "2"), levels = c("2", "1"))
  data <- pair_fixture_data(score = score)
  context <- pair_fixture_context()

  expect_error(
    audit_design(data, context = context, strict = TRUE),
    class = "pair_error_ordered_factor_order_mismatch"
  )
  expect_warning(
    design <- audit_design(data, context = context, strict = FALSE),
    class = "pair_warning_ordered_factor_order_mismatch"
  )
  expect_identical(levels(design$pair_data$ratings$score), c("1", "2"))
})

test_that("source-specific missingness is retained as a stable issue", {
  tables <- pair_fixture_tables(
    score = c(1, 2, 1, NA),
    rating_status = c("scored", "scored", "scored", "parse_failure")
  )
  data <- do.call(pair_data, tables)

  expect_warning(
    design <- audit_design(data, context = pair_fixture_context(), strict = TRUE),
    class = "pair_warning_source_specific_missingness"
  )
  expect_true("source_specific_missingness" %in% design$issues$code)
  expect_true(all(c("scored", "parse_failure") %in% design$missingness$rating_status))
})

test_that("required provenance can warn without blocking design construction", {
  context <- pair_fixture_context(
    provenance_requirements = list(model_version = "required")
  )

  expect_warning(
    design <- audit_design(pair_fixture_data(), context = context, strict = TRUE),
    class = "pair_warning_incomplete_provenance"
  )
  expect_s3_class(design, "pair_design")
  expect_true("incomplete_provenance" %in% design$issues$code)
})

test_that("flat duplicate rating cells fail before rating-ID derivation", {
  flat <- tibble::tibble(
    response_id = c("001", "001"), person_id = c("p1", "p1"),
    item_id = c("i1", "i1"), scoring_config_id = c("h", "h"),
    score = c(1, 1), rating_status = c("scored", "scored"),
    source = c("human", "human"), rater_id = c("teacher", "teacher"),
    score_origin = c("individual_rating", "individual_rating")
  )

  expect_error(
    audit_design(flat, context = pair_fixture_context(), format = "flat"),
    class = "pair_error_duplicate_rating"
  )
})

test_that("flat ID derivation is deterministic and not row-based", {
  flat <- tibble::tibble(
    person_id = c("p1", "p2", "p1", "p2"),
    item_id = c("i1", "i1", "i1", "i1"),
    scoring_config_id = c("h", "h", "a", "a"),
    score = c(1, 2, 1, 2), rating_status = "scored",
    source = c("human", "human", "ai", "ai"),
    rater_id = c("teacher", "teacher", "model", "model"),
    model_id = c(NA, NA, "m1", "m1"),
    score_origin = "individual_rating"
  )
  first <- audit_design(
    flat, context = pair_fixture_context(), format = "flat",
    response_id_policy = "derive_person_item"
  )
  second <- audit_design(
    flat[rev(seq_len(nrow(flat))), ], context = pair_fixture_context(), format = "flat",
    response_id_policy = "derive_person_item"
  )

  expect_identical(first$data_fingerprint, second$data_fingerprint)
  expect_identical(first$pair_data$ratings$rating_id, second$pair_data$ratings$rating_id)
})

test_that("flat mapping can explicitly acknowledge numeric ID semantics", {
  flat <- tibble::tibble(
    rid = c(1, 2, 1, 2), pid = c(1, 2, 1, 2), iid = c(10, 10, 10, 10),
    cfg = c(1, 1, 2, 2), score = c(1, 2, 1, 2), status = "scored",
    source = c("human", "human", "ai", "ai"),
    rater_id = c("teacher", "teacher", "model", "model"),
    score_origin = "individual_rating"
  )
  mapping <- list(
    response_id = list(column = "rid", numeric_id = TRUE),
    person_id = list(column = "pid", numeric_id = TRUE),
    item_id = list(column = "iid", numeric_id = TRUE),
    scoring_config_id = list(column = "cfg", numeric_id = TRUE),
    score = "score", rating_status = "status", source = "source",
    rater_id = "rater_id", score_origin = "score_origin"
  )
  captured <- capture_pair_warnings(audit_design(
    flat, context = pair_fixture_context(), mapping = mapping, format = "flat"
  ))

  expect_false("id_numeric_coercion_unacknowledged" %in% captured$codes)
  expect_identical(captured$value$pair_data$responses$response_id, c("1", "2"))
})

test_that("privacy-policy absence blocks groups without aborting other modules", {
  context <- capture_pair_warnings(
    pair_fixture_context(groups = pair_fixture_group())
  )$value
  design <- capture_pair_warnings(
    audit_design(pair_fixture_data(include_persons = TRUE), context = context)
  )$value
  group_block <- design$blocked_modules[design$blocked_modules$module == "groups", ]

  expect_identical(group_block$reason_code, "privacy_policy_required")
  expect_true(design$eligible_modules$eligible[design$eligible_modules$module == "agreement"])
})

test_that("coarse eligibility exposes stable blocked-module reasons", {
  design <- audit_design(pair_fixture_data(), context = pair_fixture_context())

  expect_true(all(c("agreement", "differences") %in%
    design$eligible_modules$module[design$eligible_modules$eligible]))
  expect_true(all(c(
    "repeated_measure_structure_missing", "condition_table_missing",
    "criterion_table_missing", "group_contract_missing",
    "decision_policy_missing", "gstudy_scale_ineligible"
  ) %in% design$blocked_modules$reason_code))
  expect_identical(
    design$eligible_modules$lifecycle[design$eligible_modules$module == "generalizability"],
    "experimental"
  )
})

test_that("privacy, decisions, relations, and G-study eligibility use explicit contracts", {
  tables <- pair_fixture_tables(include_persons = TRUE)
  tables$responses$item_id[[2L]] <- "i02"
  tables$criteria <- tibble::tibble(
    criterion_id = "c1", unit = "response", unit_id = "001", value = 1
  )
  tables$items <- tibble::tibble(item_id = c("i01", "i02"))
  data <- do.call(pair_data, tables)
  context <- pair_fixture_context(
    scale = pair_scale("ordinal", c("1", "2"), equal_spacing = TRUE),
    groups = list(specs = pair_fixture_group(), privacy = pair_privacy(2)),
    decision_policy = pair_decision_policy(
      1.5, "lower_inclusive", "response", labels = c("below", "at_or_above")
    ),
    external_criteria = pair_fixture_criterion(
      scale = pair_scale("ordinal", c("1", "2"), equal_spacing = TRUE)
    ),
    facets = pair_facet("item_id", "random", "target items")
  )
  design <- audit_design(data, context = context)

  for (module in c("relations", "groups", "decisions", "generalizability")) {
    expect_true(design$eligible_modules$eligible[design$eligible_modules$module == module])
  }
})

test_that("structural validation precedes relational and semantic validation", {
  tables <- pair_fixture_tables()
  tables$ratings$rating_id <- NULL
  tables$ratings$response_id[[1L]] <- "unknown"
  tables$ratings$score[[1L]] <- 999

  expect_error(
    do.call(pair_data, tables),
    class = "pair_error_schema_missing_column"
  )
})
