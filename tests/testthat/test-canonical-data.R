test_that("pair_data builds the canonical relational class and preserves leading zeroes", {
  data <- pair_fixture_data()

  expect_s3_class(data, "pair_data")
  expect_identical(data$responses$response_id, c("001", "002"))
  expect_identical(data$schema_version, 3L)
  expect_match(data$fingerprint, "^[0-9a-f]{64}$")
  expect_identical(
    names(data)[4:10],
    c("responses", "ratings", "scoring_configs", "persons", "items", "criteria", "conditions")
  )
})

test_that("row order does not affect canonical table order or fingerprint", {
  tables <- pair_fixture_tables(include_persons = TRUE)
  first <- do.call(pair_data, tables)
  permuted <- lapply(tables, function(x) {
    if (is.null(x)) NULL else x[rev(seq_len(nrow(x))), , drop = FALSE]
  })
  second <- do.call(pair_data, permuted)

  expect_identical(first$fingerprint, second$fingerprint)
  expect_identical(first$responses, second$responses)
  expect_identical(first$ratings, second$ratings)
})

test_that("version-3 canonical fixture has a controlled golden SHA-256 fingerprint", {
  expect_identical(
    pair_fixture_data()$fingerprint,
    "d55bf3ee1f7eec153dde1e138c47bba22dbd765df56b70873129e7a934c2c545"
  )
})

test_that("numeric ID conversion warns and cannot invent leading zeroes", {
  tables <- pair_fixture_tables()
  tables$responses$response_id <- as.integer(tables$responses$response_id)
  tables$ratings$response_id <- as.integer(tables$ratings$response_id)
  captured <- capture_pair_warnings(do.call(pair_data, tables))

  expect_true("id_numeric_coercion_unacknowledged" %in% captured$codes)
  expect_identical(captured$value$responses$response_id, c("1", "2"))
  expect_false("001" %in% captured$value$responses$response_id)
})

test_that("strict audit promotes only unacknowledged numeric ID conversion", {
  tables <- pair_fixture_tables()
  tables$responses$response_id <- as.integer(tables$responses$response_id)
  tables$ratings$response_id <- as.integer(tables$ratings$response_id)
  data <- capture_pair_warnings(do.call(pair_data, tables))$value

  expect_error(
    audit_design(data, context = pair_fixture_context(), strict = TRUE),
    class = "pair_error_id_numeric_coercion_unacknowledged"
  )
})

test_that("typed missing and not_applicable tags are retained and hashed", {
  tables <- pair_fixture_tables()
  tables$ratings$exclusion_reason <- NA_character_
  attr(tables$ratings, "pair_field_status") <- list(
    exclusion_reason = c("not_applicable", "missing", "missing", "not_applicable")
  )
  first <- do.call(pair_data, tables)
  statuses <- attr(first$ratings, "pair_field_status")$exclusion_reason

  tables2 <- pair_fixture_tables()
  tables2$ratings$exclusion_reason <- NA_character_
  attr(tables2$ratings, "pair_field_status") <- list(
    exclusion_reason = rep("missing", 4L)
  )
  second <- do.call(pair_data, tables2)

  expect_true(all(statuses %in% c("missing", "not_applicable")))
  expect_false(identical(first$fingerprint, second$fingerprint))
})

test_that("invalid typed status is a stable typed error", {
  tables <- pair_fixture_tables()
  tables$ratings$exclusion_reason <- "not actually absent"
  attr(tables$ratings, "pair_field_status") <- list(
    exclusion_reason = rep("not_applicable", 4L)
  )

  expect_error(
    do.call(pair_data, tables),
    class = "pair_error_invalid_not_applicable"
  )
})

test_that("timestamps normalize to UTC while recording input timezone metadata", {
  tables <- pair_fixture_tables()
  tables$scoring_configs$scored_at <- c(
    "2026-01-01T12:00:00+03:00",
    "2026-01-01T09:00:00Z"
  )
  data <- do.call(pair_data, tables)

  expect_s3_class(data$scoring_configs$scored_at, "POSIXct")
  expect_identical(attr(data$scoring_configs$scored_at, "tzone"), "UTC")
  expect_identical(
    attr(data$scoring_configs, "pair_original_timezones")$scored_at,
    "encoded_per_value"
  )
  expect_equal(length(unique(as.double(data$scoring_configs$scored_at))), 1L)
})

test_that("timezone-free timestamps warn but do not become strict errors", {
  tables <- pair_fixture_tables()
  tables$scoring_configs$scored_at <- c("2026-01-01T12:00:00", "2026-01-01T13:00:00")
  captured <- capture_pair_warnings(do.call(pair_data, tables))

  expect_true("timestamp_timezone_unspecified" %in% captured$codes)
  design_capture <- capture_pair_warnings(
    audit_design(captured$value, scale = pair_fixture_scale(), strict = TRUE)
  )
  design <- design_capture$value
  expect_true("timestamp_timezone_unspecified" %in% design_capture$codes)
  expect_true("context_incomplete" %in% design_capture$codes)
  expect_s3_class(design, "pair_design")
})

test_that("duplicate rating primary keys are rejected", {
  tables <- pair_fixture_tables()
  tables$ratings$rating_id[[2L]] <- tables$ratings$rating_id[[1L]]

  expect_error(
    do.call(pair_data, tables),
    class = "pair_error_duplicate_rating"
  )
})

test_that("distinct rating IDs cannot mask a duplicate rating cell", {
  tables <- pair_fixture_tables()
  duplicate <- tables$ratings[1L, ]
  duplicate$rating_id <- "another-id"
  tables$ratings <- vctrs::vec_rbind(tables$ratings, duplicate)

  expect_error(
    do.call(pair_data, tables),
    class = "pair_error_duplicate_rating"
  )
})

test_that("foreign-key violations are rejected after structural validation", {
  tables <- pair_fixture_tables()
  tables$ratings$response_id[[1L]] <- "unknown"

  expect_error(
    do.call(pair_data, tables),
    class = "pair_error_foreign_key_violation"
  )
})

test_that("rating status distinguishes scored, unscored, and provider failures", {
  tables <- pair_fixture_tables(
    score = c(1, NA, 1, NA),
    rating_status = c("scored", "unscored", "scored", "provider_failure")
  )
  data <- do.call(pair_data, tables)

  expect_setequal(unique(data$ratings$rating_status), c("scored", "unscored", "provider_failure"))
  expect_error(
    pair_data(
      tables$responses,
      transform(tables$ratings, score = 1),
      tables$scoring_configs
    ),
    class = "pair_error_rating_status_score_mismatch"
  )
})

test_that("external adjudication rows require construction provenance", {
  tables <- pair_fixture_tables()
  tables$scoring_configs$score_origin[[1L]] <- "external_adjudication"

  expect_error(
    do.call(pair_data, tables),
    class = "pair_error_invalid_reference_provenance"
  )
})
