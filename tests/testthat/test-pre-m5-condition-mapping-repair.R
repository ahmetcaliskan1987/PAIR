template_c_mapping_tables <- function(drop_cell = FALSE) {
  cells <- expand.grid(
    person_id = c("p01", "p02"),
    item_id = c("i01", "i02"),
    condition_id = c("c01", "c02"),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  cells$response_id <- sprintf("r%02d", seq_len(nrow(cells)))
  cells$rating_id <- paste0("a_", cells$response_id)
  cells$score <- seq_len(nrow(cells))
  if (drop_cell) cells <- cells[-1L, , drop = FALSE]
  list(
    responses = tibble::as_tibble(cells[, c("response_id", "person_id", "item_id")]),
    ratings = tibble::tibble(
      rating_id = cells$rating_id,
      response_id = cells$response_id,
      scoring_config_id = "ai",
      score = cells$score,
      rating_status = "scored"
    ),
    scoring_configs = tibble::tibble(
      scoring_config_id = "ai", source = "ai", rater_id = "model",
      model_id = "model-v1", prompt_id = "prompt-v1", score_origin = "individual_rating"
    ),
    scoring_conditions = tibble::tibble(
      condition_id = c("c01", "c02"),
      condition_label = c("Protocol one", "Protocol two")
    ),
    rating_conditions = tibble::tibble(
      rating_id = cells$rating_id,
      condition_id = cells$condition_id
    )
  )
}

template_c_mapping_design <- function(tables = template_c_mapping_tables(), facets = NULL) {
  if (is.null(facets)) {
    facets <- list(
      pair_facet("item_id", "random", "sampled item universe"),
      pair_facet("condition_id", "random", "scoring-protocol condition universe")
    )
  }
  context <- audit_context(
    purpose = "Template-C mapping contract test",
    construct = "synthetic score",
    population = "synthetic persons",
    intended_use = "software verification",
    stakes = "low",
    ai_role = "research",
    scale = pair_scale("continuous", limits = c(-100, 100)),
    facets = facets
  )
  suppressWarnings(audit_design(do.call(pair_data, tables), context, strict = FALSE))
}

test_that("scoring-condition tables are canonical, relational, and deterministic", {
  first <- template_c_mapping_design()
  tables <- template_c_mapping_tables()
  second <- template_c_mapping_design(lapply(tables, function(x) x[rev(seq_len(nrow(x))), , drop = FALSE]))

  expect_identical(first$pair_data$fingerprint, second$pair_data$fingerprint)
  expect_identical(first$pair_data$scoring_conditions$condition_id, c("c01", "c02"))
  expect_identical(first$pair_data$rating_conditions$rating_id, sort(first$pair_data$rating_conditions$rating_id))
  expect_true(all(c("scoring_conditions", "rating_conditions") %in% first$inventory$table))
})

test_that("scoring-condition mappings preserve IDs and enforce cardinality and foreign keys", {
  tables <- template_c_mapping_tables()
  tables$scoring_conditions$condition_id <- c("001", "002")
  tables$rating_conditions$condition_id <- ifelse(tables$rating_conditions$condition_id == "c01", "001", "002")
  data <- do.call(pair_data, tables)
  expect_true("001" %in% data$scoring_conditions$condition_id)
  expect_true("001" %in% data$rating_conditions$condition_id)

  duplicate <- template_c_mapping_tables()
  duplicate$rating_conditions <- vctrs::vec_rbind(
    duplicate$rating_conditions, duplicate$rating_conditions[1L, ]
  )
  expect_error(do.call(pair_data, duplicate), class = "pair_error_duplicate_rating_condition_mapping")

  bad_rating <- template_c_mapping_tables()
  bad_rating$rating_conditions$rating_id[[1L]] <- "not-a-rating"
  expect_error(do.call(pair_data, bad_rating), class = "pair_error_foreign_key_violation")

  bad_condition <- template_c_mapping_tables()
  bad_condition$rating_conditions$condition_id[[1L]] <- "not-a-condition"
  expect_error(do.call(pair_data, bad_condition), class = "pair_error_foreign_key_violation")
})

test_that("scoring-condition labels and canonical table boundaries are enforced", {
  invalid_label <- template_c_mapping_tables()
  invalid_label$scoring_conditions$condition_label[[1L]] <- "   "
  expect_error(do.call(pair_data, invalid_label), class = "pair_error_analysis_contract_violation")

  proxy_column <- template_c_mapping_tables()
  proxy_column$responses$condition_id <- "c01"
  expect_error(do.call(pair_data, proxy_column), class = "pair_error_analysis_contract_violation")
})

test_that("Template C resolves conditions only from complete canonical rating mappings", {
  design <- template_c_mapping_design()
  prepared <- PAIR:::pair_gstudy_template_c_observations(design, "ai")

  expect_identical(prepared$condition_source, "rating_conditions.condition_id")
  expect_false(prepared$proxy_derivation_permitted)
  expect_identical(prepared$divisors$divisors, c(n_i = 2L, n_c = 2L))
  expect_identical(prepared$divisors$n_cells, 8L)
  expect_setequal(prepared$scoring_conditions$condition_label, c("Protocol one", "Protocol two"))

  no_mapping <- template_c_mapping_tables()
  no_mapping$rating_conditions <- NULL
  expect_error(
    PAIR:::pair_gstudy_template_c_observations(template_c_mapping_design(no_mapping), "ai"),
    class = "pair_error_analysis_contract_violation"
  )

  incomplete_mapping <- template_c_mapping_tables()
  incomplete_mapping$rating_conditions <- incomplete_mapping$rating_conditions[-1L, ]
  expect_error(
    PAIR:::pair_gstudy_template_c_observations(template_c_mapping_design(incomplete_mapping), "ai"),
    class = "pair_error_analysis_contract_violation"
  )

  incomplete_crossing <- template_c_mapping_design(template_c_mapping_tables(drop_cell = TRUE))
  expect_error(
    PAIR:::pair_gstudy_template_c_observations(incomplete_crossing, "ai"),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("Template C requires predeclared random item and condition facets", {
  fixed_condition <- list(
    pair_facet("item_id", "random", "sampled item universe"),
    pair_facet("condition_id", "fixed", "named protocols")
  )
  expect_error(
    PAIR:::pair_gstudy_template_c_observations(
      template_c_mapping_design(facets = fixed_condition), "ai"
    ),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    PAIR:::pair_validate_gstudy_template_design(
      "person_item_condition", "person_id", c("item_id", "prompt_id")
    ),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("robustness conditions remain distinct from scoring-condition mappings", {
  tables <- template_c_mapping_tables()
  tables$conditions <- tibble::tibble(
    condition_id = "robustness-c01",
    original_response_id = tables$responses$response_id[[1L]],
    perturbed_response_id = tables$responses$response_id[[2L]],
    perturbation_type = "typo",
    expected_behavior = "invariant",
    expected_direction = "not_applicable",
    construct_review_status = "approved",
    family_id = "robustness-family"
  )
  data <- do.call(pair_data, tables)
  expect_identical(data$conditions$condition_id, "robustness-c01")
  expect_identical(data$scoring_conditions$condition_id, c("c01", "c02"))
})
