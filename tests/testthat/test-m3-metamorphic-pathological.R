test_that("M3 public signatures match the frozen architecture", {
  expect_identical(names(formals(score_agreement)), c(
    "design", "target", "comparator", "metrics", "unit", "aggregation",
    "human_benchmark", "icc", "stratify_by", "inference"
  ))
  expect_identical(names(formals(score_differences)), c(
    "design", "target", "comparator", "metrics", "unit", "aggregation",
    "diagnostics", "standardize", "by", "inference"
  ))
  expect_identical(names(formals(score_stability)), c(
    "design", "target", "mode", "vary", "hold_constant", "comparison",
    "reference_level", "metrics", "unit", "aggregation", "pooling", "inference"
  ))
})

test_that("agreement and differences are invariant to canonical input row order", {
  design <- m3_continuous_design()
  second <- m3_design_two_sources(
    target_score = c(1.2, 1.8, 3.1, 4.4, 4.5),
    comparator_score = 1:5,
    scale = pair_scale("continuous"),
    reverse_rows = TRUE
  )
  a <- suppressWarnings(score_agreement(
    design, "ai", "human", inference = pair_inference(method = "none")
  ))
  b <- suppressWarnings(score_agreement(
    second, "ai", "human", inference = pair_inference(method = "none")
  ))
  da <- suppressWarnings(score_differences(
    design, "ai", "human", inference = pair_inference(method = "none")
  ))
  db <- suppressWarnings(score_differences(
    second, "ai", "human", inference = pair_inference(method = "none")
  ))

  expect_identical(design$data_fingerprint, second$data_fingerprint)
  expect_identical(a$plan$plan_id, b$plan$plan_id)
  expect_identical(a$estimates, b$estimates)
  expect_identical(da$plan$plan_id, db$plan$plan_id)
  expect_identical(da$estimates, db$estimates)
})

test_that("source swapping preserves symmetric metrics and reverses directional metrics", {
  design <- m3_continuous_design()
  forward_a <- suppressWarnings(score_agreement(
    design, "ai", "human", inference = pair_inference(method = "none")
  ))
  reverse_a <- suppressWarnings(score_agreement(
    design, "human", "ai", inference = pair_inference(method = "none")
  ))
  forward_d <- suppressWarnings(score_differences(
    design, "ai", "human", inference = pair_inference(method = "none")
  ))
  reverse_d <- suppressWarnings(score_differences(
    design, "human", "ai", inference = pair_inference(method = "none")
  ))

  expect_equal(m3_estimate(forward_a, "mae"), m3_estimate(reverse_a, "mae"), tolerance = 1e-15)
  expect_equal(m3_estimate(forward_a, "rmse"), m3_estimate(reverse_a, "rmse"), tolerance = 1e-15)
  expect_equal(m3_estimate(forward_a, "lin_ccc"), m3_estimate(reverse_a, "lin_ccc"), tolerance = 1e-15)
  expect_equal(m3_estimate(forward_a, "mean_paired_difference"), -m3_estimate(reverse_a, "mean_paired_difference"), tolerance = 1e-15)
  expect_equal(m3_estimate(forward_d, "mean_signed_difference"), -m3_estimate(reverse_d, "mean_signed_difference"), tolerance = 1e-15)
  expect_equal(m3_estimate(forward_d, "mae"), m3_estimate(reverse_d, "mae"), tolerance = 1e-15)
})

test_that("common affine transformation has the expected metric behavior", {
  base <- m3_continuous_design()
  transformed <- m3_design_two_sources(
    target_score = 10 + 2 * c(1.2, 1.8, 3.1, 4.4, 4.5),
    comparator_score = 10 + 2 * (1:5),
    scale = pair_scale("continuous")
  )
  a <- suppressWarnings(score_agreement(base, "ai", "human", inference = pair_inference(method = "none")))
  b <- suppressWarnings(score_agreement(transformed, "ai", "human", inference = pair_inference(method = "none")))

  expect_equal(m3_estimate(b, "mae"), 2 * m3_estimate(a, "mae"), tolerance = 1e-14)
  expect_equal(m3_estimate(b, "rmse"), 2 * m3_estimate(a, "rmse"), tolerance = 1e-14)
  expect_equal(m3_estimate(b, "mean_paired_difference"), 2 * m3_estimate(a, "mean_paired_difference"), tolerance = 1e-14)
  expect_equal(m3_estimate(b, "lin_ccc"), m3_estimate(a, "lin_ccc"), tolerance = 1e-14)
})

test_that("ordinal relabeling that preserves order leaves ordinal evidence unchanged", {
  original <- m3_ordinal_design(FALSE)
  relabeled <- m3_design_two_sources(
    target_score = c("low", "middle", "middle", "high", "middle", "high"),
    comparator_score = c("low", "low", "middle", "middle", "high", "high"),
    scale = pair_scale("ordinal", c("low", "middle", "high"), equal_spacing = FALSE)
  )
  a <- suppressWarnings(score_agreement(
    original, "ai", "human", metrics = c("auto", "category_step_distance"),
    inference = pair_inference(method = "none")
  ))
  b <- suppressWarnings(score_agreement(
    relabeled, "ai", "human", metrics = c("auto", "category_step_distance"),
    inference = pair_inference(method = "none")
  ))

  scalar <- a$estimates$metric != "transition_matrix"
  expect_equal(a$estimates$estimate[scalar], b$estimates$estimate[scalar], tolerance = 1e-15)
  expect_equal(
    sort(a$estimates$estimate[!scalar]), sort(b$estimates$estimate[!scalar]),
    tolerance = 1e-15
  )
  expect_setequal(a$estimates$metric, b$estimates$metric)
})

test_that("ordinal numeric-distance gates fail at plan construction", {
  design <- m3_ordinal_design(FALSE)
  expect_error(
    score_agreement(design, "ai", "human", metrics = "mae"),
    class = "pair_error_scale_metric_mismatch"
  )
  expect_error(
    score_differences(design, "ai", "human", metrics = "mean_signed_difference"),
    class = "pair_error_scale_metric_mismatch"
  )
  expect_error(
    score_differences(design, "ai", "human", standardize = "pooled_sd"),
    class = "pair_error_scale_metric_mismatch"
  )
  icc <- pair_icc(
    "two_way_random", "consistency", "single", "rater_universe",
    pair_aggregation(method = "none")
  )
  expect_error(
    score_agreement(design, "ai", "human", icc = icc),
    class = "pair_error_scale_metric_mismatch"
  )
})

test_that("forbidden stability ownership and RC scope are typed contract errors", {
  design <- m3_stability_design()
  expect_error(
    score_stability(design, "ai", "repeatability", "run_id", metrics = "icc"),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    score_stability(design, "ai", "repeatability", "run_id", metrics = "variance_components"),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    score_stability(
      design, "ai", "reproducibility", "run_id",
      metrics = "repeatability_coefficient"
    ),
    class = "pair_error_scale_metric_mismatch"
  )
})

test_that("degenerate valid plans return partial or not-estimable results", {
  constant <- m3_design_two_sources(
    rep(2, 6), rep(2, 6), pair_scale("continuous")
  )
  agreement <- suppressWarnings(score_agreement(
    constant, "ai", "human", inference = pair_inference(method = "none")
  ))
  differences <- suppressWarnings(score_differences(
    constant, "ai", "human", standardize = "comparator_sd",
    inference = pair_inference(method = "none")
  ))

  expect_identical(agreement$status, "partial")
  expect_identical(
    agreement$estimates$status[agreement$estimates$metric == "lin_ccc"],
    "not_estimable"
  )
  expect_identical(differences$status, "partial")
  expect_identical(
    differences$estimates$reason_code[differences$estimates$metric == "standardized_mean_difference"],
    "zero_variance"
  )
  expect_true("estimand_not_estimable" %in% issues(agreement)$code)
  expect_true("estimand_not_estimable" %in% issues(differences)$code)
})

test_that("valid selectors without matched scored units return not_estimable", {
  responses <- tibble::tibble(
    response_id = paste0("r", 1:4), person_id = paste0("p", 1:4), item_id = "i"
  )
  ratings <- tibble::tibble(
    rating_id = paste0("x", 1:4), response_id = responses$response_id,
    scoring_config_id = rep(c("ai", "human"), each = 2L),
    score = 1:4, rating_status = "scored"
  )
  configs <- tibble::tibble(
    scoring_config_id = c("ai", "human"), source = c("ai", "human"),
    rater_id = c("model", "teacher"), model_id = c("m", NA),
    prompt_id = c("p", NA), score_origin = "individual_rating"
  )
  context <- audit_context(
    "no pairs", "score", "units", "verification", "low", "research",
    pair_scale("continuous")
  )
  design <- suppressWarnings(audit_design(
    pair_data(responses, ratings, configs), context, strict = FALSE
  ))
  result <- suppressWarnings(score_agreement(
    design, "ai", "human", inference = pair_inference(method = "none")
  ))

  expect_identical(result$status, "not_estimable")
  expect_identical(result$reason_code, "no_matched_pairs")
  expect_true(all(result$estimates$status == "not_estimable"))
  expect_true(all(result$estimates$reason_code == "no_matched_pairs"))
  expect_true("estimand_not_estimable" %in% issues(result)$code)
})

test_that("single observed category is a metric-level estimability path", {
  design <- m3_design_two_sources(
    rep("yes", 8), rep("yes", 8), pair_scale("binary", c("no", "yes"), "yes")
  )
  result <- suppressWarnings(score_agreement(
    design, "ai", "human", inference = pair_inference(method = "none")
  ))

  expect_identical(result$status, "partial")
  kappa <- result$estimates[result$estimates$metric == "cohen_kappa", ]
  expect_identical(kappa$status, "not_estimable")
  expect_identical(kappa$reason_code, "single_observed_category")
  expect_equal(m3_estimate(result, "exact_agreement"), 1)
})

test_that("unscored source output is excluded and reported in denominators", {
  design <- m3_design_two_sources(
    target_score = c(1, 2, 3, 4, 5), comparator_score = c(1, 2, 3, 4, 5),
    scale = pair_scale("continuous"),
    target_status = c("scored", "scored", "unscored", "provider_failure", "scored")
  )
  result <- suppressWarnings(score_agreement(
    design, "ai", "human", metrics = "mae", inference = pair_inference(method = "none")
  ))

  expect_equal(result$estimates$n_pairs, 3L)
  expect_equal(result$missingness$required_units, 5L)
  expect_equal(result$missingness$available_units, 3L)
  expect_equal(result$missingness$excluded_units, 2L)
  expect_equal(result$missingness$coverage, .6)
  expect_identical(result$missingness$exclusion_reasons[[1L]], "unmatched_or_unscored")
})

test_that("M3 bootstrap is deterministic, joint, and preserves global RNG", {
  design <- m3_continuous_design()
  set.seed(808)
  before <- .Random.seed
  first <- suppressWarnings(score_differences(
    design, "ai", "human", metrics = c("mean_signed_difference", "mae"),
    inference = pair_inference(reps = 99L, seed = 123L, keep_draws = TRUE)
  ))
  after <- .Random.seed
  second <- suppressWarnings(score_differences(
    design, "ai", "human", metrics = c("mae", "mean_signed_difference"),
    inference = pair_inference(reps = 99L, seed = 123L, keep_draws = TRUE)
  ))

  expect_identical(before, after)
  expect_identical(first$plan$plan_id, second$plan$plan_id)
  expect_identical(first$estimates, second$estimates)
  expect_identical(first$artifacts$bootstrap_draws, second$artifacts$bootstrap_draws)
  expect_identical(first$provenance$draw_source_id, second$provenance$draw_source_id)
  expect_equal(ncol(first$artifacts$bootstrap_draws), 2L)
})

test_that("crossed person and item generalization never silently falls back", {
  facets <- list(
    pair_facet("person_id", "random", "sampled persons", sampling_unit = TRUE),
    pair_facet("item_id", "random", "sampled items", sampling_unit = TRUE)
  )
  responses <- tibble::tibble(
    response_id = paste0("r", 1:8),
    person_id = rep(paste0("p", 1:4), each = 2L),
    item_id = rep(c("i1", "i2"), 4L)
  )
  ratings <- tibble::tibble(
    rating_id = paste0("x", 1:16), response_id = rep(responses$response_id, 2L),
    scoring_config_id = rep(c("ai", "human"), each = 8L),
    score = c(rep(c(1, 2), 4), rep(c(1, 1), 4)), rating_status = "scored"
  )
  configs <- tibble::tibble(
    scoring_config_id = c("ai", "human"), source = c("ai", "human"),
    rater_id = c("model", "teacher"), model_id = c("m", NA),
    prompt_id = c("p", NA), score_origin = "individual_rating"
  )
  context <- audit_context(
    "crossed inference", "score", "units", "verification", "low", "research",
    pair_scale("continuous"), facets = facets
  )
  design <- suppressWarnings(audit_design(
    pair_data(responses, ratings, configs), context, strict = FALSE
  ))
  result <- suppressWarnings(score_agreement(
    design, "ai", "human", metrics = "mae", inference = pair_inference()
  ))

  expect_identical(result$status, "partial")
  expect_identical(result$estimates$status, "estimate_only")
  expect_identical(result$estimates$reason_code, "multiway_inference_not_supported_v0_1")
  expect_identical(result$plan$inference$cluster_definition, "item_id + person_id")
  expect_false(grepl("person-only", result$plan$inference$cluster_definition, fixed = TRUE))
})

test_that("human benchmark is never inferred from human rows alone", {
  no_reference <- suppressWarnings(score_agreement(
    m3_binary_design(), "ai", "human", inference = pair_inference(method = "none")
  ))
  expect_false(any(grepl("human_benchmark", no_reference$estimates$estimand_id)))

  n <- 6L
  responses <- tibble::tibble(
    response_id = paste0("r", seq_len(n)), person_id = paste0("p", seq_len(n)), item_id = "i"
  )
  ratings <- tibble::tibble(
    rating_id = paste0("x", seq_len(3L * n)),
    response_id = rep(responses$response_id, 3L),
    scoring_config_id = rep(c("ai", "h1", "h2"), each = n),
    score = c(1, 2, 2, 3, 3, 3, 1, 2, 2, 3, 2, 3, 1, 2, 1, 3, 3, 3),
    rating_status = "scored"
  )
  configs <- tibble::tibble(
    scoring_config_id = c("ai", "h1", "h2"), source = c("ai", "human", "human"),
    rater_id = c("model", "teacher1", "teacher2"), model_id = c("m", NA, NA),
    prompt_id = c("p", NA, NA), score_origin = "individual_rating"
  )
  reference <- pair_reference(
    "comparator", "single_rater",
    selector = pair_selector("human", rater_id = c("teacher1", "teacher2")),
    rationale = "Explicit human benchmark panel for software verification"
  )
  context <- audit_context(
    "M3 benchmark", "score", "units", "verification", "low", "research",
    pair_scale("ordinal", c("1", "2", "3")), reference = reference
  )
  design <- suppressWarnings(audit_design(pair_data(responses, ratings, configs), context, strict = FALSE))
  explicit <- suppressWarnings(score_agreement(
    design, "ai", "h1", inference = pair_inference(method = "none")
  ))

  expect_true(any(grepl("human_benchmark", explicit$estimates$estimand_id)))
  expect_true(all(c("human_benchmark_a", "human_benchmark_b") %in% names(explicit$plan$selectors)))
})

test_that("inference-validation records are present on every M3 production method", {
  result <- suppressWarnings(score_agreement(
    m3_continuous_design(), "ai", "human",
    inference = pair_inference(reps = 49L, seed = 7L)
  ))
  registry <- PAIR:::pair_inference_validation_registry()
  m3_registry <- registry[grepl("^m3-", registry$validation_id), , drop = FALSE]

  expect_true(all(!is.na(result$provenance$methods$inference_validation_id)))
  expect_true(all(result$provenance$methods$auto_inference_enabled))
  expect_true(all(result$provenance$methods$inference_validation_id %in% registry$validation_id))
  expect_true(all(m3_registry$status == "validated"))
  expect_true(all(m3_registry$auto_inference_enabled))
  expect_true(all(m3_registry$registry_version == 4L))
  expect_identical(result$plan$inference$decision, "independent_response")
})

test_that("locked M3 calibration file matches the inference registry", {
  path <- system.file("validation", "m3-inference-validation.csv", package = "PAIR")
  expect_true(nzchar(path))
  calibration <- utils::read.csv(path, stringsAsFactors = FALSE)
  registry <- PAIR:::pair_inference_validation_registry()
  m3_registry <- registry[grepl("^m3-", registry$validation_id), , drop = FALSE]

  expect_setequal(calibration$validation_id, m3_registry$validation_id)
  expect_true(all(calibration$gate == "pass"))
  expect_true(all(calibration$trials == 300L))
  expect_true(all(calibration$n_units == 200L))
  expect_true(all(calibration$bootstrap_reps == 499L))
  expect_true(all(calibration$mc_low <= calibration$nominal))
  expect_true(all(calibration$nominal <= calibration$mc_high))
  expect_true(all(calibration$failure_rate <= .05))
})
