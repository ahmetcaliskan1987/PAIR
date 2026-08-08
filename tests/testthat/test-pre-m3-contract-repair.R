test_that("pair_icc records five canonical decisions with backend-independent identity", {
  single <- pair_aggregation(method = "none")
  first <- pair_icc(
    "one_way_random", "absolute_agreement", "single",
    "rater_universe", single
  )
  second <- pair_icc(
    "one_way_random", "absolute_agreement", "single",
    "rater_universe", single
  )

  expect_s3_class(first, "pair_icc_spec")
  expect_identical(first, second)
  expect_match(first$icc_id, "^icc_[0-9a-f]{64}$")
  expect_named(
    first,
    c("schema_version", "icc_id", "model", "definition", "unit", "target", "aggregation")
  )
  expect_identical(first$schema_version, 2L)
  expect_false("backend" %in% names(first))
})

test_that("pair_icc validates model, target, definition, unit, and aggregation", {
  none <- pair_aggregation(method = "none")
  average <- pair_aggregation(method = "mean", min_coverage = .8)

  expect_s3_class(
    pair_icc(
      "two_way_random", "consistency", "average",
      "rater_universe", average
    ),
    "pair_icc_spec"
  )
  expect_s3_class(
    pair_icc(
      "two_way_mixed", "consistency", "single",
      "named_raters", none
    ),
    "pair_icc_spec"
  )
  expect_error(
    pair_icc(
      "one_way_random", "consistency", "single",
      "rater_universe", none
    ),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    pair_icc(
      "two_way_random", "absolute_agreement", "single",
      "named_raters", none
    ),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    pair_icc(
      "two_way_mixed", "consistency", "single",
      "rater_universe", none
    ),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    pair_icc(
      "two_way_random", "absolute_agreement", "average",
      "rater_universe", pair_aggregation(method = "mean")
    ),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    pair_icc(
      "two_way_random", "absolute_agreement", "single",
      "rater_universe", average
    ),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    pair_icc(
      "two_way_random", "absolute_agreement", "single",
      "rater_universe", pair_aggregation(method = "none", min_coverage = .8)
    ),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    pair_icc(
      "two_way_random", "absolute_agreement", "average",
      "rater_universe",
      pair_aggregation(method = "mean", min_coverage = .8, weights = c(1, 1))
    ),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("ICC scale and production-backend gates are explicit", {
  icc <- pair_icc(
    "two_way_random", "absolute_agreement", "single", "rater_universe",
    pair_aggregation(method = "none")
  )
  expect_invisible(PAIR:::pair_validate_icc_scale(icc, pair_scale("continuous")))
  expect_invisible(PAIR:::pair_validate_icc_scale(
    icc,
    pair_scale("ordinal", c("low", "mid", "high"), equal_spacing = TRUE)
  ))
  expect_error(
    PAIR:::pair_validate_icc_scale(
      icc,
      pair_scale("ordinal", c("low", "mid", "high"))
    ),
    class = "pair_error_scale_metric_mismatch"
  )
  expect_error(
    PAIR:::pair_validate_icc_scale(
      icc,
      pair_scale("binary", c("no", "yes"), positive_category = "yes")
    ),
    class = "pair_error_scale_metric_mismatch"
  )

  unsupported <- pair_icc(
    "two_way_mixed", "absolute_agreement", "single", "named_raters",
    pair_aggregation(method = "none")
  )
  expect_error(
    PAIR:::pair_icc_backend_contract(unsupported),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("ICC support matrix maps only faithful irr combinations", {
  matrix <- PAIR:::pair_icc_support_matrix()
  expect_equal(sum(matrix$supported), 4L)
  expect_false(matrix$supported[
    matrix$model == "two_way_mixed" & matrix$definition == "absolute_agreement"
  ])

  specs <- list(
    pair_icc(
      "one_way_random", "absolute_agreement", "single", "rater_universe",
      pair_aggregation(method = "none")
    ),
    pair_icc(
      "two_way_random", "absolute_agreement", "single", "rater_universe",
      pair_aggregation(method = "none")
    ),
    pair_icc(
      "two_way_random", "consistency", "single", "rater_universe",
      pair_aggregation(method = "none")
    ),
    pair_icc(
      "two_way_mixed", "consistency", "single", "named_raters",
      pair_aggregation(method = "none")
    )
  )
  mappings <- lapply(specs, PAIR:::pair_icc_backend_contract)
  expect_identical(
    vapply(mappings, function(x) x$parameters$model, character(1)),
    c("oneway", "twoway", "twoway", "twoway")
  )
  expect_identical(
    vapply(mappings, function(x) x$parameters$type, character(1)),
    c("consistency", "agreement", "consistency", "consistency")
  )
  expect_true(all(vapply(
    mappings,
    function(x) identical(x$minimum_tested_version, "0.85"),
    logical(1)
  )))
})

test_that("locked irr mappings match independent psych reference rows", {
  skip_if_not_installed("irr", minimum_version = "0.85")
  skip_if_not_installed("psych", minimum_version = "2.6.5")
  ratings <- data.frame(
    r1 = c(1, 2, 4, 3, 5, 4, 2, 6),
    r2 = c(2, 4, 5, 4, 7, 5, 3, 7),
    r3 = c(1, 3, 6, 4, 6, 4, 2, 8)
  )
  irr_one <- irr::icc(ratings, "oneway", "consistency", "single")
  irr_random <- irr::icc(ratings, "twoway", "agreement", "single")
  irr_mixed <- irr::icc(ratings, "twoway", "consistency", "single")
  psych <- suppressWarnings(psych::ICC(ratings, lmer = FALSE)$results)

  n <- nrow(ratings)
  k <- ncol(ratings)
  grand <- mean(as.matrix(ratings))
  ss_rows <- k * sum((rowMeans(ratings) - grand)^2)
  ss_columns <- n * sum((colMeans(ratings) - grand)^2)
  ss_total <- sum((as.matrix(ratings) - grand)^2)
  ss_error <- ss_total - ss_rows - ss_columns
  ms_rows <- ss_rows / (n - 1)
  ms_columns <- ss_columns / (k - 1)
  ms_error <- ss_error / ((n - 1) * (k - 1))
  icc_c1 <- (ms_rows - ms_error) / (ms_rows + (k - 1) * ms_error)
  icc_a1 <- (ms_rows - ms_error) /
    (ms_rows + (k - 1) * ms_error + k * (ms_columns - ms_error) / n)

  expect_equal(irr_one$value, psych["Single_raters_absolute", "ICC"], tolerance = 1e-12)
  expect_equal(irr_random$value, psych["Single_random_raters", "ICC"], tolerance = 1e-12)
  expect_equal(irr_mixed$value, psych["Single_fixed_raters", "ICC"], tolerance = 1e-12)
  expect_equal(irr_random$value, icc_a1, tolerance = 1e-12)
  expect_equal(irr_mixed$value, icc_c1, tolerance = 1e-12)
  expect_equal(irr_one$lbound, psych["Single_raters_absolute", "lower bound"], tolerance = 1e-12)
  expect_equal(irr_one$ubound, psych["Single_raters_absolute", "upper bound"], tolerance = 1e-12)
  expect_equal(irr_random$lbound, psych["Single_random_raters", "lower bound"], tolerance = 1e-12)
  expect_equal(irr_random$ubound, psych["Single_random_raters", "upper bound"], tolerance = 1e-12)
  expect_equal(irr_mixed$lbound, psych["Single_fixed_raters", "lower bound"], tolerance = 1e-12)
  expect_equal(irr_mixed$ubound, psych["Single_fixed_raters", "upper bound"], tolerance = 1e-12)
})

test_that("explicit optional backend absence uses the stable typed condition", {
  missing <- list(
    backend_id = "fixture_missing_backend",
    package = "PAIRBackendDefinitelyMissing",
    minimum_tested_version = "1.0"
  )
  expect_error(
    PAIR:::pair_require_backend(missing),
    class = "pair_error_backend_not_available"
  )
})

test_that("metric selection implements auto, additive optional, and explicit-only semantics", {
  ordinal <- pair_scale("ordinal", c("low", "mid", "high"))
  auto <- PAIR:::pair_normalize_metric_selection(
    "auto", "differences", ordinal
  )
  additive <- PAIR:::pair_normalize_metric_selection(
    c("category_step_distance", "auto"), "differences", ordinal
  )
  explicit <- PAIR:::pair_normalize_metric_selection(
    "category_step_distance", "differences", ordinal
  )

  expect_identical(auto$selection_mode, "auto")
  expect_false("category_step_distance" %in% auto$metrics)
  expect_identical(additive$selection_mode, "auto_plus_explicit")
  expect_true("category_step_distance" %in% additive$metrics)
  expect_identical(explicit$selection_mode, "explicit_only")
  expect_identical(explicit$metrics, "category_step_distance")
  expect_false(identical(auto$selection_id, additive$selection_id))
})

test_that("metric selection is order-invariant and removes duplicates", {
  continuous <- pair_scale("continuous")
  first <- PAIR:::pair_normalize_metric_selection(
    c("rmse", "mae", "rmse"), "agreement", continuous
  )
  second <- PAIR:::pair_normalize_metric_selection(
    c("mae", "rmse"), "agreement", continuous
  )

  expect_identical(first, second)
  expect_identical(first$metrics, c("mae", "rmse"))
  expect_identical(first$method_contracts, second$method_contracts)
  expect_error(
    PAIR:::pair_normalize_metric_selection(
      "not_a_metric", "agreement", continuous
    ),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    PAIR:::pair_normalize_metric_selection(
      "mae", "agreement",
      pair_scale("ordinal", c("low", "mid", "high"))
    ),
    class = "pair_error_scale_metric_mismatch"
  )
})

test_that("analysis plans preserve canonical metric selection", {
  design <- m2_fixture_design()
  scale <- design$scale
  first_selection <- PAIR:::pair_normalize_metric_selection(
    c("rmse", "mae"), "differences", scale
  )
  second_selection <- PAIR:::pair_normalize_metric_selection(
    c("mae", "rmse"), "differences", scale
  )
  method <- PAIR:::pair_method_record(
    "pre_m3_metric_contract", "Contract-only metric", "not executed", "matched pairs",
    backend_id = "pair_contract", backend_version = "2"
  )
  estimands <- data.frame(
    estimand_id = c("mae", "rmse"),
    metric = c("mae", "rmse"),
    method_id = "pre_m3_metric_contract",
    primary = TRUE,
    required = TRUE,
    stratum = NA_character_
  )
  build <- function(selection) PAIR:::pair_build_analysis_plan(
    design = design,
    question = "Which contract-only metrics were selected?",
    module = "differences",
    target = "ai",
    comparator = "human",
    scope = "contract-only",
    estimands = estimands,
    methods = method,
    metric_selection = selection,
    inference = pair_inference(method = "none"),
    contrasts = NULL
  )
  first <- build(first_selection)
  second <- build(second_selection)

  expect_identical(first$plan_id, second$plan_id)
  expect_identical(first$metric_selection, first_selection)
  expect_identical(first$auto_dispatch, first_selection$auto_dispatch)
  expect_identical(first$schema_version, 2L)
  expect_identical(first$contract_version, 2L)
})

test_that("category step distance is a public metric route, not a diagnostic", {
  ordinal <- pair_scale("ordinal", c("low", "mid", "high"))
  selection <- PAIR:::pair_normalize_metric_selection(
    c("auto", "category_step_distance"), "differences", ordinal
  )
  diagnostic_contract <- PAIR:::pair_differences_diagnostic_contract(ordinal)

  expect_true("category_step_distance" %in% selection$metrics)
  expect_false("category_step_distance" %in% diagnostic_contract$auto)
  expect_identical(
    diagnostic_contract$explicitly_not_diagnostics,
    "category_step_distance"
  )
  definition <- selection$method_contracts[
    selection$method_contracts$metric == "category_step_distance",
  ]
  expect_identical(definition$method_id, "pair_category_step_distance_v1")
  expect_match(definition$formula, "abs\\(index")
})

test_that("repeatability coefficient is explicit and correctly gated", {
  continuous <- pair_scale("continuous")
  auto <- PAIR:::pair_normalize_metric_selection(
    "auto", "stability", continuous, mode = "repeatability"
  )
  repeatability <- PAIR:::pair_normalize_metric_selection(
    c("auto", "repeatability_coefficient"),
    "stability", continuous, mode = "repeatability"
  )
  expect_false("repeatability_coefficient" %in% auto$metrics)
  expect_true("repeatability_coefficient" %in% repeatability$metrics)
  expect_true(all(c(
    "within_response_range", "within_response_sd", "within_response_mad"
  ) %in% auto$metrics))
  expect_identical(
    auto$method_contracts$method_id,
    c(
      "pair_within_response_mad_v1",
      "pair_within_response_range_v1",
      "pair_within_response_sd_v1"
    )
  )
  rc_contract <- repeatability$method_contracts[
    repeatability$method_contracts$metric == "repeatability_coefficient",
  ]
  expect_identical(
    rc_contract$method_id,
    "pair_repeatability_coefficient_rc95_v1"
  )
  expect_match(rc_contract$formula, "stats::qnorm\\(0.975\\) \\* sqrt\\(2\\)")

  expect_error(
    PAIR:::pair_normalize_metric_selection(
      "repeatability_coefficient", "stability", continuous,
      mode = "reproducibility"
    ),
    class = "pair_error_scale_metric_mismatch"
  )
  expect_error(
    PAIR:::pair_normalize_metric_selection(
      "repeatability_coefficient", "stability",
      pair_scale("ordinal", c("low", "mid", "high")),
      mode = "repeatability"
    ),
    class = "pair_error_scale_metric_mismatch"
  )
  for (removed in c("icc", "variance_components")) {
    expect_error(
      PAIR:::pair_normalize_metric_selection(
        removed, "stability", continuous, mode = "repeatability"
      ),
      class = "pair_error_analysis_contract_violation"
    )
  }
})

test_that("AC1 and AC2 are explicit scale-gated adapter metrics", {
  binary <- pair_scale("binary", c("no", "yes"), positive_category = "yes")
  ordinal <- pair_scale("ordinal", c("low", "mid", "high", "very_high"))
  continuous <- pair_scale("continuous")

  binary_auto <- PAIR:::pair_normalize_metric_selection("auto", "agreement", binary)
  ordinal_auto <- PAIR:::pair_normalize_metric_selection("auto", "agreement", ordinal)
  expect_false("gwet_ac1" %in% binary_auto$metrics)
  expect_false(any(grepl("^gwet_ac2", ordinal_auto$metrics)))
  expect_true("gwet_ac1" %in% PAIR:::pair_normalize_metric_selection(
    "gwet_ac1", "agreement", binary
  )$metrics)
  expect_true("gwet_ac2_linear" %in% PAIR:::pair_normalize_metric_selection(
    "gwet_ac2_linear", "agreement", ordinal
  )$metrics)
  expect_error(
    PAIR:::pair_normalize_metric_selection(
      "gwet_ac1", "agreement", continuous
    ),
    class = "pair_error_scale_metric_mismatch"
  )
  expect_error(
    PAIR:::pair_normalize_metric_selection(
      "gwet_ac2_quadratic", "agreement", continuous
    ),
    class = "pair_error_scale_metric_mismatch"
  )

  ac1 <- PAIR:::pair_ac_backend_contract("gwet_ac1", binary)
  ac2 <- PAIR:::pair_ac_backend_contract("gwet_ac2_quadratic", ordinal)
  expect_identical(ac1$parameters$weights, "unweighted")
  expect_identical(ac1$expected_coefficient_name, "AC1")
  expect_identical(ac2$parameters$weights, "quadratic")
  expect_identical(ac2$parameters$categ.labels, 1:4)
  expect_identical(ac2$expected_coefficient_name, "AC2")
})

test_that("locked irrCAC mapping preserves all canonical categories", {
  skip_if_not_installed("irrCAC", minimum_version = "1.4")
  ordinal <- pair_scale("ordinal", c("low", "mid", "high", "very_high"))
  ratings <- data.frame(first = c(1, 2, 3, 1), second = c(1, 3, 3, 1))
  for (metric in c("gwet_ac2_linear", "gwet_ac2_quadratic")) {
    contract <- PAIR:::pair_ac_backend_contract(metric, ordinal)
    result <- irrCAC::gwet.ac1.raw(
      ratings,
      weights = contract$parameters$weights,
      categ.labels = contract$parameters$categ.labels
    )
    expect_identical(result$est$coeff.name, "AC2")
    expect_identical(result$est$w.name, contract$expected_weight_name)
    expect_identical(result$categories, as.character(1:4))
  }

  binary <- pair_scale("binary", c("no", "yes"), positive_category = "yes")
  contract <- PAIR:::pair_ac_backend_contract("gwet_ac1", binary)
  result <- irrCAC::gwet.ac1.raw(
    data.frame(first = c(1, 1, 2), second = c(1, 2, 2)),
    weights = contract$parameters$weights,
    categ.labels = contract$parameters$categ.labels
  )
  expect_identical(result$est$coeff.name, "AC1")
  expect_identical(result$categories, as.character(1:2))
})
