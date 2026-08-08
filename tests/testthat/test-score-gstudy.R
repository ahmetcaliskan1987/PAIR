gstudy_tables <- function(template = c("one_facet", "two_facet", "person_item_condition"),
                          n_person = 10L, n_a = 4L, n_b = 3L, drop_cell = FALSE) {
  template <- match.arg(template)
  cells <- if (template == "one_facet") {
    expand.grid(person_id = sprintf("p%02d", seq_len(n_person)), task_id = sprintf("f%02d", seq_len(n_a)), stringsAsFactors = FALSE)
  } else {
    expand.grid(person_id = sprintf("p%02d", seq_len(n_person)), item_id = sprintf("i%02d", seq_len(n_a)), condition_id = sprintf("c%02d", seq_len(n_b)), stringsAsFactors = FALSE)
  }
  if (drop_cell) cells <- cells[-1L, , drop = FALSE]
  if (template == "one_facet") cells$item_id <- cells$task_id
  cells$response_id <- sprintf("r%04d", seq_len(nrow(cells)))
  cells$rating_id <- paste0("rating_", cells$response_id)
  set.seed(4201L)
  p <- stats::rnorm(n_person, sd = 1.2); names(p) <- sprintf("p%02d", seq_len(n_person))
  a <- stats::rnorm(n_a, sd = .4); names(a) <- if (template == "one_facet") sprintf("f%02d", seq_len(n_a)) else sprintf("i%02d", seq_len(n_a))
  if (template == "one_facet") {
    cells$score <- p[cells$person_id] + a[cells$task_id] + stats::rnorm(nrow(cells), sd = .6)
  } else {
    b <- stats::rnorm(n_b, sd = .3); names(b) <- sprintf("c%02d", seq_len(n_b))
    cells$score <- p[cells$person_id] + a[cells$item_id] + b[cells$condition_id] + stats::rnorm(nrow(cells), sd = .55)
    if (template == "two_facet") cells$form_id <- cells$condition_id
  }
  responses <- if (template == "one_facet") {
    tibble::as_tibble(cells[, c("response_id", "person_id", "item_id", "task_id")])
  } else if (template == "two_facet") tibble::as_tibble(cells[, c("response_id", "person_id", "item_id", "form_id")])
  else tibble::as_tibble(cells[, c("response_id", "person_id", "item_id")])
  out <- list(
    responses = responses,
    ratings = tibble::tibble(rating_id = cells$rating_id, response_id = cells$response_id,
      scoring_config_id = "ai", score = cells$score, rating_status = "scored"),
    scoring_configs = tibble::tibble(scoring_config_id = "ai", source = "ai", rater_id = "model", score_origin = "individual_rating")
  )
  if (template == "person_item_condition") {
    out$scoring_conditions <- tibble::tibble(condition_id = sprintf("c%02d", seq_len(n_b)), condition_label = paste("condition", seq_len(n_b)))
    out$rating_conditions <- tibble::tibble(rating_id = cells$rating_id, condition_id = cells$condition_id)
  }
  out
}

gstudy_design <- function(template = "one_facet", ...) {
  tables <- gstudy_tables(template, ...)
  facets <- switch(template,
    one_facet = list(pair_facet("task_id", "random", "admissible task universe")),
    two_facet = list(pair_facet("item_id", "random", "admissible item universe"), pair_facet("form_id", "random", "admissible form universe")),
    person_item_condition = list(pair_facet("item_id", "random", "admissible item universe"), pair_facet("condition_id", "random", "scoring condition universe"))
  )
  context <- audit_context("G-study test", "synthetic score", "synthetic persons", "verification", "low", "research",
    pair_scale("continuous", limits = c(-20, 20)), facets = facets)
  audit_design(do.call(pair_data, tables), context)
}

test_that("score_gstudy implements each frozen template and result provenance", {
  skip_if_not_installed("lme4")
  for (template in c("one_facet", "two_facet", "person_item_condition")) {
    design <- gstudy_design(template)
    facets <- switch(template, one_facet = "task_id", two_facet = c("item_id", "form_id"), person_item_condition = c("item_id", "condition_id"))
    result <- suppressWarnings(score_gstudy(design, "ai", "person_id", facets, template = template, inference = pair_inference("none")))
    expect_s3_class(result, "pair_gstudy")
    expect_true("relative_g" %in% result$estimates$estimand_id)
    expect_identical(result$provenance$gstudy$template_id, template)
    expect_identical(result$provenance$gstudy$backend$optimizer, "nloptwrap")
    expect_identical(result$provenance$gstudy$backend$control$optCtrl$algorithm, "NLOPT_LN_BOBYQA")
    expect_false(any(vapply(result, inherits, logical(1), what = "pair_data")))
  }
})

test_that("G-study auto dispatch, row-order invariance, and frozen rejections hold", {
  skip_if_not_installed("lme4")
  design <- gstudy_design("person_item_condition")
  first <- suppressWarnings(score_gstudy(design, "ai", "person_id", c("item_id", "condition_id"), inference = pair_inference("none")))
  tables <- gstudy_tables("person_item_condition")
  shuffled <- lapply(tables, function(x) x[rev(seq_len(nrow(x))), , drop = FALSE])
  context <- design$context
  second <- suppressWarnings(score_gstudy(audit_design(do.call(pair_data, shuffled), context), "ai", "person_id", c("item_id", "condition_id"), inference = pair_inference("none")))
  expect_identical(first$analysis_id, second$analysis_id)
  expect_equal(first$estimates$estimate, second$estimates$estimate, tolerance = 1e-10)
  expect_error(score_gstudy(design, "ai", "person_id", c("item_id", "condition_id"), fixed_facets = "model_id"), class = "pair_error_gstudy_fixed_facet_unsupported")
  expect_error(score_gstudy(design, "ai", "person_id", c("item_id", "condition_id"), replicate = "run_id"), class = "pair_error_gstudy_replicate_unsupported")
  expect_error(score_gstudy(gstudy_design("person_item_condition", drop_cell = TRUE), "ai", "person_id", c("item_id", "condition_id")), class = "pair_error_analysis_contract_violation")
})

test_that("parametric bootstrap is deterministic and preserves the frozen inference path", {
  skip_if_not_installed("lme4")
  design <- gstudy_design("one_facet")
  inference <- pair_inference("parametric_bootstrap", reps = 10L, seed = 912L)
  first <- suppressWarnings(score_gstudy(design, "ai", "person_id", "task_id", inference = inference))
  second <- suppressWarnings(score_gstudy(design, "ai", "person_id", "task_id", inference = inference))
  expect_identical(first$artifacts, second$artifacts)
  expect_equal(first$estimates$conf_low, second$estimates$conf_low, tolerance = 0)
  expect_identical(first$plan$inference$method, "parametric_bootstrap")
  expect_error(score_gstudy(design, "ai", "person_id", "task_id", inference = pair_inference("cluster_bootstrap")), class = "pair_error_analysis_contract_violation")
})

test_that("G-study backend unavailability is a typed dependency error", {
  design <- gstudy_design("one_facet")
  testthat::local_mocked_bindings(pair_gstudy_backend_available = function() FALSE, .package = "PAIR")
  expect_error(score_gstudy(design, "ai", "person_id", "task_id", inference = pair_inference("none")), class = "pair_error_backend_not_available")
})

test_that("frozen component/divisor equations have hand-calculable values", {
  one <- PAIR:::pair_gstudy_errors("one_facet", c(sigma2_P = 4, sigma2_F = 2, sigma2_PF_e = 6), c(n_f = 3L))
  expect_equal(one$relative, 2)
  expect_equal(one$absolute, 8 / 3)
  two <- PAIR:::pair_gstudy_errors("two_facet", c(sigma2_P = 9, sigma2_A = 2, sigma2_B = 3, sigma2_PA = 4, sigma2_PB = 5, sigma2_AB = 6, sigma2_PAB_e = 12), c(n_a = 2L, n_b = 3L))
  expect_equal(two$relative, 4 / 2 + 5 / 3 + 12 / 6)
  expect_equal(two$absolute, 2 / 2 + 3 / 3 + 6 / 6 + 4 / 2 + 5 / 3 + 12 / 6)
  c_template <- PAIR:::pair_gstudy_errors("person_item_condition", c(sigma2_P = 9, sigma2_I = 2, sigma2_C = 3, sigma2_PI = 4, sigma2_PC = 5, sigma2_IC = 6, sigma2_PIC_e = 12), c(n_i = 2L, n_c = 3L))
  expect_equal(c_template$relative, two$relative)
  expect_equal(c_template$absolute, two$absolute)
})

test_that("direct lme4 fit is the registered golden mapping", {
  skip_if_not_installed("lme4")
  design <- gstudy_design("one_facet")
  observations <- PAIR:::pair_gstudy_observations(design, "ai", "one_facet", "task_id")
  observations$observations$score <- PAIR:::pair_score_numeric(observations$observations$score, design$scale)
  data <- PAIR:::pair_gstudy_internal_data(observations$observations, "one_facet", "task_id")
  direct <- suppressMessages(suppressWarnings(lme4::lmer(PAIR:::pair_gstudy_formula("one_facet"), data = data, REML = TRUE, control = PAIR:::pair_gstudy_lmer_control(pair_g_control()))))
  result <- suppressWarnings(score_gstudy(design, "ai", "person_id", "task_id", template = "one_facet", decision = "both", inference = pair_inference("none")))
  expected <- PAIR:::pair_gstudy_extract_components(direct, "one_facet")
  got <- result$diagnostics$variance_components$estimate
  names(got) <- result$diagnostics$variance_components$component_id
  expect_equal(got[names(expected)], expected, tolerance = 1e-10)
  expect_identical(result$provenance$gstudy$backend$function_name, "lmer")
  expect_true(isTRUE(result$provenance$gstudy$backend$reml))
})

test_that("validated G-study inference record enables only the frozen auto path", {
  record <- PAIR:::pair_validation_for_metric("relative_g")
  expect_identical(record$id, "m5-gstudy-parametric-bootstrap-v1")
  expect_true(record$enabled)
  expect_true(file.exists(testthat::test_path("..", "..", "inst", "validation", "m5-gstudy-inference-validation.csv")))
})

test_that("independent Gaussian recovery smoke covers every frozen template", {
  skip_if_not_installed("lme4")
  # `gstudy_tables()` generates person, facet, and residual effects directly;
  # it does not call any PAIR estimator to manufacture expected values.
  for (template in c("one_facet", "two_facet", "person_item_condition")) {
    design <- gstudy_design(template, n_person = 16L, n_a = 4L, n_b = 3L)
    facets <- switch(template, one_facet = "task_id", two_facet = c("item_id", "form_id"), person_item_condition = c("item_id", "condition_id"))
    result <- suppressWarnings(score_gstudy(design, "ai", "person_id", facets, template = template,
      decision = "both", inference = pair_inference("parametric_bootstrap", reps = 15L, seed = 155L, max_failure_rate = .5)))
    coefficients <- result$estimates[result$estimates$estimand_id %in% c("relative_g", "absolute_phi"), ]
    expect_true(all(is.finite(coefficients$estimate)))
    expect_true(all(coefficients$estimate >= 0 & coefficients$estimate <= 1))
    expect_false(any(result$issues$code == "backend_failure"))
  }
})
