test_that("pair_g_control freezes defaults and the one-row optimizer whitelist", {
  control <- pair_g_control()

  expect_s3_class(control, "pair_g_control")
  expect_identical(control$optimizer, "nloptwrap")
  expect_identical(control$maxeval, 100000L)
  expect_identical(control$xtol_abs, 1e-8)
  expect_identical(control$ftol_abs, 1e-8)
  expect_identical(control$singular_tol, 1e-4)
  expect_true(control$reml)
  expect_false(control$optimizer_fallback)
  expect_false(control$arbitrary_control_passthrough)
  expect_s3_class(PAIR:::pair_normalize_gstudy_control(NULL), "pair_g_control")
  expect_identical(PAIR:::pair_normalize_gstudy_control(control), control)

  backend <- PAIR:::pair_gstudy_backend_registry()
  expect_identical(backend$optimizer, "nloptwrap")
  expect_identical(backend$algorithm, "NLOPT_LN_BOBYQA")
  expect_false(backend$fallback_permitted)
  expect_true(all(backend$registry_version == 4L))
})

test_that("unsupported optimizers and controls have a stable typed condition", {
  for (optimizer in c("bobyqa", "Nelder_Mead", "nlminbwrap")) {
    expect_error(
      pair_g_control(optimizer = optimizer),
      class = "pair_error_gstudy_control_unsupported"
    )
  }
  expect_error(
    pair_g_control(maxeval = 0L),
    class = "pair_error_gstudy_control_unsupported"
  )
  expect_error(
    pair_g_control(xtol_abs = 0),
    class = "pair_error_gstudy_control_unsupported"
  )
  expect_error(
    PAIR:::pair_gstudy_control_mapping(list(optimizer = "nloptwrap")),
    class = "pair_error_gstudy_control_unsupported"
  )
})

test_that("lme4 control mapping is exact and has no fallback", {
  control <- pair_g_control(maxeval = 54321L, xtol_abs = 2e-8, ftol_abs = 3e-8)
  mapping <- PAIR:::pair_gstudy_control_mapping(control)

  expect_identical(
    mapping,
    list(
      optimizer = "nloptwrap",
      calc.derivs = TRUE,
      optCtrl = list(
        algorithm = "NLOPT_LN_BOBYQA",
        maxeval = 54321L,
        xtol_abs = 2e-8,
        ftol_abs = 3e-8
      )
    )
  )
  contract <- PAIR:::pair_gstudy_backend_contract(control)
  expect_true(contract$reml)
  expect_false(contract$optimizer_fallback)
  expect_identical(contract$singularity$tolerance, 1e-4)

  skip_if_not_installed("lme4")
  mapped <- PAIR:::pair_gstudy_lmer_control(control)
  expect_identical(mapped$optimizer, "nloptwrap")
  expect_true(mapped$calc.derivs)
  expect_identical(mapped$optCtrl, mapping$optCtrl)
})

test_that("missing lme4 has the frozen backend-not-available condition", {
  testthat::local_mocked_bindings(
    pair_gstudy_backend_available = function() FALSE,
    .package = "PAIR"
  )
  expect_error(
    PAIR:::pair_gstudy_lmer_control(pair_g_control()),
    class = "pair_error_backend_not_available"
  )
})

test_that("composite is current-design NULL only", {
  current <- PAIR:::pair_validate_gstudy_composite(NULL)
  expect_null(current$composite)
  expect_identical(current$estimand, "current_observed_design_equal_weighted_mean")
  expect_false(current$user_weights_permitted)
  expect_false(current$alternative_counts_permitted)
  expect_false(current$optimization_permitted)

  expect_error(
    PAIR:::pair_validate_gstudy_composite(list(item_count = 20L)),
    class = "pair_error_gstudy_composite_unsupported"
  )
})

test_that("Template C method, components, divisors, and provenance are frozen", {
  method <- subset(PAIR:::pair_gstudy_method_registry(), template_id == "person_item_condition")
  components <- subset(PAIR:::pair_gstudy_component_registry(), template_id == "person_item_condition")
  estimands <- subset(PAIR:::pair_gstudy_estimand_registry(), template_id == "person_item_condition")
  provenance <- PAIR:::pair_gstudy_result_provenance_contract()

  expect_identical(method$template_id, "person_item_condition")
  expect_identical(method$method_id, "pair_gstudy_person_item_condition_reml_v1")
  expect_match(method$model_notation, "PIC_pic,e", fixed = TRUE)
  expect_match(method$lme4_formula, "person_id:item_id", fixed = TRUE)
  expect_identical(method$residual_mapping, "lme4 residual = sigma2_PIC,e")
  expect_true(method$complete_crossing_required)
  expect_true(method$current_design_only)

  expect_identical(
    components$component_id,
    c("sigma2_P", "sigma2_I", "sigma2_C", "sigma2_PI", "sigma2_PC", "sigma2_IC", "sigma2_PIC_e")
  )
  expect_identical(
    components$relative_divisor,
    c(NA, NA, NA, "n_i", "n_c", NA, "n_i*n_c")
  )
  expect_identical(
    components$absolute_divisor,
    c(NA, "n_i", "n_c", "n_i", "n_c", "n_i*n_c", "n_i*n_c")
  )
  expect_identical(estimands$estimand_id, c("relative_g", "absolute_phi"))
  expect_match(estimands$error_variance[[1L]], "sigma2_PI/n_i", fixed = TRUE)
  expect_match(estimands$error_variance[[2L]], "sigma2_IC/(n_i*n_c)", fixed = TRUE)
  expect_true(all(estimands$denominator_failure_status == "not_estimable"))
  expect_true(all(estimands$denominator_failure_reason_code == "zero_denominator"))

  expect_identical(provenance$lifecycle, "experimental")
  expect_false(provenance$backend$optimizer_fallback)
  expect_identical(provenance$backend$optimizer, "nloptwrap")
  expect_true(all(c("component_mapping", "divisors", "singularity") %in%
    provenance$required_result_fields))
})

test_that("every template rejects fixed facets and explicit replicate", {
  expect_error(
    PAIR:::pair_validate_gstudy_fixed_facets("person_item_condition", "model_id"),
    class = "pair_error_gstudy_fixed_facet_unsupported"
  )
  expect_error(
    PAIR:::pair_validate_gstudy_fixed_facets("one_facet", "condition_id"),
    class = "pair_error_gstudy_fixed_facet_unsupported"
  )
  expect_silent(PAIR:::pair_validate_gstudy_fixed_facets("person_item_condition", NULL))
  expect_error(
    PAIR:::pair_validate_gstudy_replicate("run_id"),
    class = "pair_error_gstudy_replicate_unsupported"
  )
  expect_silent(PAIR:::pair_validate_gstudy_replicate(NULL))
})

test_that("unaggregated duplicate run cells are never silently averaged", {
  observations <- data.frame(
    person_id = c("p1", "p1"),
    item_id = c("i1", "i1"),
    condition_id = c("c1", "c1"),
    run_id = c("r1", "r2"),
    score = c(1, 2)
  )
  expect_error(
    PAIR:::pair_validate_gstudy_observation_cells(
      observations, "person_id", c("item_id", "condition_id")
    ),
    class = "pair_error_gstudy_duplicate_run_unaggregated"
  )

  aggregated <- observations[1, c("person_id", "item_id", "condition_id", "score")]
  validated <- PAIR:::pair_validate_gstudy_observation_cells(
    aggregated,
    "person_id",
    c("item_id", "condition_id"),
    aggregation_provenance = list(protocol_id = "agg-1", registered_at = "2026-08-08")
  )
  expect_identical(validated$n_cells, 1L)
  expect_identical(validated$aggregation_provenance$protocol_id, "agg-1")
})

test_that("G-study denominator failures preserve not-estimable semantics", {
  expect_identical(
    PAIR:::pair_gstudy_denominator_status(0, 0)$reason_code,
    "zero_denominator"
  )
  negative <- PAIR:::pair_gstudy_denominator_status(1, -2)
  expect_identical(negative$status, "not_estimable")
  expect_identical(negative$reason_code, "nonidentifiable_variance_component")
  expect_identical(
    PAIR:::pair_gstudy_denominator_status(1, 2),
    list(status = "complete", reason_code = NA_character_, denominator = 3)
  )
})

test_that("all supported G-study template tables are frozen", {
  blockers <- PAIR:::pair_gstudy_contract_blockers()
  templates <- PAIR:::pair_gstudy_template_registry()
  expect_equal(nrow(blockers), 0L)
  expect_identical(templates$template_id, c("one_facet", "two_facet", "person_item_condition"))
  expect_true(all(templates$contract_status == "frozen"))
  expect_true(all(templates$all_random_required))
  expect_true(all(templates$complete_crossing_required))
  expect_false(any(templates$fixed_facets_supported))
  expect_false(any(templates$nested_facets_supported))
})

test_that("Pre-M5 repair does not expose the estimator or later milestones", {
  exports <- getNamespaceExports("PAIR")
  expect_true("pair_g_control" %in% exports)
  expect_true("score_gstudy" %in% exports)
  expect_false("score_dstudy" %in% exports)
  expect_true("run_app" %in% exports)
  expect_identical(PAIR:::pair_contract_version("canonicalization"), 2L)
  expect_identical(PAIR:::pair_contract_version("fingerprint"), 1L)
})
