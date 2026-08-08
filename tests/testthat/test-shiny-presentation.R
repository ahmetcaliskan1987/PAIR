test_that("M6 launcher is public and the app is namespaced", {
  skip_if_not_installed("shiny")
  expect_true(is.function(run_app))
  ui <- PAIR:::pair_app_ui()
  expect_s3_class(ui, "shiny.tag.list")
})

test_that("a missing Shiny backend reports the documented typed condition", {
  testthat::local_mocked_bindings(
    pair_shiny_backend_available = function() FALSE,
    .package = "PAIR"
  )
  expect_error(PAIR:::pair_require_shiny(), class = "pair_error_backend_not_available")
})

test_that("Shiny context module requires a complete audited context", {
  skip_if_not_installed("shiny")
  shiny::testServer(PAIR:::mod_context_server, {
    session$setInputs(
      purpose = "audit", construct = "response quality", population = "learners",
      intended_use = "quality assurance", stakes = "low", ai_role = "research",
      plan_status = "exploratory", scale_type = "ordinal", scale_categories = "low,high",
      positive_category = "", equal_spacing = FALSE, scale_limits = "",
      aggregation_enabled = FALSE, reference_enabled = FALSE, decision_enabled = FALSE,
      group_enabled = FALSE, criterion_enabled = FALSE, robustness_enabled = FALSE,
      facet_enabled = FALSE, acceptance_enabled = FALSE, build_context = 1
    )
    expect_s3_class(context(), "pair_context")
    expect_identical(context()$status, "complete")
  })
  shiny::testServer(PAIR:::mod_context_server, {
    session$setInputs(scale_type = "ordinal", scale_categories = "low,high", build_context = 1)
    expect_null(context())
  })
})

test_that("presentation dispatch preserves direct-engine identity and blocks ineligible modules", {
  design <- m3_ordinal_design()
  input <- list(
    module = "agreement", target = "ai", comparator = "human", metrics = "", unit = "response",
    diagnostics = "auto", stability_mode = "repeatability", stability_vary = "run_id", stability_hold = "",
    condition_ids = "", robustness_weighting = "per_original", robustness_by = "none",
    criteria = "criterion", relations_contrast = TRUE, groups = "group", group_evidence = "auto",
    random_facets = "item_id", gstudy_template = "auto", gstudy_decision = "both",
    inference_method = "none", inference_reps = 10L
  )
  from_ui <- PAIR:::pair_app_dispatch(design, input)
  direct <- score_agreement(design, "ai", "human", inference = pair_inference(method = "none", reps = 10L))
  expect_identical(from_ui$analysis_id, direct$analysis_id)
  input$module <- "robustness"
  expect_error(PAIR:::pair_app_dispatch(design, input), class = "pair_error_analysis_contract_violation")
})

test_that("suppressed presentation never exports numeric diagnostics", {
  result <- m2_run_fixture()
  result$estimates$status[[1L]] <- "suppressed"
  result$estimates$reason_code[[1L]] <- "privacy_suppression"
  result$estimates$estimate[[1L]] <- NA_real_
  result$estimates$std_error[[1L]] <- NA_real_
  result$estimates$conf_low[[1L]] <- NA_real_
  result$estimates$conf_high[[1L]] <- NA_real_
  result$estimates$n_units[[1L]] <- NA_integer_
  result$estimates$n_pairs[[1L]] <- NA_integer_
  result$estimates$n_clusters[[1L]] <- NA_integer_
  payload <- PAIR:::pair_app_result_payload(result)
  expect_true(payload$privacy_protected)
  expect_null(payload$diagnostics)
  expect_null(payload$assumptions)
  expect_false(any(grepl("bootstrap", names(PAIR:::pair_app_download_payload(result)), ignore.case = TRUE)))
})
