test_that("M5 exports only the frozen experimental G-study entry point", {
  forbidden <- c(
    "score_dstudy",
    "pair_result",
    "run_app"
  )

  exports <- getNamespaceExports("PAIR")
  expect_true(all(c(
    "score_agreement", "score_differences", "score_stability",
    "score_robustness", "score_relations", "group_diagnostics",
    "decision_concordance", "pair_g_control", "score_gstudy"
  ) %in% exports))
  expect_false(any(forbidden %in% exports))
})

test_that("M2 namespace does not load heavy optional engines", {
  heavy_optional <- c("shiny", "lme4", "irr", "irrCAC", "psych", "SimplyAgree")

  expect_false(any(heavy_optional %in% loadedNamespaces()))
})

test_that("SimplyAgree is deferred outside the v0.1 dependency contract", {
  description <- utils::packageDescription("PAIR")

  expect_false(grepl("SimplyAgree", description$Suggests, fixed = TRUE))
  expect_false(any(grepl(
    "simplyagree",
    ls(getNamespace("PAIR"), all.names = TRUE),
    ignore.case = TRUE
  )))
  expect_identical(PAIR:::pair_contract_version("backend_registry"), 4L)
  expect_identical(PAIR:::pair_contract_version("method_registry"), 6L)
})
