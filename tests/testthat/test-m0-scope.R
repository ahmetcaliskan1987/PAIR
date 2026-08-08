test_that("M3 exports only stable modules A among evidence APIs", {
  forbidden <- c(
    "score_robustness",
    "score_relations",
    "group_diagnostics",
    "decision_concordance",
    "score_gstudy",
    "pair_result",
    "run_app"
  )

  exports <- getNamespaceExports("PAIR")
  expect_true(all(c("score_agreement", "score_differences", "score_stability") %in% exports))
  expect_false(any(forbidden %in% exports))
})

test_that("M2 namespace does not load heavy optional engines", {
  heavy_optional <- c("shiny", "lme4", "irr", "irrCAC", "psych", "SimplyAgree")

  expect_false(any(heavy_optional %in% loadedNamespaces()))
})
