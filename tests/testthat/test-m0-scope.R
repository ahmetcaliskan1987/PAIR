test_that("M1 does not export evidence, result-engine, or UI APIs", {
  forbidden <- c(
    "score_agreement",
    "score_differences",
    "score_stability",
    "score_robustness",
    "score_relations",
    "group_diagnostics",
    "decision_concordance",
    "score_gstudy",
    "pair_result",
    "run_app"
  )

  expect_false(any(forbidden %in% getNamespaceExports("PAIR")))
})

test_that("M1 namespace does not load heavy optional engines", {
  heavy_optional <- c("shiny", "lme4", "irrCAC", "SimplyAgree")

  expect_false(any(heavy_optional %in% loadedNamespaces()))
})
