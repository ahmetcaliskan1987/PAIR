test_that("M0 does not export M1 or evidence APIs", {
  forbidden <- c(
    "audit_context",
    "audit_design",
    "score_agreement",
    "score_differences",
    "score_stability",
    "score_robustness",
    "score_relations",
    "group_diagnostics",
    "decision_concordance",
    "score_gstudy",
    "run_app"
  )

  expect_false(any(forbidden %in% getNamespaceExports("PAIR")))
})

test_that("M0 namespace does not load heavy optional engines", {
  heavy_optional <- c("shiny", "lme4", "irrCAC", "SimplyAgree")

  expect_false(any(heavy_optional %in% loadedNamespaces()))
})
