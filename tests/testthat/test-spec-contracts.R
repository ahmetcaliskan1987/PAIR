test_that("M1 public constructor API is exported", {
  expected <- c(
    "pair_scale", "pair_selector", "pair_aggregation", "pair_inference", "pair_g_control",
    "pair_icc", "pair_decision_policy", "pair_privacy", "pair_reference", "pair_facet",
    "pair_robustness_expectation", "pair_acceptance_criterion",
    "pair_criterion", "pair_group", "pair_cut_sweep", "pair_criterion_evidence",
    "audit_context", "pair_data", "audit_design"
  )
  expect_true(all(expected %in% getNamespaceExports("PAIR")))
})

test_that("scale contracts are explicit", {
  binary <- pair_scale("binary", c("no", "yes"), positive_category = "yes")
  ordinal <- pair_scale("ordinal", c("low", "medium", "high"))
  continuous <- pair_scale("continuous", limits = c(0, 100))

  expect_s3_class(binary, "pair_scale_spec")
  expect_identical(ordinal$categories, c("low", "medium", "high"))
  expect_identical(continuous$limits, c(0, 100))
  expect_error(
    pair_scale("binary", c("no", "yes"), positive_category = "maybe"),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("consensus and adjudication are rejected as generic aggregation", {
  expect_error(
    pair_aggregation(method = "consensus"),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    pair_aggregation(method = "adjudicated"),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("external reference construction requires full provenance", {
  selector <- pair_selector("human", scoring_config_id = "consensus-v1")
  expect_error(
    pair_reference(
      role = "operational_reference",
      construction = "external_adjudication",
      selector = selector,
      rationale = "Operationally resolved score"
    ),
    class = "pair_error_invalid_reference_provenance"
  )

  reference <- pair_reference(
    role = "operational_reference",
    construction = "external_adjudication",
    selector = selector,
    construction_provenance = list(
      process_id = "adj-01",
      protocol_version = "1",
      participant_roles = c("rater", "adjudicator"),
      resolution_rule = "documented review",
      constructed_at = "2026-01-01T00:00:00Z",
      source_rating_linkage = c("r1", "r2")
    ),
    rationale = "Operationally resolved score"
  )
  expect_s3_class(reference, "pair_reference_spec")
  expect_null(reference$aggregation)
})

test_that("gold-standard terminology requires criterion evidence", {
  selector <- pair_selector("human", scoring_config_id = "criterion")
  expect_error(
    pair_reference(
      "gold_standard", "single_rater", selector = selector,
      rationale = "Criterion reference"
    ),
    class = "pair_error_gold_standard_evidence_required"
  )
  ref <- pair_reference(
    "gold_standard", "single_rater", selector = selector,
    rationale = "Criterion reference",
    criterion_evidence = pair_fixture_criterion_evidence()
  )
  expect_identical(ref$role, "gold_standard")
})

test_that("technical defaults remain explicit implementation settings", {
  inference <- pair_inference()
  privacy <- pair_privacy(min_cell = 7L)

  expect_identical(inference$reps, 2000L)
  expect_identical(inference$max_failure_rate, .05)
  expect_identical(privacy$min_cell, 7L)
  expect_error(pair_privacy(), class = "error")
  expect_error(
    pair_inference(method = "cluster_bootstrap", clusters = c("person_id", "item_id")),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("facet, robustness, decision, and acceptance specs are inert contracts", {
  facet <- pair_facet("item_id", "random", "target item universe")
  robustness <- pair_robustness_expectation(
    "cond-1", "change", "higher", "approved", "More evidence should score higher"
  )
  decision <- pair_decision_policy(
    2, "lower_inclusive", "response", labels = c("below", "at_or_above")
  )
  criterion <- pair_acceptance_criterion(
    id = "agr-1", module = "agreement", estimand = "weighted_agreement",
    metric = "quadratic_weighted_kappa", scope = "all responses",
    operator = ">=", threshold = .80, uncertainty_rule = "lower_ci",
    min_coverage = .90, missing_policy = "report_separately",
    rationale = "QA requirement", owner = "audit owner", version = "1",
    registered_at = "2026-01-01T00:00:00Z", registration = "predeclared"
  )

  expect_s3_class(facet, "pair_facet_spec")
  expect_s3_class(robustness, "pair_robustness_expectation_spec")
  expect_s3_class(decision, "pair_decision_policy_spec")
  expect_s3_class(criterion, "pair_acceptance_criterion_spec")
})

test_that("post-hoc criteria are preserved and warned, not evaluated", {
  expect_warning(
    criterion <- pair_acceptance_criterion(
      id = "post-1", module = "differences", estimand = "mean_difference",
      metric = "mean_difference", scope = "all", operator = "<=",
      tolerance = .2, uncertainty_rule = "point_estimate",
      min_coverage = .8, missing_policy = "report_separately",
      rationale = "Exploratory review", owner = "audit owner", version = "1",
      registered_at = "2026-01-02T00:00:00Z", registration = "post_hoc"
    ),
    class = "pair_warning_post_hoc_criterion"
  )
  expect_identical(criterion$registration, "post_hoc")
  expect_false("evaluation" %in% names(criterion))
})
