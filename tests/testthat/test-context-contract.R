test_that("audit_context returns the frozen pair_context field contract", {
  context <- pair_fixture_context()
  required <- c(
    "context_id", "schema_version", "status", "purpose", "construct",
    "population", "intended_use", "stakes", "ai_role", "scale",
    "reference", "aggregation", "decision_policy", "groups",
    "external_criteria", "facets", "robustness", "acceptance_criteria",
    "provenance_requirements", "plan_status", "allowed_terminology",
    "unresolved", "issues", "metadata"
  )

  expect_s3_class(context, "pair_context")
  expect_identical(context$status, "complete")
  expect_true(all(required %in% names(context)))
  expect_match(context$context_id, "^ctx_[0-9a-f]{64}$")
})

test_that("allowed terminology follows reference role", {
  neutral <- pair_fixture_context()
  expect_false("sensitivity" %in% neutral$allowed_terminology$allowed)

  reference <- pair_reference(
    "gold_standard", "single_rater",
    selector = pair_selector("human", scoring_config_id = "human"),
    rationale = "External criterion",
    criterion_evidence = pair_fixture_criterion_evidence()
  )
  loaded <- audit_context(
    "audit", "writing", "learners", "classification", "moderate",
    "second_rater", pair_fixture_scale(), reference = reference
  )
  expect_false("sensitivity" %in% loaded$allowed_terminology$allowed)
  expect_true("sensitivity" %in% loaded$allowed_terminology$conditionally_allowed)
  expect_false("sensitivity" %in% PAIR:::pair_analysis_terminology(loaded, FALSE))
  expect_true("sensitivity" %in% PAIR:::pair_analysis_terminology(loaded, TRUE))
})

test_that("metadata rejects executable objects", {
  expect_error(
    audit_context(
      "audit", "writing", "learners", "QA", "low", "research",
      pair_fixture_scale(), metadata = list(callback = function() NULL)
    ),
    class = "pair_error_invalid_metadata"
  )
})

test_that("group declaration without privacy remains explicit unresolved context", {
  captured <- capture_pair_warnings(
    pair_fixture_context(groups = pair_fixture_group())
  )
  context <- captured$value

  expect_true("context_unresolved" %in% captured$codes)
  expect_identical(context$status, "complete")
  expect_true(any(context$unresolved$reason_code == "privacy_policy_required"))
})

test_that("context fingerprints are deterministic and sensitive to declarations", {
  first <- pair_fixture_context()
  second <- pair_fixture_context()
  changed <- audit_context(
    "psychometric audit", "constructed response quality", "target learners",
    "quality assurance", "high", "second_rater", pair_fixture_scale()
  )

  expect_identical(first$context_id, second$context_id)
  expect_identical(
    first$context_id,
    "ctx_dc9e00a74099a07f1d423c88c6d6ee66646a1de1207c57624cbc1428973ee9f0"
  )
  expect_false(identical(first$context_id, changed$context_id))
})
