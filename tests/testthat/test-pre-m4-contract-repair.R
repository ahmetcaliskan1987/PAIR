test_that("robustness vocabulary normalizes legacy direction words to canonical fields", {
  increase <- pair_robustness_expectation(
    "c1", "increase", construct_review_status = "approved", rationale = "registered"
  )
  decrease <- pair_robustness_expectation(
    "c2", "decrease", construct_review_status = "approved", rationale = "registered"
  )

  expect_identical(increase$expected_behavior, "change")
  expect_identical(increase$expected_direction, "higher")
  expect_identical(decrease$expected_behavior, "change")
  expect_identical(decrease$expected_direction, "lower")
  expect_error(
    pair_robustness_expectation(
      "c3", "invariant", "higher", "approved", "invalid combination"
    ),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    pair_robustness_expectation(
      "c3", "change", "not_applicable", "approved", "invalid combination"
    ),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("construct review status is closed and only approved is design eligible", {
  expect_error(
    pair_robustness_expectation(
      "c1", "change", "higher", "reviewed", "legacy label"
    ),
    class = "pair_error_analysis_contract_violation"
  )
  rejected <- pair_robustness_expectation(
    "c1", "change", "higher", "rejected", "construct review rejected", family_id = "f1"
  )
  tables <- pair_fixture_tables()
  tables$conditions <- tibble::tibble(
    condition_id = "c1", original_response_id = "001", perturbed_response_id = "002",
    perturbation_type = "registered", expected_behavior = "change",
    expected_direction = "higher", construct_review_status = "rejected", family_id = "f1"
  )
  design <- suppressWarnings(audit_design(
    do.call(pair_data, tables),
    context = pair_fixture_context(robustness = rejected), strict = FALSE
  ))
  row <- design$eligible_modules[design$eligible_modules$module == "robustness", ]
  expect_false(row$eligible)
  expect_identical(row$reason_code, "construct_review_missing")
})

test_that("context robustness is authoritative and conflicts are typed errors", {
  expectation <- pair_robustness_expectation(
    "c1", "change", "higher", "approved", "registered expectation", family_id = "f1"
  )
  tables <- pair_fixture_tables()
  tables$conditions <- tibble::tibble(
    condition_id = "c1", original_response_id = "001", perturbed_response_id = "002",
    perturbation_type = "registered", expected_behavior = "change",
    expected_direction = "lower", construct_review_status = "approved", family_id = "f1"
  )
  data <- do.call(pair_data, tables)
  expect_error(
    audit_design(data, context = pair_fixture_context(robustness = expectation)),
    class = "pair_error_robustness_expectation_conflict"
  )
})

test_that("context rejects duplicate criterion and robustness identities", {
  criterion <- pair_fixture_criterion("c1")
  expect_error(
    pair_fixture_context(external_criteria = list(criterion, criterion)),
    class = "pair_error_analysis_contract_violation"
  )
  expectation <- pair_robustness_expectation(
    "cond", "invariant", "not_applicable", "approved", "registered"
  )
  expect_error(
    pair_fixture_context(robustness = list(expectation, expectation)),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("canonical robustness manifest rejects noncanonical review labels", {
  tables <- pair_fixture_tables()
  tables$conditions <- tibble::tibble(
    condition_id = "c1", original_response_id = "001", perturbed_response_id = "002",
    perturbation_type = "registered", expected_behavior = "change",
    expected_direction = "higher", construct_review_status = "complete", family_id = "f1"
  )
  expect_error(
    do.call(pair_data, tables),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("robustness weighting preserves original and pair accounting", {
  pairs <- tibble::tibble(
    original_id = c("a", "a", "b", "c", "d"),
    eligible = c(TRUE, TRUE, TRUE, TRUE, FALSE),
    scored = c(TRUE, TRUE, TRUE, FALSE, TRUE)
  )
  per_pair <- PAIR:::pair_robustness_weights(pairs, "per_pair")
  per_original <- PAIR:::pair_robustness_weights(pairs, "per_original")

  expect_equal(per_pair$weights, c(1, 1, 1, 0, 0))
  expect_equal(per_original$weights, c(.5, .5, 1, 0, 0))
  expect_identical(
    per_original$counts,
    list(
      n_original_total = 4L, n_original_analyzed = 2L,
      n_pairs_eligible = 4L, n_pairs_analyzed = 3L
    )
  )
  expect_match(per_original$denominator_provenance$zero_pair_originals, "coverage")
})

test_that("robustness metric dispatch freezes numeric and category-step gates", {
  ordinal <- pair_scale("ordinal", c("low", "high"), equal_spacing = FALSE)
  ordinal_equal <- pair_scale("ordinal", c("low", "high"), equal_spacing = TRUE)
  continuous <- pair_scale("continuous")

  selected <- PAIR:::pair_robustness_metric_selection(
    c("auto", "category_step_distance"), ordinal
  )
  expect_true("category_step_distance" %in% selected)
  expect_false(any(grepl("change$", selected)))
  expect_true("mean_signed_change" %in%
    PAIR:::pair_robustness_metric_selection("auto", ordinal_equal))
  expect_true("direction_compliance" %in%
    PAIR:::pair_robustness_metric_selection("auto", continuous))
  expect_error(
    PAIR:::pair_robustness_metric_selection("mean_signed_change", ordinal),
    class = "pair_error_scale_metric_mismatch"
  )
  expect_error(
    PAIR:::pair_robustness_metric_selection("category_step_distance", continuous),
    class = "pair_error_scale_metric_mismatch"
  )
  direction <- PAIR:::pair_m4_metric_registry("robustness")
  direction <- direction[direction$metric_id == "direction_compliance", ]
  expect_match(direction$missing_data_semantics, "either")
})

test_that("criterion specs retain scale, positive category, and provenance", {
  scale <- pair_scale("binary", c("no", "yes"), positive_category = "yes")
  criterion <- pair_fixture_criterion(scale = scale)

  expect_s3_class(criterion, "pair_criterion_spec")
  expect_identical(criterion$positive_category, "yes")
  expect_identical(criterion$unit, "response")
  expect_identical(criterion$independence_status, "independent")
  expect_error(
    pair_criterion(
      "bad", "response", scale, timing = "before_target", source = "external",
      provenance = list(source = "x"), independence_status = "independent",
      independence_rationale = "independent", construct_rationale = "related",
      version = "1", aggregation = pair_aggregation(unit = "person", method = "mean")
    ),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("relations dispatch is deterministic and future methods are rejected", {
  expect_identical(
    PAIR:::pair_relations_auto_method(pair_scale("binary", c("n", "y"), "y")),
    "point_biserial_correlation"
  )
  expect_identical(
    PAIR:::pair_relations_auto_method(pair_scale("ordinal", c("l", "h"))),
    "spearman_correlation"
  )
  expect_identical(
    PAIR:::pair_relations_auto_method(pair_scale("continuous")),
    "pearson_correlation"
  )
  expect_error(
    PAIR:::pair_validate_relations_method("polychoric", pair_fixture_scale()),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    PAIR:::pair_validate_relations_method("polyserial", pair_fixture_scale()),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("mixed criterion units and aggregation contracts are rejected", {
  person_aggregation <- pair_aggregation(
    unit = "person", method = "mean", min_coverage = .8
  )
  criteria <- list(
    pair_fixture_criterion("response-c", "response"),
    pair_fixture_criterion("person-c", "person", aggregation = person_aggregation)
  )
  expect_error(
    PAIR:::pair_validate_criterion_selection(criteria),
    class = "pair_error_criterion_unit_mismatch"
  )
})

test_that("algebraically derived criteria are recorded and block relations", {
  criterion <- pair_fixture_criterion(target_relation = "algebraic_derivative")
  context <- suppressWarnings(pair_fixture_context(external_criteria = criterion))
  expect_true(any(context$unresolved$reason_code == "criterion_target_leakage"))
  expect_true(any(context$unresolved$blocking))
})

test_that("criterion observations resolve through validated context specs", {
  tables <- pair_fixture_tables()
  tables$criteria <- tibble::tibble(
    criterion_id = "unknown", unit = "response", unit_id = "001", value = "1"
  )
  data <- do.call(pair_data, tables)
  expect_error(
    audit_design(
      data,
      context = pair_fixture_context(external_criteria = pair_fixture_criterion("c1"))
    ),
    class = "pair_error_foreign_key_violation"
  )
})

test_that("group specs record attestation but do not grant authorization", {
  authorized <- pair_fixture_group()
  unauthorized <- pair_fixture_group(use_authorized = FALSE)

  expect_s3_class(authorized, "pair_group_spec")
  expect_true(authorized$use_authorized)
  context <- suppressWarnings(pair_fixture_context(
    groups = list(specs = unauthorized, privacy = pair_privacy(2))
  ))
  expect_true(any(grepl("group_authorization", context$unresolved$decision)))
})

test_that("group reference levels and evidence selection are deterministic", {
  context <- pair_fixture_context(
    groups = list(specs = pair_fixture_group(reference_level = "missing"), privacy = pair_privacy(2))
  )
  design <- suppressWarnings(audit_design(
    pair_fixture_data(include_persons = TRUE), context = context, strict = FALSE
  ))
  row <- design$blocked_modules[design$blocked_modules$module == "groups", ]
  expect_identical(row$reason_code, "group_reference_level_missing")
  expect_identical(
    PAIR:::pair_group_evidence_contract("auto", c("decisions", "differences")),
    "differences"
  )
  expect_error(
    PAIR:::pair_group_evidence_contract("category_step_distance", "differences"),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("privacy ledger distinguishes primary, complementary, intersectional, and zero cells", {
  cells <- tibble::tibble(
    cell_id = c("small", "large", "zero", "joint"),
    n_eligible = c(2, 12, 0, 3),
    group_signature = c("sex=F", "sex=M", "sex=X", "sex=F|language=L2")
  )
  partitions <- tibble::tibble(
    partition_id = c("sex-total", "sex-total", "sex-total", "joint-total", "joint-total"),
    cell_id = c("small", "large", "zero", "joint", "large")
  )
  ledger <- PAIR:::pair_suppression_ledger(cells, partitions, pair_privacy(5))
  rows <- ledger$ledger

  expect_identical(rows$status[rows$quantity_id == "small"], "suppressed")
  expect_identical(rows$suppression_type[rows$quantity_id == "small"], "primary")
  expect_identical(rows$status[rows$quantity_id == "joint"], "suppressed")
  expect_identical(rows$status[rows$quantity_id == "zero"], "not_estimable")
  expect_identical(rows$reason_code[rows$quantity_id == "zero"], "empty_stratum")
  expect_identical(rows$status[rows$quantity_id == "sex-total"], "suppressed")
  expect_identical(rows$suppression_type[rows$quantity_id == "sex-total"], "complementary")
  expect_true(is.na(rows$public_n[rows$quantity_id == "sex-total"]))
})

test_that("privacy redaction reaches result, acceptance, diagnostics, and artifacts", {
  criterion <- m2_fixture_criterion(threshold = .5)
  design <- m2_fixture_design(criteria = list(criterion))
  ledger <- PAIR:::pair_suppression_ledger(
    tibble::tibble(
      cell_id = "difference", n_eligible = 2, group_signature = "group=A"
    ),
    privacy = pair_privacy(5)
  )
  diagnostics <- list(
    sensitive = tibble::tibble(
      estimand_id = "difference", estimate = 999, denominator = 2L
    ),
    unkeyed_sensitive = tibble::tibble(estimate = 999, denominator = "2")
  )
  result <- suppressWarnings(PAIR:::pair_run_common_engine(
    design = design,
    plan = m2_fixture_plan(design),
    prepared = m2_fixture_prepared(design),
    estimator = m2_toy_estimator,
    counts = list(n_units = 6L, n_pairs = 6L),
    diagnostics = diagnostics,
    privacy_ledger = ledger,
    signal = FALSE
  ))
  protected <- estimates(result)[estimates(result)$estimand_id == "difference", ]

  expect_identical(protected$status, "suppressed")
  expect_identical(protected$reason_code, "privacy_suppression")
  expect_true(all(is.na(unlist(protected[c(
    "estimate", "std_error", "conf_low", "conf_high", "n_units", "n_pairs", "n_clusters"
  )]))))
  expect_true(is.na(diagnostics(result)$sensitive$estimate))
  expect_true(is.na(diagnostics(result)$unkeyed_sensitive$estimate))
  expect_true(is.na(diagnostics(result)$unkeyed_sensitive$denominator))
  expect_identical(acceptance(result)$verdict, "indeterminate")
  expect_identical(acceptance(result)$reason_code, "privacy_suppression")
  expect_equal(ncol(result$artifacts$bootstrap_draws), 0L)
  expect_length(result$artifacts$resample_manifests, 0L)
  expect_false(any(999 %in% unlist(result$artifacts)))
  expect_true("privacy_suppression" %in% issues(result)$code)
})

test_that("decision policy freezes rounding, boundary, missingness, and positive category", {
  policy <- pair_decision_policy(
    cuts = 49.5,
    boundary = "upper_inclusive",
    unit = "person",
    labels = c("not_pass", "pass"),
    rounding_rule = "round",
    rounding_digits = 0L,
    missing = "manual_review",
    higher_is_positive = TRUE,
    positive_category = "pass"
  )
  expect_identical(policy$rounding_stage, "before_classification")
  expect_identical(policy$boundary, "upper_inclusive")
  expect_identical(
    policy$boundary_definition,
    "score_equal_to_cut_is_assigned_to_upper_category"
  )
  expect_identical(policy$missing, "manual_review")
  expect_identical(policy$positive_category, "pass")
  expect_error(
    pair_decision_policy(
      50, "lower_inclusive", "person", c("no", "yes"),
      missing = "no_score_category"
    ),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("decision aggregation provenance and registered cut sweeps are mandatory", {
  aggregation <- pair_aggregation(
    unit = "person", method = "mean", min_coverage = .8
  )
  expect_error(
    pair_decision_policy(
      50, "lower_inclusive", "person", c("no", "yes"), aggregation = aggregation
    ),
    class = "pair_error_analysis_contract_violation"
  )
  sweep <- pair_cut_sweep(
    c(45, 50, 55), "registered sensitivity analysis", "study owner",
    "protocol", "2026-08-08T00:00:00Z", "1"
  )
  policy <- pair_decision_policy(
    50, "lower_inclusive", "person", c("no", "yes"),
    aggregation = aggregation,
    aggregation_provenance = list(policy_id = "total-v1"),
    cut_sweep = sweep
  )
  expect_false(policy$cut_sweep$optimization_permitted)
  expect_no_error(PAIR:::pair_validate_cut_sweep_request(policy, c(45, 55)))
  expect_error(
    PAIR:::pair_validate_cut_sweep_request(policy, 52),
    class = "pair_error_cut_sweep_not_registered"
  )
  no_sweep <- pair_decision_policy(50, "lower_inclusive", "person", c("no", "yes"))
  expect_error(
    PAIR:::pair_validate_cut_sweep_request(no_sweep, 50),
    class = "pair_error_cut_sweep_not_registered"
  )
})

test_that("arbitrary evidence lists cannot unlock gold-standard terminology", {
  selector <- pair_selector("human", scoring_config_id = "criterion")
  expect_error(
    pair_reference(
      "gold_standard", "single_rater", selector = selector,
      rationale = "not enough", criterion_evidence = list(anything = TRUE)
    ),
    class = "pair_error_gold_standard_evidence_required"
  )
  expect_error(
    pair_criterion_evidence(
      "criterion", "external", list(study = "x"),
      independence_status = "independent", independence_rationale = NULL,
      timing_relation = "before_target", timing_rationale = "before",
      construct_alignment_rationale = "aligned", positive_class = "yes",
      positive_class_source = "protocol", version = "1"
    ),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    pair_criterion_evidence(
      "criterion", "external", list(study = "x"),
      independence_status = "independent", independence_rationale = "independent",
      timing_relation = "before_target", timing_rationale = "before",
      construct_alignment_rationale = "aligned", positive_class = NULL,
      positive_class_source = "protocol", version = "1"
    ),
    class = "pair_error_analysis_contract_violation"
  )
})

test_that("gold gate requires structural evidence, positive class, and classification design", {
  reference <- pair_reference(
    "gold_standard", "single_rater",
    selector = pair_selector("human", scoring_config_id = "criterion"),
    rationale = "external criterion",
    criterion_evidence = pair_fixture_criterion_evidence()
  )
  context <- audit_context(
    "audit", "classification", "learners", "decision", "moderate", "second_rater",
    pair_scale("binary", c("negative", "positive"), "positive"),
    reference = reference
  )
  expect_false(PAIR:::pair_gold_terminology_available(context, FALSE))
  expect_true(PAIR:::pair_gold_terminology_available(context, TRUE))
  expect_false(any(c("accuracy", "ppv", "npv") %in% context$allowed_terminology$allowed))
  expect_true(all(c("accuracy", "ppv", "npv") %in%
    PAIR:::pair_analysis_terminology(context, TRUE)))
})

test_that("classification orientation and denominator-zero semantics are frozen", {
  orientation <- PAIR:::pair_confusion_orientation_contract()
  expect_identical(orientation$reference, "criterion_truth")
  expect_identical(orientation$target, "evaluated_classifier")
  expect_identical(orientation$FP, "target_positive_and_reference_negative")
  expect_identical(orientation$denominator_zero$status, "not_estimable")
  expect_true(is.na(orientation$denominator_zero$value))

  gold <- PAIR:::pair_m4_metric_registry("decisions")
  gold <- gold[grepl("^criterion_", gold$metric_id), ]
  expect_setequal(
    gold$metric_id,
    c(
      "criterion_sensitivity", "criterion_specificity", "criterion_accuracy",
      "criterion_ppv", "criterion_npv", "criterion_false_positive_rate",
      "criterion_false_negative_rate"
    )
  )
  expect_true(all(grepl("not_estimable", gold$missing_data_semantics)))
})

test_that("M4 registry is complete, deterministic, and estimator-free", {
  registry <- PAIR:::pair_m4_metric_registry()
  required <- c(
    "module", "metric_id", "method_id", "formula_version", "formula",
    "eligible_scale", "required_design", "required_metadata", "activation",
    "denominator_definition", "missing_data_semantics", "aggregation_behavior",
    "inference_eligible", "inference_validation_family", "auto_inference_enabled",
    "interpretation_restrictions", "backend", "registry_version"
  )
  expect_true(all(required %in% names(registry)))
  expect_setequal(unique(registry$module), c("robustness", "relations", "groups", "decisions"))
  expect_identical(anyDuplicated(registry$method_id), 0L)
  expect_true(all(registry$registry_version == 3L))
  expect_false(any(registry$auto_inference_enabled))
  expect_true(all(registry$backend == "pair_native"))
  inference_registry <- PAIR:::pair_inference_validation_registry()
  m4_validation <- inference_registry[
    inference_registry$validation_id %in% unique(registry$inference_validation_family),
  ]
  expect_setequal(
    m4_validation$validation_id,
    unique(registry$inference_validation_family)
  )
  expect_true(all(m4_validation$status == "planned_not_validated"))
  expect_false(any(m4_validation$auto_inference_enabled))
  expect_true(all(c("robustness", "relations", "groups", "decisions") %in%
    PAIR:::pair_m4_auto_dispatch_registry()$module))

  namespace <- asNamespace("PAIR")
  expect_false(exists("score_robustness", namespace, inherits = FALSE))
  expect_false(exists("score_relations", namespace, inherits = FALSE))
  expect_false(exists("group_diagnostics", namespace, inherits = FALSE))
  expect_false(exists("decision_concordance", namespace, inherits = FALSE))
})
