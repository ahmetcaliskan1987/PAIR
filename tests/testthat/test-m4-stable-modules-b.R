m4_two_source_design <- function(scale, target, comparator, context_args = list(), persons = NULL,
                                 target_status = rep("scored", length(target))) {
  n <- length(target)
  responses <- tibble::tibble(
    response_id = paste0("r", seq_len(n)), person_id = paste0("p", seq_len(n)), item_id = "i"
  )
  ratings <- tibble::tibble(
    rating_id = paste0("rating", seq_len(2L * n)), response_id = rep(responses$response_id, 2L),
    scoring_config_id = rep(c("ai", "human"), each = n), score = c(target, comparator),
    rating_status = c(target_status, rep("scored", n))
  )
  ratings$score[ratings$rating_status != "scored"] <- NA
  configs <- tibble::tibble(
    scoring_config_id = c("ai", "human"), source = c("ai", "human"), rater_id = c("model", "teacher"),
    model_id = c("m1", NA_character_), prompt_id = c("p1", NA_character_), score_origin = "individual_rating"
  )
  base <- list(purpose = "M4 test", construct = "synthetic", population = "synthetic",
    intended_use = "verification", stakes = "low", ai_role = "research", scale = scale)
  context <- do.call(audit_context, utils::modifyList(base, context_args))
  data <- pair_data(responses, ratings, configs, persons = persons)
  suppressWarnings(audit_design(data, context, strict = FALSE))
}

test_that("M4 public APIs retain their frozen signatures", {
  expect_identical(names(as.list(formals(score_robustness))), c("design", "target", "condition_ids", "expectation", "weighting", "by", "metrics", "inference"))
  expect_identical(names(as.list(formals(score_relations))), c("design", "target", "criteria", "comparator", "aggregation", "method", "contrast", "by", "inference"))
  expect_identical(names(as.list(formals(group_diagnostics))), c("design", "target", "comparator", "groups", "evidence", "conditional", "decision_policy", "by", "privacy", "inference"))
  expect_identical(names(as.list(formals(decision_concordance))), c("design", "target", "comparator", "policy", "cut_sweep", "groups", "inference"))
})

test_that("only independently validated M4 inference families enable auto dispatch", {
  registry <- PAIR:::pair_inference_validation_registry()
  m4 <- registry[registry$evidence_file == "inst/validation/m4-inference-validation.csv", , drop = FALSE]
  expect_equal(nrow(m4), 11L)
  expect_true(all(m4$status == "validated"))
  expect_true(all(m4$auto_inference_enabled))
  expect_true(all(m4$evidence_file == "inst/validation/m4-inference-validation.csv"))
  expect_true(all(PAIR:::pair_m4_metric_registry()$auto_inference_enabled))
})

test_that("robustness uses context expectations, weighting, and terminology gates", {
  scale <- pair_scale("ordinal", c("low", "mid", "high"), equal_spacing = FALSE)
  expectations <- list(
    pair_robustness_expectation("c1", "invariant", "not_applicable", "approved", "review", family_id = "f1"),
    pair_robustness_expectation("c2", "change", "higher", "approved", "review", family_id = "f1"),
    pair_robustness_expectation("c3", "change", "either", "approved", "review", family_id = "f2")
  )
  context <- audit_context("m4", "synthetic", "p", "u", "low", "research", scale, robustness = expectations)
  responses <- tibble::tibble(response_id = c("o1", "p1", "p2", "o2", "p3"), person_id = c("a", "a", "a", "b", "b"), item_id = "i")
  ratings <- tibble::tibble(rating_id = paste0("r", seq_len(5)), response_id = responses$response_id,
    scoring_config_id = "ai", score = c("low", "low", "high", "mid", "low"), rating_status = "scored")
  configs <- tibble::tibble(scoring_config_id = "ai", source = "ai", rater_id = "m", model_id = "m", prompt_id = "p", score_origin = "individual_rating")
  conditions <- tibble::tibble(condition_id = c("c1", "c2", "c3"), original_response_id = c("o1", "o1", "o2"), perturbed_response_id = c("p1", "p2", "p3"), perturbation_type = c("invariant", "increase", "either"), expected_behavior = c("invariant", "change", "change"), expected_direction = c("not_applicable", "higher", "either"), construct_review_status = "approved", family_id = c("f1", "f1", "f2"))
  design <- suppressWarnings(audit_design(pair_data(responses, ratings, configs, conditions = conditions), context, strict = FALSE))
  result <- suppressWarnings(score_robustness(design, "ai", by = NULL, metrics = c("invariance_success_rate", "expected_change_detection_rate", "direction_compliance", "category_step_distance"), weighting = "per_original", inference = pair_inference(method = "none")))
  expect_s3_class(result, "pair_robustness")
  expect_equal(result$estimates$estimate[result$estimates$metric == "invariance_success_rate"], 1)
  expect_equal(result$estimates$estimate[result$estimates$metric == "expected_change_detection_rate"], 1)
  expect_equal(result$estimates$estimate[result$estimates$metric == "direction_compliance"], 1)
  expect_true(all(c("n_original_total", "n_pairs_analyzed") %in% names(result$diagnostics$coverage)))
  expect_false(any(grepl("sensitivity", result$estimates$metric, fixed = TRUE)))
  expect_no_error(suppressWarnings(score_robustness(design, "ai", condition_ids = "c2", by = NULL, inference = pair_inference(method = "none"))))
  expect_error(score_robustness(design, "ai", expectation = "data", inference = pair_inference(method = "none")), class = "pair_error_analysis_contract_violation")
})

test_that("relations have independent hand-checkable Pearson and paired contrast results", {
  scale <- pair_scale("continuous")
  criterion <- pair_criterion("external", "response", pair_scale("continuous"), "higher", "before_target", "external", list(id = "criterion"), "independent", "independent collection", "related construct", "1")
  context <- audit_context("m4", "synthetic", "p", "u", "low", "research", scale, external_criteria = criterion)
  responses <- tibble::tibble(response_id = paste0("r", 1:5), person_id = paste0("p", 1:5), item_id = "i")
  ratings <- tibble::tibble(rating_id = paste0("r", 1:10), response_id = rep(responses$response_id, 2), scoring_config_id = rep(c("ai", "human"), each = 5), score = c(1:5, c(1, 2, 2, 4, 5)), rating_status = "scored")
  configs <- tibble::tibble(scoring_config_id = c("ai", "human"), source = c("ai", "human"), rater_id = c("a", "h"), model_id = c("m", NA), prompt_id = c("p", NA), score_origin = "individual_rating")
  criteria <- tibble::tibble(criterion_id = "external", unit = "response", unit_id = responses$response_id, value = 1:5)
  design <- suppressWarnings(audit_design(pair_data(responses, ratings, configs, criteria = criteria), context, strict = FALSE))
  result <- score_relations(design, "ai", "external", comparator = "human", inference = pair_inference(method = "none"))
  target <- result$estimates$estimate[grepl("__target$", result$estimates$estimand_id)]
  comparator <- result$estimates$estimate[grepl("__comparator$", result$estimates$estimand_id)]
  contrast <- result$estimates$estimate[grepl("target_minus_comparator", result$estimates$estimand_id)]
  expect_equal(target, 1)
  expect_equal(comparator, stats::cor(c(1, 2, 2, 4, 5), 1:5))
  expect_equal(contrast, target - comparator)
  expect_s3_class(result, "pair_relations")
  inferred <- suppressWarnings(score_relations(
    design, "ai", "external", comparator = "human",
    inference = pair_inference(reps = 25L, seed = 19L)
  ))
  expect_identical(inferred$plan$inference$method, "cluster_bootstrap")
  expect_false(any(inferred$estimates$reason_code == "inference_contract_not_validated", na.rm = TRUE))
})

test_that("group diagnostics enforce disclosure control and preserve reference contrasts", {
  scale <- pair_scale("ordinal", c("low", "high"), equal_spacing = FALSE)
  spec <- pair_group("group", "screening", "A", TRUE, "protocol", list(id = "protocol"))
  people <- tibble::tibble(person_id = paste0("p", 1:4), group = c("A", "A", "B", "B"))
  design <- m4_two_source_design(scale, c("low", "high", "high", "low"), c("low", "low", "high", "high"),
    context_args = list(groups = list(specs = spec, privacy = pair_privacy(3))), persons = people)
  result <- suppressWarnings(group_diagnostics(design, "ai", "human", "group", evidence = "differences", inference = pair_inference(method = "none")))
  expect_s3_class(result, "pair_group_diagnostics")
  expect_true(any(result$estimates$status == "suppressed"))
  suppressed <- result$estimates$status == "suppressed"
  expect_true(all(is.na(result$estimates$estimate[suppressed])))
  expect_true(any(result$estimates$metric == "reference_group_contrast"))
  expect_s3_class(result$artifacts$privacy_ledger, "pair_suppression_ledger")
  expect_true(all(result$diagnostics$assumptions$status %in% PAIR:::pair_result_schema()$assumption_status))
  expect_true(is.null(result$artifacts$bootstrap_draws))
})

test_that("decision policy applies lower-inclusive boundaries, no-score policy, sweep registration, and gold gate", {
  scale <- pair_scale("continuous")
  sweep <- pair_cut_sweep(c(2, 3, 4), "sensitivity", "owner", "protocol", "2026-08-08T00:00:00Z", "1")
  policy <- pair_decision_policy(3, "lower_inclusive", "response", c("no", "yes"), missing = "no_score_category", no_score_label = "no_score", cut_sweep = sweep)
  selector <- pair_selector(source = "human", scoring_config_id = "human")
  evidence <- pair_criterion_evidence("truth", "external", list(id = "gold"), "independent", "independent", "before_target", "before", "aligned", "yes", "protocol", "1")
  reference <- pair_reference("gold_standard", "single_rater", selector = selector, rationale = "validated structural gate", criterion_evidence = evidence)
  context <- audit_context("m4", "synthetic", "p", "u", "low", "research", scale, decision_policy = policy, reference = reference)
  responses <- tibble::tibble(response_id = paste0("r", 1:4), person_id = paste0("p", 1:4), item_id = "i")
  ratings <- tibble::tibble(rating_id = paste0("q", 1:8), response_id = rep(responses$response_id, 2), scoring_config_id = rep(c("ai", "human"), each = 4), score = c(3, 4, NA, 1, 3, 3, 4, 1), rating_status = c("scored", "scored", "unscored", "scored", rep("scored", 4)))
  configs <- tibble::tibble(scoring_config_id = c("ai", "human"), source = c("ai", "human"), rater_id = c("a", "h"), model_id = c("m", NA), prompt_id = c("p", NA), score_origin = "individual_rating")
  design <- suppressWarnings(audit_design(pair_data(responses, ratings, configs), context, strict = FALSE))
  result <- suppressWarnings(decision_concordance(design, "ai", "human", cut_sweep = c(2, 4), inference = pair_inference(method = "none")))
  expect_s3_class(result, "pair_decision_concordance")
  expect_true(all(c("criterion_sensitivity", "criterion_specificity", "criterion_accuracy") %in% result$estimates$metric))
  expect_true(any(result$estimates$metric == "cut_sweep_sensitivity_analysis"))
  expect_true(any(result$diagnostics$transition$reference_decision == "no"))
  expect_error(decision_concordance(design, "ai", "human", cut_sweep = 2.5, inference = pair_inference(method = "none")), class = "pair_error_cut_sweep_not_registered")
})

test_that("robustness weighting and ordinal gates have hand-checkable behavior", {
  scale <- pair_scale("ordinal", c("low", "mid", "high"), equal_spacing = FALSE)
  context <- audit_context(
    "m4", "synthetic", "p", "u", "low", "research", scale,
    robustness = list(
      pair_robustness_expectation("a", "change", "higher", "approved", "review", family_id = "f1"),
      pair_robustness_expectation("b", "change", "higher", "approved", "review", family_id = "f1"),
      pair_robustness_expectation("c", "change", "higher", "approved", "review", family_id = "f2")
    )
  )
  responses <- tibble::tibble(
    response_id = c("o1", "p1", "p2", "o2", "p3"), person_id = c("a", "a", "a", "b", "b"), item_id = "i"
  )
  ratings <- tibble::tibble(
    rating_id = paste0("r", seq_len(5)), response_id = responses$response_id,
    scoring_config_id = "ai", score = c("low", "high", "low", "low", "high"), rating_status = "scored"
  )
  configs <- tibble::tibble(scoring_config_id = "ai", source = "ai", rater_id = "m", model_id = "m", prompt_id = "p", score_origin = "individual_rating")
  conditions <- tibble::tibble(
    condition_id = c("a", "b", "c"), original_response_id = c("o1", "o1", "o2"), perturbed_response_id = c("p1", "p2", "p3"),
    perturbation_type = "registered", expected_behavior = "change", expected_direction = "higher", construct_review_status = "approved", family_id = c("f1", "f1", "f2")
  )
  design <- suppressWarnings(audit_design(pair_data(responses, ratings, configs, conditions = conditions), context, strict = FALSE))
  per_pair <- suppressWarnings(score_robustness(design, "ai", weighting = "per_pair", by = NULL, metrics = "expected_change_detection_rate", inference = pair_inference(method = "none")))
  per_original <- suppressWarnings(score_robustness(design, "ai", weighting = "per_original", by = NULL, metrics = "expected_change_detection_rate", inference = pair_inference(method = "none")))
  expect_equal(per_pair$estimates$estimate, 2 / 3)
  expect_equal(per_original$estimates$estimate, .75)
  steps <- suppressWarnings(score_robustness(design, "ai", by = NULL, metrics = "category_step_distance", inference = pair_inference(method = "none")))
  expect_equal(steps$estimates$estimate, 1.5)
  expect_error(score_robustness(design, "ai", metrics = "mean_signed_change", inference = pair_inference(method = "none")), class = "pair_error_scale_metric_mismatch")
})

test_that("relations dispatch has independent Spearman and point-biserial checks", {
  binary <- pair_scale("binary", c("no", "yes"), positive_category = "yes")
  criterion <- pair_criterion("criterion", "response", binary, "higher", "before_target", "external", list(id = "criterion"), "independent", "rationale", "related", "1")
  responses <- tibble::tibble(response_id = paste0("r", 1:4), person_id = paste0("p", 1:4), item_id = "i")
  ratings <- tibble::tibble(rating_id = paste0("rating", 1:8), response_id = rep(responses$response_id, 2L), scoring_config_id = rep(c("ai", "human"), each = 4L), score = c(0, 1, 0, 1, 0, 0, 1, 1), rating_status = "scored")
  configs <- tibble::tibble(scoring_config_id = c("ai", "human"), source = c("ai", "human"), rater_id = c("model", "human"), model_id = c("m", NA_character_), prompt_id = c("p", NA_character_), score_origin = "individual_rating")
  criteria <- tibble::tibble(criterion_id = "criterion", unit = "response", unit_id = responses$response_id, value = c("no", "yes", "no", "yes"))
  context <- audit_context("m4", "synthetic", "p", "u", "low", "research", pair_scale("continuous"), external_criteria = criterion)
  design <- suppressWarnings(audit_design(pair_data(responses, ratings, configs, criteria = criteria), context, strict = FALSE))
  result <- suppressWarnings(score_relations(design, "ai", "criterion", method = "auto", inference = pair_inference(method = "none")))
  expect_identical(result$estimates$metric[[1L]], "point_biserial_correlation")
  expect_equal(result$estimates$estimate[[1L]], stats::cor(c(0, 1, 0, 1), c(0, 1, 0, 1)))
  expect_error(score_relations(design, "ai", "criterion", method = "pearson", inference = pair_inference(method = "none")), class = "pair_error_scale_metric_mismatch")
})

test_that("group conditional model, explicit eligibility, and zero cells retain frozen semantics", {
  people <- tibble::tibble(person_id = paste0("p", 1:8), group = rep(c("A", "B"), each = 4))
  comparator <- rep(1:4, 2)
  centered <- comparator - mean(comparator)
  target <- comparator + ifelse(people$group == "B", .4 + .1 * centered, 0) + .2 * centered
  spec <- pair_group("group", "screening", "A", TRUE, "protocol", list(id = "protocol"))
  design <- m4_two_source_design(
    pair_scale("continuous"), target, comparator,
    context_args = list(groups = list(specs = spec, privacy = pair_privacy(1))), persons = people
  )
  result <- suppressWarnings(group_diagnostics(design, "ai", "human", "group", evidence = "differences", inference = pair_inference(method = "none")))
  b_center <- result$estimates$estimate[grepl("group__group__B__group_difference_at_center$", result$estimates$estimand_id)]
  slope <- result$estimates$estimate[grepl("comparator_slope$", result$estimates$estimand_id)]
  interaction <- result$estimates$estimate[grepl("group__group__B__group_comparator_interaction$", result$estimates$estimand_id)]
  expect_equal(b_center, .4, tolerance = 1e-10)
  expect_equal(slope, .2, tolerance = 1e-10)
  expect_equal(interaction, .1, tolerance = 1e-10)
  expect_error(group_diagnostics(design, "ai", "human", "group", evidence = "agreement", inference = pair_inference(method = "none")), class = "pair_error_analysis_contract_violation")

  ordinal_people <- tibble::tibble(person_id = paste0("p", 1:4), group = c("A", "A", "B", "B"))
  ordinal_design <- m4_two_source_design(
    pair_scale("ordinal", c("low", "high"), equal_spacing = FALSE),
    c("high", "high", "high", "high"), c("low", "low", "low", "low"),
    context_args = list(groups = list(specs = spec, privacy = pair_privacy(1))), persons = ordinal_people
  )
  categorical <- suppressWarnings(group_diagnostics(ordinal_design, "ai", "human", "group", evidence = "differences", inference = pair_inference(method = "none")))
  empty <- categorical$estimates$metric == "conditional_higher_rate" & grepl("__high$", categorical$estimand_id)
  expect_true(all(categorical$estimates$status[empty] == "not_estimable"))
  expect_true(all(categorical$estimates$reason_code[empty] == "empty_stratum"))
})

test_that("privacy ledger prevents primary/complementary and bootstrap artifact leakage", {
  scale <- pair_scale("ordinal", c("low", "high"), equal_spacing = FALSE)
  spec <- pair_group("group", "screening", "A", TRUE, "protocol", list(id = "protocol"))
  people <- tibble::tibble(person_id = paste0("p", 1:6), group = c("A", "A", rep("B", 4)))
  design <- m4_two_source_design(
    scale, c("high", "low", "high", "low", "high", "low"), rep("low", 6),
    context_args = list(groups = list(specs = spec, privacy = pair_privacy(3))), persons = people
  )
  result <- suppressWarnings(group_diagnostics(
    design, "ai", "human", "group", evidence = "differences",
    inference = pair_inference(method = "cluster_bootstrap", reps = 25L, seed = 91L, keep_draws = TRUE)
  ))
  ledger <- result$artifacts$privacy_ledger$ledger
  expect_true(any(ledger$suppression_type == "primary", na.rm = TRUE))
  expect_true(any(ledger$suppression_type == "complementary", na.rm = TRUE))
  suppressed <- result$estimates$status == "suppressed"
  expect_true(all(is.na(result$estimates$n_units[suppressed])))
  expect_true(all(is.na(result$missingness$available_units[result$missingness$estimand_id %in% result$estimates$estimand_id[suppressed]])))
  expect_equal(ncol(result$artifacts$bootstrap_draws), 0L)
  expect_length(result$artifacts$resample_manifests, 0L)
  protected <- result$diagnostics$cell_coverage$cell_id %in% result$estimates$estimand_id[suppressed]
  expect_true(all(is.na(result$diagnostics$cell_coverage$n_eligible[protected])))
})

test_that("decision classification is boundary-correct, excludes no-score from gold denominators, and is row-order invariant", {
  scale <- pair_scale("continuous")
  policy <- pair_decision_policy(3, "lower_inclusive", "response", c("no", "yes"), missing = "no_score_category", no_score_label = "no_score")
  selector <- pair_selector(source = "human", scoring_config_id = "human")
  evidence <- pair_criterion_evidence("truth", "external", list(id = "gold"), "independent", "why", "before_target", "when", "aligned", "yes", "source", "1")
  reference <- pair_reference("gold_standard", "single_rater", selector = selector, rationale = "r", criterion_evidence = evidence)
  people <- tibble::tibble(person_id = paste0("p", 1:4), group = "A")
  design <- m4_two_source_design(
    scale, c(4, 4, NA, 1), c(4, 3, 4, 1),
    context_args = list(decision_policy = policy, reference = reference), persons = people,
    target_status = c("scored", "scored", "unscored", "scored")
  )
  result <- suppressWarnings(decision_concordance(design, "ai", "human", inference = pair_inference(method = "none")))
  sensitivity <- result$estimates$estimate[result$estimates$metric == "criterion_sensitivity"]
  expect_equal(sensitivity, 1)
  expect_true(all(result$diagnostics$transition$denominator[result$diagnostics$transition$reference_decision == "no_score"] == 0))
  reversed <- design
  reversed$pair_data$ratings <- design$pair_data$ratings[rev(seq_len(nrow(design$pair_data$ratings))), , drop = FALSE]
  reversed_result <- suppressWarnings(decision_concordance(reversed, "ai", "human", inference = pair_inference(method = "none")))
  expect_equal(result$estimates, reversed_result$estimates)
  expect_identical(result$analysis_id, reversed_result$analysis_id)
})
