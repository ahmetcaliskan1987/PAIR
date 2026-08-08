# Core-only M4 smoke: no Suggested package may load for native M0--M4 paths.

stopifnot(requireNamespace("PAIR", quietly = TRUE))
forbidden <- c("shiny", "lme4", "irr", "irrCAC", "psych", "SimplyAgree")
stopifnot(!any(forbidden %in% loadedNamespaces()))

responses <- data.frame(
  response_id = sprintf("r%02d", 1:8), person_id = sprintf("p%02d", 1:8),
  item_id = "i1", stringsAsFactors = FALSE
)
configs <- data.frame(
  scoring_config_id = c("ai", "human"), source = c("ai", "human"),
  rater_id = c("model", "teacher"), model_id = c("m1", NA_character_),
  prompt_id = c("p1", NA_character_), score_origin = "individual_rating",
  stringsAsFactors = FALSE
)
ratings <- data.frame(
  rating_id = c(paste0("a", 1:8), paste0("h", 1:8)),
  response_id = rep(responses$response_id, 2L), scoring_config_id = rep(c("ai", "human"), each = 8L),
  score = c(1:8 + rep(c(0, .2), 4L), 1:8), rating_status = "scored", stringsAsFactors = FALSE
)
criterion <- PAIR::pair_criterion(
  "external", "response", PAIR::pair_scale("continuous"), timing = "before_target",
  source = "external", provenance = list(study = "smoke"), independence_status = "independent",
  independence_rationale = "independent collection", construct_rationale = "related construct", version = "1"
)
group <- PAIR::pair_group("group", "screening", "A", TRUE, "protocol", list(protocol = "smoke"))
policy <- PAIR::pair_decision_policy(4, "lower_inclusive", "response", c("no", "yes"))
context <- PAIR::audit_context(
  "M4 core smoke", "synthetic score", "synthetic units", "verification", "low", "research",
  PAIR::pair_scale("continuous"), external_criteria = criterion,
  groups = list(specs = group, privacy = PAIR::pair_privacy(1)), decision_policy = policy
)
persons <- data.frame(person_id = responses$person_id, group = rep(c("A", "B"), each = 4), stringsAsFactors = FALSE)
criteria <- data.frame(criterion_id = "external", unit = "response", unit_id = responses$response_id, value = 1:8)
design <- suppressWarnings(PAIR::audit_design(
  PAIR::pair_data(responses, ratings, configs, persons = persons, criteria = criteria), context, strict = FALSE
))
agreement <- suppressWarnings(PAIR::score_agreement(design, "ai", "human", inference = PAIR::pair_inference(method = "none")))
relations <- suppressWarnings(PAIR::score_relations(design, "ai", "external", comparator = "human", inference = PAIR::pair_inference(method = "none")))
groups <- suppressWarnings(PAIR::group_diagnostics(design, "ai", "human", "group", inference = PAIR::pair_inference(method = "none")))
decisions <- suppressWarnings(PAIR::decision_concordance(design, "ai", "human", inference = PAIR::pair_inference(method = "none")))
stopifnot(
  inherits(agreement, "pair_agreement"), inherits(relations, "pair_relations"),
  inherits(groups, "pair_group_diagnostics"), inherits(decisions, "pair_decision_concordance")
)

# Robustness intentionally uses its own context/data because every context
# expectation must have a complete condition-manifest counterpart.
robustness <- PAIR::pair_robustness_expectation("condition", "invariant", "not_applicable", "approved", "registered", family_id = "f1")
robust_context <- PAIR::audit_context(
  "M4 robustness smoke", "synthetic score", "synthetic units", "verification", "low", "research",
  PAIR::pair_scale("continuous"), robustness = robustness
)
robust_responses <- data.frame(response_id = c("o", "p"), person_id = "rp", item_id = "i", stringsAsFactors = FALSE)
robust_ratings <- data.frame(rating_id = c("o", "p"), response_id = c("o", "p"), scoring_config_id = "ai", score = c(2, 2), rating_status = "scored")
robust_configs <- data.frame(scoring_config_id = "ai", source = "ai", rater_id = "model", model_id = "m1", prompt_id = "p1", score_origin = "individual_rating")
conditions <- data.frame(condition_id = "condition", original_response_id = "o", perturbed_response_id = "p", perturbation_type = "invariant", expected_behavior = "invariant", expected_direction = "not_applicable", construct_review_status = "approved", family_id = "f1")
robust_design <- suppressWarnings(PAIR::audit_design(PAIR::pair_data(robust_responses, robust_ratings, robust_configs, conditions = conditions), robust_context, strict = FALSE))
robust_result <- suppressWarnings(PAIR::score_robustness(robust_design, "ai", inference = PAIR::pair_inference(method = "none")))
stopifnot(inherits(robust_result, "pair_robustness"))
stopifnot(!any(forbidden %in% loadedNamespaces()))
