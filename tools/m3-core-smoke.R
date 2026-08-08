stopifnot(requireNamespace("PAIR", quietly = TRUE))
stopifnot(!any(c("shiny", "lme4", "irr", "irrCAC", "psych", "SimplyAgree") %in% loadedNamespaces()))

responses <- data.frame(
  response_id = sprintf("r%02d", 1:8),
  person_id = sprintf("p%02d", 1:8),
  item_id = "i1",
  stringsAsFactors = FALSE
)
ratings <- data.frame(
  rating_id = c(paste0("a", 1:8), paste0("h", 1:8)),
  response_id = rep(responses$response_id, 2L),
  scoring_config_id = rep(c("ai", "human"), each = 8L),
  score = c(1:8 + rep(c(0, .2), 4L), 1:8),
  rating_status = "scored",
  stringsAsFactors = FALSE
)
configs <- data.frame(
  scoring_config_id = c("ai", "human"),
  source = c("ai", "human"),
  rater_id = c("model", "teacher"),
  model_id = c("m1", NA_character_),
  prompt_id = c("p1", NA_character_),
  score_origin = "individual_rating",
  stringsAsFactors = FALSE
)
context <- PAIR::audit_context(
  "M3 core smoke", "synthetic score", "synthetic units", "verification",
  "low", "research", PAIR::pair_scale("continuous")
)
design <- suppressWarnings(PAIR::audit_design(
  PAIR::pair_data(responses, ratings, configs), context, strict = FALSE
))
agreement <- suppressWarnings(PAIR::score_agreement(
  design, "ai", "human", inference = PAIR::pair_inference(method = "none")
))
differences <- suppressWarnings(PAIR::score_differences(
  design, "ai", "human", inference = PAIR::pair_inference(method = "none")
))

stopifnot(inherits(agreement, "pair_agreement"), inherits(differences, "pair_differences"))
stopifnot(all(agreement$provenance$methods$backend_id == "pair_native"))
stopifnot(all(differences$provenance$methods$backend_id == "pair_native"))

# Pre-M4 contract constructors must remain core-only even though the four M4
# evidence estimators are intentionally absent at this milestone.
criterion_scale <- PAIR::pair_scale("binary", c("no", "yes"), "yes")
criterion <- PAIR::pair_criterion(
  "criterion-1", "response", criterion_scale,
  timing = "before_target", source = "external assessment",
  provenance = list(study = "smoke"), independence_status = "independent",
  independence_rationale = "independent source",
  construct_rationale = "predeclared relation", version = "1"
)
group <- PAIR::pair_group(
  "group", "diagnostic screening", "A", TRUE, "study protocol",
  list(protocol = "smoke")
)
sweep <- PAIR::pair_cut_sweep(
  c(45, 50, 55), "sensitivity analysis", "owner", "protocol",
  "2026-08-08T00:00:00Z", "1"
)
decision <- PAIR::pair_decision_policy(
  50, "lower_inclusive", "person", c("no", "yes"), cut_sweep = sweep
)
criterion_evidence <- PAIR::pair_criterion_evidence(
  "criterion-1", "external assessment", list(study = "smoke"),
  independence_status = "independent",
  independence_rationale = "independent source",
  timing_relation = "before_target", timing_rationale = "recorded before target",
  construct_alignment_rationale = "predeclared alignment", positive_class = "yes",
  positive_class_source = "protocol", version = "1"
)
stopifnot(
  inherits(criterion, "pair_criterion_spec"),
  inherits(group, "pair_group_spec"),
  inherits(decision, "pair_decision_policy_spec"),
  inherits(criterion_evidence, "pair_criterion_evidence_spec")
)
stopifnot(!any(c("shiny", "lme4", "irr", "irrCAC", "psych", "SimplyAgree") %in% loadedNamespaces()))
