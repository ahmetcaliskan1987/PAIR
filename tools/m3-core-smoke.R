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
stopifnot(!any(c("shiny", "lme4", "irr", "irrCAC", "psych", "SimplyAgree") %in% loadedNamespaces()))
