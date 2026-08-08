m3_design_two_sources <- function(
  target_score,
  comparator_score,
  scale,
  target_id = "ai",
  comparator_id = "human",
  context_args = list(),
  target_status = rep("scored", length(target_score)),
  comparator_status = rep("scored", length(comparator_score)),
  reverse_rows = FALSE
) {
  n <- length(target_score)
  stopifnot(length(comparator_score) == n)
  responses <- tibble::tibble(
    response_id = sprintf("r%03d", seq_len(n)),
    person_id = sprintf("p%03d", seq_len(n)),
    item_id = rep(c("i1", "i2"), length.out = n)
  )
  ratings <- tibble::tibble(
    rating_id = c(paste0("t", seq_len(n)), paste0("c", seq_len(n))),
    response_id = rep(responses$response_id, 2L),
    scoring_config_id = rep(c(target_id, comparator_id), each = n),
    score = c(target_score, comparator_score),
    rating_status = c(target_status, comparator_status)
  )
  ratings$score[ratings$rating_status != "scored"] <- NA
  configs <- tibble::tibble(
    scoring_config_id = c(target_id, comparator_id),
    source = c("ai", "human"),
    rater_id = c("model", "teacher"),
    model_id = c("m1", NA_character_),
    prompt_id = c("prompt1", NA_character_),
    score_origin = "individual_rating"
  )
  if (isTRUE(reverse_rows)) {
    responses <- responses[nrow(responses):1, , drop = FALSE]
    ratings <- ratings[nrow(ratings):1, , drop = FALSE]
    configs <- configs[nrow(configs):1, , drop = FALSE]
  }
  base <- list(
    purpose = "M3 software verification",
    construct = "synthetic observed score",
    population = "synthetic units",
    intended_use = "contract verification",
    stakes = "low",
    ai_role = "research",
    scale = scale
  )
  context <- do.call(PAIR::audit_context, utils::modifyList(base, context_args))
  data <- PAIR::pair_data(responses, ratings, configs)
  suppressWarnings(PAIR::audit_design(data, context, strict = FALSE))
}

m3_binary_design <- function(context_args = list()) {
  m3_design_two_sources(
    target_score = c("no", "no", "no", "no", "yes", "no", "yes", "yes", "yes", "yes"),
    comparator_score = rep(c("no", "yes"), each = 5L),
    scale = PAIR::pair_scale("binary", c("no", "yes"), "yes"),
    context_args = context_args
  )
}

m3_ordinal_design <- function(equal_spacing = FALSE) {
  m3_design_two_sources(
    target_score = c("1", "2", "2", "3", "2", "3"),
    comparator_score = c("1", "1", "2", "2", "3", "3"),
    scale = PAIR::pair_scale(
      "ordinal", c("1", "2", "3"), equal_spacing = equal_spacing
    )
  )
}

m3_continuous_design <- function(context_args = list()) {
  m3_design_two_sources(
    target_score = c(1.2, 1.8, 3.1, 4.4, 4.5),
    comparator_score = 1:5,
    scale = PAIR::pair_scale("continuous"),
    context_args = context_args
  )
}

m3_stability_design <- function(scale = PAIR::pair_scale("continuous"), scores = NULL) {
  if (is.null(scores)) {
    scores <- rbind(
      run1 = c(1, 2, 3, 4),
      run2 = c(1.2, 1.8, 3.3, 3.7)
    )
  }
  n <- ncol(scores)
  responses <- tibble::tibble(
    response_id = sprintf("r%02d", seq_len(n)),
    person_id = sprintf("p%02d", seq_len(n)),
    item_id = "i1"
  )
  runs <- rownames(scores)
  ratings <- tibble::tibble(
    rating_id = paste0("rating", seq_len(length(scores))),
    response_id = rep(responses$response_id, times = nrow(scores)),
    scoring_config_id = "ai",
    score = as.vector(t(scores)),
    rating_status = "scored",
    run_id = rep(runs, each = n)
  )
  ratings$score <- unlist(lapply(seq_len(nrow(scores)), function(i) scores[i, ]), use.names = FALSE)
  configs <- tibble::tibble(
    scoring_config_id = "ai", source = "ai", rater_id = "model",
    model_id = "m1", prompt_id = "prompt1", score_origin = "individual_rating"
  )
  context <- PAIR::audit_context(
    "M3 stability verification", "synthetic observed score", "synthetic units",
    "contract verification", "low", "research", scale
  )
  data <- PAIR::pair_data(responses, ratings, configs)
  suppressWarnings(PAIR::audit_design(data, context, strict = FALSE))
}

m3_estimate <- function(result, id) {
  result$estimates$estimate[match(id, result$estimates$estimand_id)]
}
