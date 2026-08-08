suppressPackageStartupMessages(library(PAIR))

scale <- pair_scale("ordinal", c("1", "2"))
context <- audit_context(
  purpose = "core smoke test",
  construct = "score quality",
  population = "synthetic units",
  intended_use = "contract verification",
  stakes = "low",
  ai_role = "research",
  scale = scale
)
data <- pair_data(
  responses = data.frame(
    response_id = c("001", "002"),
    person_id = c("p1", "p2"),
    item_id = c("i1", "i1")
  ),
  ratings = data.frame(
    rating_id = c("h1", "h2", "a1", "a2"),
    response_id = c("001", "002", "001", "002"),
    scoring_config_id = c("h", "h", "a", "a"),
    score = c(1, 2, 1, 2),
    rating_status = "scored"
  ),
  scoring_configs = data.frame(
    scoring_config_id = c("h", "a"),
    source = c("human", "ai"),
    rater_id = c("teacher", "model"),
    score_origin = "individual_rating"
  )
)
design <- audit_design(data, context = context)

stopifnot(
  inherits(scale, "pair_scale_spec"),
  inherits(context, "pair_context"),
  inherits(data, "pair_data"),
  inherits(design, "pair_design"),
  identical(context$status, "complete"),
  identical(data$fingerprint, design$data_fingerprint),
  nrow(design$pair_map) == 2L,
  all(c("agreement", "differences") %in%
    design$eligible_modules$module[design$eligible_modules$eligible]),
  !anyDuplicated(PAIR:::pair_condition_registry()$code)
)

forbidden_loaded <- intersect(
  c("shiny", "lme4", "irrCAC", "SimplyAgree"),
  loadedNamespaces()
)
if (length(forbidden_loaded) > 0L) {
  stop(
    "Heavy Suggested namespaces were loaded: ",
    paste(forbidden_loaded, collapse = ", "),
    call. = FALSE
  )
}

cat("PAIR M1 core smoke test: OK\n")
