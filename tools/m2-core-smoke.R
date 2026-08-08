suppressPackageStartupMessages(library(PAIR))

scale <- pair_scale("continuous", limits = c(-10, 10))
icc <- pair_icc(
  model = "two_way_random",
  definition = "absolute_agreement",
  unit = "single",
  target = "rater_universe",
  aggregation = pair_aggregation(method = "none")
)
context <- audit_context(
  purpose = "M2 core smoke test",
  construct = "synthetic score",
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
    score = c(0, 1, 1, 2),
    rating_status = "scored"
  ),
  scoring_configs = data.frame(
    scoring_config_id = c("h", "a"),
    source = c("human", "ai"),
    rater_id = c("teacher", "model"),
    score_origin = "individual_rating"
  )
)
design <- suppressWarnings(audit_design(data, context = context, strict = FALSE))
method <- PAIR:::pair_method_record(
  "m2_smoke", "Test-only mean", "mean callback", "complete",
  backend_id = "pair_m2_smoke", backend_version = "1",
  inference_validation_id = "m2-common-mechanics-v1",
  auto_inference_enabled = TRUE
)
estimands <- data.frame(
  estimand_id = c("target", "comparator", "difference"),
  metric = c("mean", "mean", "mean_difference"),
  method_id = "m2_smoke",
  primary = c(FALSE, FALSE, TRUE),
  required = TRUE,
  stratum = NA_character_
)
plan <- PAIR:::pair_build_analysis_plan(
  design, "Test-only mean contrast", "differences", "a", "h", "all",
  estimands = estimands,
  methods = method,
  inference = pair_inference(reps = 16L, seed = 42L),
  contrasts = list(difference = c(target = 1, comparator = -1))
)
prepared <- data.frame(
  response_id = c("001", "002"),
  target = c(1, 2),
  comparator = c(0, 1)
)
estimator <- function(x, draw_id) PAIR:::pair_estimator_output(c(
  target = mean(x$target), comparator = mean(x$comparator)
))
result <- PAIR:::pair_run_common_engine(
  design, plan, prepared, estimator,
  counts = list(n_units = 2L, n_pairs = 2L), signal = FALSE
)

stopifnot(
  inherits(icc, "pair_icc_spec"),
  inherits(result, "pair_result"),
  identical(result$status, "complete"),
  identical(estimates(result)$estimate[estimates(result)$estimand_id == "difference"], 1),
  identical(pair_warnings(result), issues(result)[issues(result)$severity == "warning", ]),
  identical(result$provenance$seed, 42L),
  !any(c(
    "shiny", "lme4", "irr", "irrCAC", "psych", "SimplyAgree"
  ) %in% loadedNamespaces())
)

cat("PAIR M2 core smoke test: OK\n")
