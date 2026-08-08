# Core-only Pre-M5 smoke: constructing and inspecting the G-study control
# contract must not load or require the Suggested lme4 backend.

stopifnot(requireNamespace("PAIR", quietly = TRUE))
forbidden <- c("shiny", "lme4", "irr", "irrCAC", "psych", "SimplyAgree")
stopifnot(!any(forbidden %in% loadedNamespaces()))

control <- PAIR::pair_g_control()
mapping <- PAIR:::pair_gstudy_control_mapping(control)
backend <- PAIR:::pair_gstudy_backend_registry()

stopifnot(
  inherits(control, "pair_g_control"),
  identical(control$optimizer, "nloptwrap"),
  identical(mapping$optimizer, "nloptwrap"),
  identical(mapping$optCtrl$algorithm, "NLOPT_LN_BOBYQA"),
  identical(backend$fallback_permitted, FALSE),
  !any(forbidden %in% loadedNamespaces())
)

# Template-C mapping is a canonical-data contract and must remain usable with
# only core Imports; this smoke deliberately does not fit an lme4 model.
cells <- expand.grid(
  person_id = c("p1", "p2"), item_id = c("i1", "i2"),
  condition_id = c("c1", "c2"), KEEP.OUT.ATTRS = FALSE,
  stringsAsFactors = FALSE
)
cells$response_id <- paste0("r", seq_len(nrow(cells)))
cells$rating_id <- paste0("a", seq_len(nrow(cells)))
context <- PAIR::audit_context(
  "Template-C core smoke", "synthetic score", "synthetic persons", "verification",
  "low", "research", PAIR::pair_scale("continuous", limits = c(-100, 100)),
  facets = list(
    PAIR::pair_facet("item_id", "random", "sampled items"),
    PAIR::pair_facet("condition_id", "random", "sampled conditions")
  )
)
data <- PAIR::pair_data(
  cells[c("response_id", "person_id", "item_id")],
  data.frame(
    rating_id = cells$rating_id, response_id = cells$response_id,
    scoring_config_id = "ai", score = seq_len(nrow(cells)),
    rating_status = "scored", stringsAsFactors = FALSE
  ),
  data.frame(
    scoring_config_id = "ai", source = "ai", rater_id = "model",
    score_origin = "individual_rating", stringsAsFactors = FALSE
  ),
  scoring_conditions = data.frame(
    condition_id = c("c1", "c2"), condition_label = c("Condition 1", "Condition 2"),
    stringsAsFactors = FALSE
  ),
  rating_conditions = cells[c("rating_id", "condition_id")]
)
design <- suppressWarnings(PAIR::audit_design(data, context, strict = FALSE))
mapped <- PAIR:::pair_gstudy_template_c_observations(design, "ai")
stopifnot(
  identical(mapped$condition_source, "rating_conditions.condition_id"),
  identical(mapped$divisors$divisors, c(n_i = 2L, n_c = 2L)),
  !any(forbidden %in% loadedNamespaces())
)

# M5 exports the experimental entry point, but the core installation must
# still stop at the optional-backend boundary rather than loading or replacing
# lme4. The small valid Template-C map is sufficient because the dependency
# check occurs after contract validation and before fitting.
if (!nzchar(system.file(package = "lme4"))) {
  backend_condition <- tryCatch({
    PAIR::score_gstudy(
      design, "ai", "person_id", c("item_id", "condition_id"),
      inference = PAIR::pair_inference("none")
    )
    FALSE
  }, pair_error_backend_not_available = function(e) TRUE)
  stopifnot(isTRUE(backend_condition))
}
stopifnot(!any(forbidden %in% loadedNamespaces()))
