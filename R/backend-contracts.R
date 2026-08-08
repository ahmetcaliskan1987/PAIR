.pair_icc_backend_support <- tibble::tibble(
  model = c(
    "one_way_random",
    "two_way_random", "two_way_random",
    "two_way_mixed", "two_way_mixed"
  ),
  definition = c(
    "absolute_agreement",
    "absolute_agreement", "consistency",
    "consistency", "absolute_agreement"
  ),
  target = c(
    "rater_universe",
    "rater_universe", "rater_universe",
    "named_raters", "named_raters"
  ),
  supported = c(TRUE, TRUE, TRUE, TRUE, FALSE),
  backend_model = c("oneway", "twoway", "twoway", "twoway", NA_character_),
  backend_type = c("consistency", "agreement", "consistency", "consistency", NA_character_),
  reference_form = c(
    "ICC(1,1)/ICC(1,k)",
    "ICC(A,1)/ICC(A,k)",
    "ICC(C,1)/ICC(C,k)",
    "ICC(3,1)/ICC(3,k)",
    "two-way mixed absolute agreement"
  ),
  golden_reference = c(
    "Koo-Li corrected ICC(1) formula + psych ICC1/ICC1k",
    "Koo-Li ICC(A) formula + psych ICC2/ICC2k",
    "Koo-Li ICC(C) independent formula",
    "Koo-Li ICC(3) formula + psych ICC3/ICC3k",
    NA_character_
  ),
  support_note = c(
    paste(
      "irr labels its one-way type argument as consistency, but its ICC(1)",
      "formula is PAIR's one-way absolute-agreement estimand."
    ),
    "Direct irr two-way agreement mapping for a random-rater universe.",
    "Direct irr two-way consistency formula under a random-rater target.",
    "Formula-equivalent irr two-way consistency mapping for fixed named raters.",
    paste(
      "irr does not encode a fixed-rater absolute-agreement model and CI target;",
      "v0.1 does not claim support."
    )
  )
)

pair_icc_support_matrix <- function() {
  .pair_icc_backend_support
}

pair_icc_backend_contract <- function(icc) {
  if (!inherits(icc, "pair_icc_spec")) {
    pair_contract_error("ICC backend dispatch requires a validated pair_icc specification.", "icc")
  }
  index <- which(
    .pair_icc_backend_support$model == icc$model &
      .pair_icc_backend_support$definition == icc$definition &
      .pair_icc_backend_support$target == icc$target
  )
  if (length(index) != 1L) {
    pair_contract_error("The ICC specification is outside the frozen support matrix.", "icc")
  }
  support <- .pair_icc_backend_support[index, , drop = FALSE]
  if (!support$supported[[1L]]) {
    pair_contract_error(
      "This ICC is well-defined but has no semantically faithful v0.1 irr mapping.",
      "icc"
    )
  }

  expected_name <- if (icc$model == "one_way_random") {
    if (icc$unit == "single") "^ICC\\(1\\)$" else "^ICC\\([0-9]+\\)$"
  } else {
    label <- if (icc$definition == "absolute_agreement") "A" else "C"
    if (icc$unit == "single") {
      paste0("^ICC\\(", label, ",1\\)$")
    } else {
      paste0("^ICC\\(", label, ",[0-9]+\\)$")
    }
  }

  list(
    backend_id = "irr_icc",
    method_id = paste(
      "pair", icc$model, icc$definition, icc$unit, icc$target,
      "irr_0_85_v1", sep = "_"
    ),
    package = "irr",
    minimum_tested_version = "0.85",
    tested_version = "0.85",
    tested_on = "2026-08-08",
    function_name = "icc",
    parameters = list(
      model = support$backend_model[[1L]],
      type = support$backend_type[[1L]],
      unit = icc$unit
    ),
    expected_icc_name = expected_name,
    point_estimate = support$reference_form[[1L]],
    ci_semantics = paste(
      "M2 design-aware cluster bootstrap of the irr point estimator;",
      "irr analytic F interval is validation/reference only until separately registered."
    ),
    golden_reference = support$golden_reference[[1L]],
    terminology_translation = support$support_note[[1L]],
    registry_version = pair_contract_version("backend_registry")
  )
}

pair_ac_backend_contract <- function(metric, scale) {
  pair_assert_scalar_character(metric, "metric")
  if (!inherits(scale, "pair_scale_spec")) {
    pair_contract_error("AC adapter dispatch requires a validated score scale.", "scale")
  }
  supported <- c(
    gwet_ac1 = "unweighted",
    gwet_ac2_linear = "linear",
    gwet_ac2_quadratic = "quadratic"
  )
  if (!metric %in% names(supported)) {
    pair_contract_error("Unknown Gwet AC adapter metric.", "metric")
  }
  expected_scale <- if (metric == "gwet_ac1") "binary" else "ordinal"
  if (scale$type != expected_scale) {
    pair_abort(
      "scale_metric_mismatch",
      "The requested Gwet AC metric is incompatible with the score scale.",
      field = "metric",
      metric = metric,
      scale_type = scale$type
    )
  }
  category_indices <- seq_along(scale$categories)
  list(
    backend_id = "irrcac_gwet_ac",
    method_id = paste0("pair_", metric, "_irrcac_1_4_v1"),
    package = "irrCAC",
    minimum_tested_version = "1.4",
    tested_version = "1.4",
    tested_on = "2026-08-08",
    function_name = "gwet.ac1.raw",
    parameters = list(
      weights = unname(supported[[metric]]),
      categ.labels = category_indices
    ),
    category_mapping = stats::setNames(category_indices, scale$categories),
    expected_coefficient_name = if (metric == "gwet_ac1") "AC1" else "AC2",
    expected_weight_name = unname(supported[[metric]]),
    category_contract = paste(
      "Ratings and the complete canonical category set are encoded as ordered",
      "indices; unobserved categories remain in categ.labels and original labels",
      "remain in PAIR provenance."
    ),
    registry_version = pair_contract_version("backend_registry")
  )
}

pair_require_backend <- function(contract) {
  if (!is.list(contract) || !pair_is_scalar_character(contract$package) ||
      !pair_is_scalar_character(contract$minimum_tested_version)) {
    pair_contract_error("Backend availability checks require a registered backend contract.", "backend")
  }
  package <- contract$package
  minimum <- contract$minimum_tested_version
  if (!requireNamespace(package, quietly = TRUE)) {
    pair_abort(
      "backend_not_available",
      "The explicitly requested metric requires Suggested package {.pkg {package}}.",
      backend_id = contract$backend_id,
      package = package,
      minimum_version = minimum
    )
  }
  installed <- as.character(utils::packageVersion(package))
  if (utils::compareVersion(installed, minimum) < 0L) {
    pair_abort(
      "backend_not_available",
      "The explicitly requested backend does not meet its locked minimum version.",
      backend_id = contract$backend_id,
      package = package,
      installed_version = installed,
      minimum_version = minimum
    )
  }
  invisible(contract)
}
