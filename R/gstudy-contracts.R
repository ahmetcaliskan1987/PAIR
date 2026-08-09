# Frozen experimental G-study contracts used by the M5 implementation. Model
# fitting, extraction, and bootstrap execution live in score-gstudy.R.

.pair_gstudy_optimizer_whitelist <- "nloptwrap"

pair_gstudy_control_error <- function(message, field) {
  pair_abort(
    "gstudy_control_unsupported",
    message,
    field = field,
    supported_optimizers = .pair_gstudy_optimizer_whitelist
  )
}

#' Define the experimental G-study backend control
#'
#' `pair_g_control()` is the closed v0.1 control contract for the optional
#' `lme4` G-study backend. The only supported optimizer is `"nloptwrap"` with
#' the locked `NLOPT_LN_BOBYQA` algorithm. PAIR does not retry another
#' optimizer and does not pass arbitrary backend controls through this object.
#'
#' @param optimizer Must be `"nloptwrap"`.
#' @param maxeval Positive integer optimizer evaluation limit.
#' @param xtol_abs,ftol_abs Positive absolute optimizer tolerances.
#' @param singular_tol Positive singularity tolerance no greater than one.
#'
#' @return A validated `pair_g_control` object. This constructor does not fit a
#'   model and does not require `lme4` to be installed.
#' @examples
#' pair_g_control()
#' @export
pair_g_control <- function(
  optimizer = "nloptwrap",
  maxeval = 100000L,
  xtol_abs = 1e-8,
  ftol_abs = 1e-8,
  singular_tol = 1e-4
) {
  if (!pair_is_scalar_character(optimizer) ||
      !identical(optimizer, .pair_gstudy_optimizer_whitelist)) {
    pair_gstudy_control_error(
      "The v0.1 experimental G-study optimizer must be {.val nloptwrap}.",
      "optimizer"
    )
  }
  valid_maxeval <- is.numeric(maxeval) && length(maxeval) == 1L &&
    !is.na(maxeval) && is.finite(maxeval) && maxeval == floor(maxeval) &&
    maxeval >= 1 && maxeval <= .Machine$integer.max
  if (!valid_maxeval) {
    pair_gstudy_control_error(
      "{.arg maxeval} must be one positive integer within the R integer range.",
      "maxeval"
    )
  }
  for (field in c("xtol_abs", "ftol_abs")) {
    value <- get(field)
    if (!is.numeric(value) || length(value) != 1L || is.na(value) ||
        !is.finite(value) || value <= 0) {
      pair_gstudy_control_error(
        "G-study optimizer tolerances must be finite positive numbers.",
        field
      )
    }
  }
  if (!is.numeric(singular_tol) || length(singular_tol) != 1L ||
      is.na(singular_tol) || !is.finite(singular_tol) ||
      singular_tol <= 0 || singular_tol > 1) {
    pair_gstudy_control_error(
      "{.arg singular_tol} must be a finite number in `(0, 1]`.",
      "singular_tol"
    )
  }

  structure(
    list(
      schema_version = pair_contract_version("gstudy_control_contract"),
      optimizer = optimizer,
      maxeval = as.integer(maxeval),
      xtol_abs = as.double(xtol_abs),
      ftol_abs = as.double(ftol_abs),
      singular_tol = as.double(singular_tol),
      reml = TRUE,
      optimizer_fallback = FALSE,
      arbitrary_control_passthrough = FALSE,
      singularity_method = "lme4::isSingular"
    ),
    class = c("pair_g_control", "pair_spec")
  )
}

pair_gstudy_control_mapping <- function(control) {
  if (!inherits(control, "pair_g_control")) {
    pair_gstudy_control_error(
      "G-study backend control must be created by {.fn pair_g_control}.",
      "control"
    )
  }
  list(
    optimizer = "nloptwrap",
    calc.derivs = TRUE,
    optCtrl = list(
      algorithm = "NLOPT_LN_BOBYQA",
      maxeval = control$maxeval,
      xtol_abs = control$xtol_abs,
      ftol_abs = control$ftol_abs
    )
  )
}

pair_normalize_gstudy_control <- function(control) {
  if (is.null(control)) return(pair_g_control())
  if (!inherits(control, "pair_g_control")) {
    pair_gstudy_control_error(
      "{.arg control} must be `NULL` or created by {.fn pair_g_control}.",
      "control"
    )
  }
  control
}

pair_gstudy_backend_registry <- function() {
  tibble::tibble(
    backend_id = "lme4_gstudy_reml",
    package = "lme4",
    function_name = "lmer",
    reml = TRUE,
    optimizer = "nloptwrap",
    algorithm = "NLOPT_LN_BOBYQA",
    calc_derivs = TRUE,
    fallback_permitted = FALSE,
    arbitrary_control_passthrough = FALSE,
    singularity_function = "lme4::isSingular",
    package_version_provenance = "runtime packageVersion('lme4')",
    registry_version = pair_contract_version("backend_registry")
  )
}

pair_gstudy_backend_contract <- function(control = NULL) {
  control <- pair_normalize_gstudy_control(control)
  mapping <- pair_gstudy_control_mapping(control)
  row <- pair_gstudy_backend_registry()
  list(
    backend_id = row$backend_id[[1L]],
    package = row$package[[1L]],
    function_name = row$function_name[[1L]],
    reml = TRUE,
    control = control,
    lmer_control_arguments = mapping,
    optimizer_fallback = FALSE,
    singularity = list(
      function_name = "isSingular",
      tolerance = control$singular_tol
    ),
    registry_version = row$registry_version[[1L]]
  )
}

pair_gstudy_backend_available <- function() {
  requireNamespace("lme4", quietly = TRUE)
}

pair_gstudy_lmer_control <- function(control = NULL) {
  contract <- pair_gstudy_backend_contract(control)
  if (!pair_gstudy_backend_available()) {
    pair_abort(
      "backend_not_available",
      "Experimental G-study fitting requires Suggested package {.pkg lme4}.",
      backend_id = contract$backend_id,
      package = "lme4"
    )
  }
  do.call(lme4::lmerControl, contract$lmer_control_arguments)
}

pair_validate_gstudy_composite <- function(composite) {
  if (!is.null(composite)) {
    pair_abort(
      "gstudy_composite_unsupported",
      "v0.1 G-study supports only {.code composite = NULL} current-design coefficients.",
      field = "composite"
    )
  }
  list(
    composite = NULL,
    estimand = "current_observed_design_equal_weighted_mean",
    facet_counts = "eligible unique observed facet levels",
    user_weights_permitted = FALSE,
    alternative_counts_permitted = FALSE,
    optimization_permitted = FALSE
  )
}

pair_validate_gstudy_fixed_facets <- function(template, fixed_facets) {
  pair_assert_choice(
    template,
    c("one_facet", "two_facet", "person_item_condition"),
    "template"
  )
  if (!is.null(fixed_facets)) {
    pair_abort(
      "gstudy_fixed_facet_unsupported",
      "v0.1 G-study templates permit only all-random measurement facets; analyze named fixed levels separately.",
      field = "fixed_facets",
      template = template
    )
  }
  invisible(fixed_facets)
}

pair_validate_gstudy_template_design <- function(
  template,
  object,
  random_facets,
  fixed_facets = NULL,
  replicate = NULL
) {
  pair_assert_choice(
    template,
    c("one_facet", "two_facet", "person_item_condition"),
    "template"
  )
  if (!pair_is_scalar_character(object) || !identical(object, "person_id")) {
    pair_abort(
      "analysis_contract_violation",
      "v0.1 experimental G-study fixes the object of measurement as {.val person_id}.",
      field = "object",
      template = template,
      reason_code = "object_not_person"
    )
  }
  expected_n_facets <- switch(
    template,
    one_facet = 1L,
    two_facet = 2L,
    person_item_condition = 2L
  )
  valid_facets <- is.character(random_facets) &&
    length(random_facets) == expected_n_facets && !anyNA(random_facets) &&
    all(nzchar(random_facets)) && !anyDuplicated(random_facets) &&
    !"person_id" %in% random_facets
  if (!valid_facets) {
    pair_abort(
      "analysis_contract_violation",
      "The selected G-study template requires exactly {.val {expected_n_facets}} unique all-random measurement facets.",
      field = "random_facets",
      template = template,
      reason_code = "random_facet_template_mismatch",
      expected_n_facets = expected_n_facets
    )
  }
  if (template == "person_item_condition") {
    if (!setequal(random_facets, c("item_id", "condition_id"))) {
      pair_abort(
        "analysis_contract_violation",
        "Template `person_item_condition` requires the exact random facets `item_id` and scoring-protocol `condition_id`.",
        field = "random_facets",
        template = template,
        reason_code = "person_item_condition_facet_mismatch"
      )
    }
    random_facets <- c("item_id", "condition_id")
  }
  pair_validate_gstudy_fixed_facets(template, fixed_facets)
  pair_validate_gstudy_replicate(replicate)

  list(
    template_id = template,
    object = "person_id",
    random_facets = random_facets,
    all_random = TRUE,
    complete_crossing_required = TRUE,
    nested_facets_supported = FALSE,
    mixed_facet_roles_supported = FALSE,
    explicit_replicate_supported = FALSE,
    composite = pair_validate_gstudy_composite(NULL)
  )
}

pair_validate_gstudy_replicate <- function(replicate) {
  if (!is.null(replicate)) {
    pair_abort(
      "gstudy_replicate_unsupported",
      "v0.1 supported G-study templates do not accept an explicit replicate facet.",
      field = "replicate"
    )
  }
  invisible(replicate)
}

pair_validate_gstudy_observation_cells <- function(
  observations,
  object,
  random_facets,
  aggregation_provenance = NULL
) {
  if (!is.data.frame(observations)) {
    pair_contract_error("G-study observation validation requires a data frame.", "observations")
  }
  fields <- c(object, random_facets)
  if (!is.character(fields) || anyNA(fields) || any(!nzchar(fields)) ||
      anyDuplicated(fields) || !all(fields %in% names(observations))) {
    pair_contract_error("G-study cell fields must be unique observed columns.", "random_facets")
  }
  if (anyNA(observations[fields])) {
    pair_abort(
      "analysis_contract_violation",
      "G-study object and random-facet cell fields must be observed; incomplete crossing is unsupported in v0.1.",
      field = "observations",
      reason_code = "incomplete_crossing"
    )
  }
  duplicated_cell <- duplicated(observations[fields]) |
    duplicated(observations[fields], fromLast = TRUE)
  if (any(duplicated_cell)) {
    pair_abort(
      "gstudy_duplicate_run_unaggregated",
      "Multiple observations remain in a G-study object-by-facet cell; PAIR will not silently average or invent a replicate term.",
      field = "observations",
      n_affected = sum(duplicated_cell)
    )
  }
  if (!is.null(aggregation_provenance)) {
    pair_validate_metadata(aggregation_provenance, "aggregation_provenance")
  }
  list(
    n_cells = as.integer(nrow(observations)),
    cell_fields = fields,
    aggregation_provenance = aggregation_provenance
  )
}

pair_gstudy_current_design_divisors <- function(
  template,
  observations,
  object,
  random_facets,
  aggregation_provenance = NULL
) {
  contract <- pair_validate_gstudy_template_design(
    template = template,
    object = object,
    random_facets = random_facets
  )
  cells <- pair_validate_gstudy_observation_cells(
    observations = observations,
    object = contract$object,
    random_facets = contract$random_facets,
    aggregation_provenance = aggregation_provenance
  )
  field_counts <- vapply(
    cells$cell_fields,
    function(field) length(unique(observations[[field]])),
    integer(1L)
  )
  if (any(field_counts < 2L)) {
    pair_abort(
      "analysis_contract_violation",
      "v0.1 G-study requires at least two observed levels for the person object and each random facet.",
      field = "observations",
      template = template,
      reason_code = "insufficient_facet_levels",
      field_counts = field_counts
    )
  }
  expected_cells <- prod(field_counts)
  if (!identical(cells$n_cells, as.integer(expected_cells))) {
    pair_abort(
      "analysis_contract_violation",
      "v0.1 G-study templates require complete, fully crossed observed cells; sparse or nested designs are unsupported.",
      field = "observations",
      template = template,
      reason_code = "incomplete_or_nonfully_crossed_design",
      observed_cells = cells$n_cells,
      expected_cells = as.integer(expected_cells)
    )
  }
  divisor_ids <- switch(
    template,
    one_facet = "n_f",
    two_facet = c("n_a", "n_b"),
    person_item_condition = c("n_i", "n_c")
  )
  divisors <- stats::setNames(
    as.integer(field_counts[contract$random_facets]),
    divisor_ids
  )
  list(
    template_id = template,
    object = contract$object,
    random_facets = contract$random_facets,
    n_person = unname(as.integer(field_counts[[contract$object]])),
    divisors = divisors,
    n_cells = cells$n_cells,
    complete_fully_crossed = TRUE,
    aggregation_provenance = cells$aggregation_provenance
  )
}

pair_validate_gstudy_facet_declarations <- function(design, random_facets) {
  if (!inherits(design, "pair_design")) {
    pair_contract_error("G-study facet declarations require a validated pair_design.", "design")
  }
  facets <- design$context$facets
  declared <- vapply(facets, `[[`, character(1), "name")
  for (facet_name in random_facets) {
    matched <- which(declared == facet_name)
    valid <- length(matched) == 1L && identical(facets[[matched]]$role, "random")
    if (!valid) {
      pair_abort(
        "analysis_contract_violation",
        "Every experimental G-study random facet must be declared once as a random context facet.",
        field = "random_facets",
        facet = facet_name,
        reason_code = "random_facet_not_predeclared"
      )
    }
  }
  invisible(random_facets)
}

# The Template-C observation mapping is a data-contract helper only. It does
# not fit a model or calculate G/Phi coefficients.
pair_gstudy_template_c_observations <- function(design, target) {
  if (!inherits(design, "pair_design")) {
    pair_contract_error("Template-C observations require a validated pair_design.", "design")
  }
  contract <- pair_validate_gstudy_template_design(
    template = "person_item_condition",
    object = "person_id",
    random_facets = c("item_id", "condition_id")
  )
  pair_validate_gstudy_facet_declarations(design, contract$random_facets)
  selector <- pair_resolve_selector_for_plan(target, design, "target")
  target_ids <- selector$scoring_config_id
  if (length(target_ids) != 1L) {
    pair_abort(
      "analysis_contract_violation",
      "Template-C G-study requires exactly one target scoring configuration.",
      field = "target",
      reason_code = "template_c_target_not_single_config"
    )
  }
  mappings <- design$pair_data$rating_conditions
  dictionary <- design$pair_data$scoring_conditions
  if (is.null(mappings) || is.null(dictionary)) {
    pair_abort(
      "analysis_contract_violation",
      "Template-C G-study requires canonical scoring_conditions and rating_conditions tables; proxy condition derivation is unsupported.",
      field = "rating_conditions",
      reason_code = "template_c_condition_mapping_missing"
    )
  }
  ratings <- design$pair_data$ratings
  ratings <- ratings[
    ratings$scoring_config_id == target_ids[[1L]] &
      ratings$rating_status == "scored",
    c("rating_id", "response_id", "score"),
    drop = FALSE
  ]
  mapping_index <- match(ratings$rating_id, mappings$rating_id)
  if (anyNA(mapping_index)) {
    pair_abort(
      "analysis_contract_violation",
      "Every eligible Template-C rating must have exactly one canonical scoring-condition mapping.",
      field = "rating_conditions",
      reason_code = "template_c_condition_mapping_incomplete",
      n_missing = sum(is.na(mapping_index))
    )
  }
  response_index <- match(ratings$response_id, design$pair_data$responses$response_id)
  observations <- tibble::tibble(
    person_id = design$pair_data$responses$person_id[response_index],
    item_id = design$pair_data$responses$item_id[response_index],
    condition_id = mappings$condition_id[mapping_index],
    score = ratings$score,
    rating_id = ratings$rating_id
  )
  divisors <- pair_gstudy_current_design_divisors(
    template = "person_item_condition",
    observations = observations,
    object = "person_id",
    random_facets = c("item_id", "condition_id")
  )
  label_index <- match(unique(observations$condition_id), dictionary$condition_id)
  list(
    observations = observations,
    divisors = divisors,
    target = selector,
    scoring_conditions = dictionary[label_index, c("condition_id", "condition_label"), drop = FALSE],
    condition_source = "rating_conditions.condition_id",
    proxy_derivation_permitted = FALSE
  )
}

pair_gstudy_template_registry <- function() {
  tibble::tibble(
    template_id = c("one_facet", "two_facet", "person_item_condition"),
    contract_status = c("frozen", "frozen", "frozen"),
    object = c("person_id", "person_id", "person_id"),
    random_facet_count = c(1L, 2L, 2L),
    complete_crossing_required = c(TRUE, TRUE, TRUE),
    explicit_replicate_supported = c(FALSE, FALSE, FALSE),
    fixed_facets_supported = c(FALSE, FALSE, FALSE),
    all_random_required = c(TRUE, TRUE, TRUE),
    nested_facets_supported = c(FALSE, FALSE, FALSE),
    mixed_facet_roles_supported = c(FALSE, FALSE, FALSE),
    blocker = NA_character_,
    contract_version = pair_contract_version("gstudy_template_contract")
  )
}

pair_gstudy_contract_blockers <- function() {
  registry <- pair_gstudy_template_registry()
  registry[registry$contract_status != "frozen", , drop = FALSE]
}

pair_gstudy_method_registry <- function() {
  tibble::tibble(
    template_id = c("one_facet", "two_facet", "person_item_condition"),
    method_id = c(
      "pair_gstudy_one_facet_reml_v1",
      "pair_gstudy_two_facet_reml_v1",
      "pair_gstudy_person_item_condition_reml_v1"
    ),
    backend_id = "lme4_gstudy_reml",
    model_notation = c(
      "Y_pf = mu + P_p + F_f + PF_pf,e",
      "Y_pab = mu + P_p + A_a + B_b + PA_pa + PB_pb + AB_ab + PAB_pab,e",
      "Y_pic = mu + P_p + I_i + C_c + PI_pi + PC_pc + IC_ic + PIC_pic,e"
    ),
    lme4_formula = c(
      "score ~ 1 + (1|person_id) + (1|{facet})",
      paste0(
        "score ~ 1 + (1|person_id) + (1|{facet_a}) + (1|{facet_b}) + ",
        "(1|person_id:{facet_a}) + (1|person_id:{facet_b}) + ",
        "(1|{facet_a}:{facet_b})"
      ),
      paste0(
        "score ~ 1 + (1|person_id) + (1|item_id) + (1|condition_id) + ",
        "(1|person_id:item_id) + (1|person_id:condition_id) + ",
        "(1|item_id:condition_id)"
      )
    ),
    residual_mapping = c(
      "lme4 residual = sigma2_PF,e",
      "lme4 residual = sigma2_PAB,e",
      "lme4 residual = sigma2_PIC,e"
    ),
    reml = TRUE,
    complete_crossing_required = TRUE,
    current_design_only = TRUE,
    composite = c(
      "NULL: equal-weighted arithmetic mean over eligible unique observed facet levels",
      "NULL: equal-weighted arithmetic mean over eligible unique observed facet_A and facet_B levels",
      "NULL: equal-weighted arithmetic mean over eligible unique observed item and condition levels"
    ),
    facet_data_contract = c(
      "declared canonical random facet column",
      "declared canonical random facet columns",
      "item_id from responses plus condition_id only from rating_conditions"
    ),
    replicate_policy = "explicit replicate unsupported; duplicate cells must be pre-aggregated with provenance",
    fixed_facet_policy = "unsupported; all measurement facets must be random; analyze named levels separately",
    optimizer = "nloptwrap/NLOPT_LN_BOBYQA",
    negative_component_policy = "preserve and mark nonidentifiable; never truncate, drop, or reclassify",
    boundary_component_policy = "preserve zero and report singularity using registered tolerance",
    registry_version = pair_contract_version("method_registry")
  )
}

pair_gstudy_component_registry <- function() {
  tibble::tibble(
    template_id = c(
      rep("one_facet", 3L), rep("two_facet", 7L),
      rep("person_item_condition", 7L)
    ),
    component_id = c(
      "sigma2_P", "sigma2_F", "sigma2_PF_e",
      "sigma2_P", "sigma2_A", "sigma2_B", "sigma2_PA", "sigma2_PB", "sigma2_AB", "sigma2_PAB_e",
      "sigma2_P", "sigma2_I", "sigma2_C", "sigma2_PI", "sigma2_PC", "sigma2_IC", "sigma2_PIC_e"
    ),
    model_term = c(
      "person_id", "{facet}", "residual",
      "person_id", "{facet_a}", "{facet_b}", "person_id:{facet_a}", "person_id:{facet_b}", "{facet_a}:{facet_b}", "residual",
      "person_id", "item_id", "condition_id", "person_id:item_id", "person_id:condition_id", "item_id:condition_id", "residual"
    ),
    component_role = c(
      "object", "absolute_error", "relative_and_absolute_error",
      "object", "absolute_error", "absolute_error", "relative_and_absolute_error", "relative_and_absolute_error", "absolute_error", "relative_and_absolute_error",
      "object", "absolute_error", "absolute_error", "relative_and_absolute_error", "relative_and_absolute_error", "absolute_error", "relative_and_absolute_error"
    ),
    relative_divisor = c(
      NA, NA, "n_f",
      NA, NA, NA, "n_a", "n_b", NA, "n_a*n_b",
      NA, NA, NA, "n_i", "n_c", NA, "n_i*n_c"
    ),
    absolute_divisor = c(
      NA, "n_f", "n_f",
      NA, "n_a", "n_b", "n_a", "n_b", "n_a*n_b", "n_a*n_b",
      NA, "n_i", "n_c", "n_i", "n_c", "n_i*n_c", "n_i*n_c"
    ),
    contract_version = pair_contract_version("estimand_contract")
  )
}

pair_gstudy_estimand_registry <- function() {
  tibble::tibble(
    template_id = rep(
      c("one_facet", "two_facet", "person_item_condition"),
      each = 2L
    ),
    estimand_id = rep(c("relative_g", "absolute_phi"), 3L),
    decision_use = rep(c("relative", "absolute"), 3L),
    object_variance = "sigma2_P",
    error_variance = c(
      "sigma2_PF_e/n_f",
      "(sigma2_F + sigma2_PF_e)/n_f",
      "sigma2_PA/n_a + sigma2_PB/n_b + sigma2_PAB_e/(n_a*n_b)",
      paste0(
        "sigma2_A/n_a + sigma2_B/n_b + sigma2_AB/(n_a*n_b) + ",
        "sigma2_PA/n_a + sigma2_PB/n_b + sigma2_PAB_e/(n_a*n_b)"
      ),
      "sigma2_PI/n_i + sigma2_PC/n_c + sigma2_PIC_e/(n_i*n_c)",
      paste0(
        "sigma2_I/n_i + sigma2_C/n_c + sigma2_IC/(n_i*n_c) + ",
        "sigma2_PI/n_i + sigma2_PC/n_c + sigma2_PIC_e/(n_i*n_c)"
      )
    ),
    coefficient_formula = rep(
      c("sigma2_P/(sigma2_P+delta2)", "sigma2_P/(sigma2_P+Delta2)"),
      3L
    ),
    divisor_1 = c(
      rep("n_f = eligible unique observed facet count", 2L),
      rep("n_a = eligible unique observed facet_A count", 2L),
      rep("n_i = eligible unique observed item count", 2L)
    ),
    divisor_2 = c(
      rep(NA_character_, 2L),
      rep("n_b = eligible unique observed facet_B count", 2L),
      rep("n_c = eligible unique observed condition count", 2L)
    ),
    denominator_failure_status = "not_estimable",
    denominator_failure_reason_code = "zero_denominator",
    interpretation = rep(c(
      "Relative ordering in the declared current observed design; no reliability verdict.",
      "Absolute decisions in the declared current observed design; no reliability verdict."
    ), 3L),
    contract_version = pair_contract_version("estimand_contract")
  )
}

pair_gstudy_denominator_status <- function(object_variance, error_variance) {
  values <- c(object_variance, error_variance)
  denominator <- sum(values)
  if (length(values) != 2L || anyNA(values) || any(!is.finite(values)) ||
      any(values < 0) || !is.finite(denominator) || denominator <= 0) {
    return(list(
      status = "not_estimable",
      reason_code = if (any(values < 0, na.rm = TRUE)) {
        "nonidentifiable_variance_component"
      } else {
        "zero_denominator"
      },
      denominator = denominator
    ))
  }
  list(status = "complete", reason_code = NA_character_, denominator = denominator)
}

pair_gstudy_result_provenance_contract <- function(control = NULL) {
  control <- pair_normalize_gstudy_control(control)
  backend <- pair_gstudy_backend_contract(control)
  list(
    lifecycle = "experimental",
    template_contract_version = pair_contract_version("gstudy_template_contract"),
    method_registry_version = pair_contract_version("method_registry"),
    estimand_contract_version = pair_contract_version("estimand_contract"),
    backend_registry_version = pair_contract_version("backend_registry"),
    backend = list(
      backend_id = backend$backend_id,
      package = backend$package,
      package_version = "runtime packageVersion('lme4')",
      function_name = backend$function_name,
      reml = backend$reml,
      optimizer = control$optimizer,
      control = pair_gstudy_control_mapping(control),
      optimizer_fallback = FALSE,
      singularity = backend$singularity
    ),
    required_result_fields = c(
      "template_id", "method_id", "estimand_id", "model_notation", "lme4_formula", "facet_roles",
      "component_mapping", "divisors", "composite", "convergence",
      "singularity", "variance_components", "relative_error",
      "absolute_error", "interpretation_limits"
    ),
    template_registry = pair_gstudy_template_registry(),
    method_registry = pair_gstudy_method_registry(),
    component_registry = pair_gstudy_component_registry(),
    estimand_registry = pair_gstudy_estimand_registry()
  )
}
