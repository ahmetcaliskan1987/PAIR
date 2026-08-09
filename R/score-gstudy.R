# Experimental v0.1 G-study implementation.  The template, component, and
# backend contracts live in gstudy-contracts.R; this file deliberately does
# not add a formula parser or a D-study pathway.

pair_gstudy_scale_eligible <- function(scale) {
  identical(scale$type, "continuous") ||
    (identical(scale$type, "ordinal") && isTRUE(scale$equal_spacing))
}

pair_gstudy_resolve_template <- function(template, random_facets) {
  template <- pair_match_arg(template, c("auto", "one_facet", "two_facet", "person_item_condition"), "template")
  if (template == "auto") {
    if (setequal(random_facets, c("item_id", "condition_id"))) return("person_item_condition")
    if (length(random_facets) == 2L) return("two_facet")
    if (length(random_facets) == 1L) return("one_facet")
  }
  template
}

pair_gstudy_selected_ratings <- function(design, target) {
  selector <- pair_resolve_selector_for_plan(target, design, "target")
  if (length(selector$scoring_config_id) != 1L) {
    pair_abort("analysis_contract_violation",
      "Experimental G-study requires exactly one target scoring configuration.",
      field = "target", reason_code = "gstudy_target_not_single_config")
  }
  ratings <- design$pair_data$ratings
  ratings <- ratings[ratings$scoring_config_id == selector$scoring_config_id[[1L]] &
    ratings$rating_status == "scored", c("rating_id", "response_id", "score"), drop = FALSE]
  list(ratings = tibble::as_tibble(ratings), target = selector)
}

pair_gstudy_generic_observations <- function(design, target, template, random_facets) {
  selected <- pair_gstudy_selected_ratings(design, target)
  frame <- pair_design_unit_frame(design)
  response_index <- match(selected$ratings$response_id, frame$response_id)
  fields <- c("person_id", random_facets)
  absent <- setdiff(fields, names(frame))
  if (length(absent)) {
    pair_abort("analysis_contract_violation",
      "A declared G-study random facet is absent from canonical observed data.",
      field = "random_facets", facet = absent, reason_code = "random_facet_column_missing")
  }
  observations <- tibble::as_tibble(frame[response_index, fields, drop = FALSE])
  observations$score <- as.double(selected$ratings$score)
  observations$rating_id <- selected$ratings$rating_id
  divisors <- pair_gstudy_current_design_divisors(
    template, observations, object = "person_id", random_facets = random_facets
  )
  list(observations = observations, divisors = divisors, target = selected$target,
    condition_source = NA_character_, scoring_conditions = NULL,
    proxy_derivation_permitted = FALSE)
}

pair_gstudy_observations <- function(design, target, template, random_facets) {
  if (template == "person_item_condition") {
    return(pair_gstudy_template_c_observations(design, target))
  }
  pair_validate_gstudy_facet_declarations(design, random_facets)
  pair_gstudy_generic_observations(design, target, template, random_facets)
}

pair_gstudy_internal_data <- function(observations, template, random_facets) {
  out <- tibble::tibble(score = as.double(observations$score))
  out$.pair_g_person <- factor(observations$person_id)
  out$.pair_g_a <- factor(observations[[random_facets[[1L]]]])
  if (template != "one_facet") out$.pair_g_b <- factor(observations[[random_facets[[2L]]]])
  out
}

pair_gstudy_formula <- function(template) {
  switch(template,
    one_facet = stats::as.formula("score ~ 1 + (1 | .pair_g_person) + (1 | .pair_g_a)"),
    two_facet = stats::as.formula(paste(
      "score ~ 1 + (1 | .pair_g_person) + (1 | .pair_g_a) + (1 | .pair_g_b) +",
      "(1 | .pair_g_person:.pair_g_a) + (1 | .pair_g_person:.pair_g_b) + (1 | .pair_g_a:.pair_g_b)"
    )),
    person_item_condition = stats::as.formula(paste(
      "score ~ 1 + (1 | .pair_g_person) + (1 | .pair_g_a) + (1 | .pair_g_b) +",
      "(1 | .pair_g_person:.pair_g_a) + (1 | .pair_g_person:.pair_g_b) + (1 | .pair_g_a:.pair_g_b)"
    ))
  )
}

pair_gstudy_component_ids <- function(template) {
  pair_gstudy_component_registry()$component_id[
    pair_gstudy_component_registry()$template_id == template
  ]
}

pair_gstudy_group_component <- function(template) {
  if (template == "one_facet") {
    return(c(.pair_g_person = "sigma2_P", .pair_g_a = "sigma2_F"))
  }
  c(
    .pair_g_person = "sigma2_P", .pair_g_a = if (template == "person_item_condition") "sigma2_I" else "sigma2_A",
    .pair_g_b = if (template == "person_item_condition") "sigma2_C" else "sigma2_B",
    ".pair_g_person:.pair_g_a" = if (template == "person_item_condition") "sigma2_PI" else "sigma2_PA",
    ".pair_g_person:.pair_g_b" = if (template == "person_item_condition") "sigma2_PC" else "sigma2_PB",
    ".pair_g_a:.pair_g_b" = if (template == "person_item_condition") "sigma2_IC" else "sigma2_AB"
  )
}

pair_gstudy_extract_components <- function(fit, template) {
  values <- stats::setNames(rep(NA_real_, length(pair_gstudy_component_ids(template))), pair_gstudy_component_ids(template))
  vc <- as.data.frame(lme4::VarCorr(fit))
  mapping <- pair_gstudy_group_component(template)
  for (group in names(mapping)) {
    row <- vc[vc$grp == group, , drop = FALSE]
    if (nrow(row) == 1L) values[[mapping[[group]]]] <- as.double(row$vcov[[1L]])
  }
  residual_id <- utils::tail(pair_gstudy_component_ids(template), 1L)
  residual <- vc[vc$grp == "Residual", , drop = FALSE]
  if (nrow(residual) == 1L) values[[residual_id]] <- as.double(residual$vcov[[1L]])
  values
}

pair_gstudy_errors <- function(template, components, divisors) {
  get <- function(name) components[[name]]
  switch(template,
    one_facet = list(relative = get("sigma2_PF_e") / divisors[["n_f"]],
      absolute = (get("sigma2_F") + get("sigma2_PF_e")) / divisors[["n_f"]]),
    two_facet = list(
      relative = get("sigma2_PA") / divisors[["n_a"]] + get("sigma2_PB") / divisors[["n_b"]] +
        get("sigma2_PAB_e") / (divisors[["n_a"]] * divisors[["n_b"]]),
      absolute = get("sigma2_A") / divisors[["n_a"]] + get("sigma2_B") / divisors[["n_b"]] +
        get("sigma2_AB") / (divisors[["n_a"]] * divisors[["n_b"]]) +
        get("sigma2_PA") / divisors[["n_a"]] + get("sigma2_PB") / divisors[["n_b"]] +
        get("sigma2_PAB_e") / (divisors[["n_a"]] * divisors[["n_b"]])
    ),
    person_item_condition = list(
      relative = get("sigma2_PI") / divisors[["n_i"]] + get("sigma2_PC") / divisors[["n_c"]] +
        get("sigma2_PIC_e") / (divisors[["n_i"]] * divisors[["n_c"]]),
      absolute = get("sigma2_I") / divisors[["n_i"]] + get("sigma2_C") / divisors[["n_c"]] +
        get("sigma2_IC") / (divisors[["n_i"]] * divisors[["n_c"]]) +
        get("sigma2_PI") / divisors[["n_i"]] + get("sigma2_PC") / divisors[["n_c"]] +
        get("sigma2_PIC_e") / (divisors[["n_i"]] * divisors[["n_c"]])
    )
  )
}

pair_gstudy_fit <- function(data, template, divisors, control) {
  fit <- tryCatch(
    suppressMessages(suppressWarnings(lme4::lmer(pair_gstudy_formula(template), data = data, REML = TRUE,
      control = pair_gstudy_lmer_control(control)))),
    error = function(e) e
  )
  if (inherits(fit, "error")) return(list(ok = FALSE, failure = "non_convergence", message = conditionMessage(fit)))
  messages <- fit@optinfo$conv$lme4$messages
  convergence_messages <- messages[!grepl("boundary \\(singular\\)", messages, fixed = FALSE)]
  if (length(convergence_messages)) return(list(ok = FALSE, failure = "non_convergence", message = paste(convergence_messages, collapse = "; ")))
  components <- pair_gstudy_extract_components(fit, template)
  if (any(!is.finite(components))) return(list(ok = FALSE, failure = "non_convergence", message = "non-finite variance component"))
  errors <- pair_gstudy_errors(template, components, divisors)
  relative <- pair_gstudy_denominator_status(components[["sigma2_P"]], errors$relative)
  absolute <- pair_gstudy_denominator_status(components[["sigma2_P"]], errors$absolute)
  coefficients <- c(
    relative_g = if (relative$status == "complete") components[["sigma2_P"]] / relative$denominator else NA_real_,
    absolute_phi = if (absolute$status == "complete") components[["sigma2_P"]] / absolute$denominator else NA_real_
  )
  failures <- character()
  if (relative$status != "complete") failures[["relative_g"]] <- if (relative$reason_code == "zero_denominator") "zero_denominator" else "non_convergence"
  if (absolute$status != "complete") failures[["absolute_phi"]] <- if (absolute$reason_code == "zero_denominator") "zero_denominator" else "non_convergence"
  list(ok = TRUE, fit = fit, components = components, errors = errors, coefficients = coefficients,
    failures = failures, singular = isTRUE(lme4::isSingular(fit, tol = control$singular_tol)),
    convergence = list(messages = messages, optimizer = fit@optinfo$optimizer))
}

pair_gstudy_estimator <- function(template, divisors, control, component_ids) {
  function(data, draw_id) {
    fitted <- pair_gstudy_fit(data, template, divisors, control)
    ids <- c(component_ids, "relative_g", "absolute_phi")
    if (!isTRUE(fitted$ok)) return(pair_estimator_output(stats::setNames(rep(NA_real_, length(ids)), ids),
      stats::setNames(rep("non_convergence", length(ids)), ids)))
    pair_estimator_output(c(fitted$components, fitted$coefficients), fitted$failures)
  }
}

pair_run_gstudy_parametric_bootstrap <- function(data, design, plan, template, divisors, control, component_ids) {
  estimator <- pair_gstudy_estimator(template, divisors, control, component_ids)
  point_fit <- pair_gstudy_fit(data, template, divisors, control)
  point <- estimator(data, 0L)
  if (plan$inference$method == "none") {
    bootstrap <- pair_run_cluster_bootstrap(data, design, utils::modifyList(plan, list(inference = utils::modifyList(plan$inference, list(method = "none")))), estimator)
    return(list(bootstrap = bootstrap, point_fit = point_fit))
  }
  if (!identical(plan$inference$status, "complete") || !isTRUE(point_fit$ok)) {
    reason <- if (!isTRUE(point_fit$ok)) "nonidentifiable_variance_component" else plan$inference$reason_code
    return(list(bootstrap = pair_inference_without_draws(point, plan$inference, reason), point_fit = point_fit))
  }
  seed <- pair_seed_for_plan(design, plan)
  ids <- names(point$estimates); reps <- plan$inference$request$reps
  execution <- pair_with_local_rng(seed, function() {
    draws <- matrix(NA_real_, reps, length(ids), dimnames = list(as.character(seq_len(reps)), ids)); failures <- list()
    for (draw_id in seq_len(reps)) {
      sim <- tryCatch(as.double(stats::simulate(point_fit$fit, nsim = 1L)[[1L]]), error = function(e) NULL)
      if (is.null(sim)) {
        output <- pair_estimator_output(stats::setNames(rep(NA_real_, length(ids)), ids), stats::setNames(rep("non_convergence", length(ids)), ids))
      } else {
        draw_data <- data; draw_data$score <- sim; output <- estimator(draw_data, draw_id)
      }
      draws[draw_id, ] <- output$estimates[ids]
      if (length(output$failures)) failures[[draw_id]] <- tibble::tibble(draw_id = as.integer(draw_id), estimand_id = names(output$failures), reason_code = unname(output$failures))
    }
    list(draws = draws, failures = if (length(failures)) vctrs::vec_rbind(!!!failures) else tibble::tibble(draw_id = integer(), estimand_id = character(), reason_code = character()))
  })
  n_persons <- length(unique(data$.pair_g_person))
  summary <- pair_bootstrap_summary(execution$draws, point, plan$inference, n_persons)
  list(bootstrap = list(point = point, draws = execution$draws, summary = summary, failures = execution$failures,
    issues = pair_bootstrap_issue(execution$failures, reps),
    provenance = list(seed = seed, rngkind = c("Mersenne-Twister", "Inversion", "Rejection"), requested_reps = reps,
      valid_reps = as.integer(sum(stats::complete.cases(execution$draws))), failed_reps = as.integer(sum(!stats::complete.cases(execution$draws))),
      per_estimand = summary[, c("estimand_id", "requested_reps", "valid_reps", "failed_reps", "failure_rate")],
      resample_contract_version = pair_contract_version("resample_contract"), rng_contract_version = pair_contract_version("rng_contract")),
    draw_source_id = paste0("draws_", pair_fingerprint_object("PAIR-gstudy-parametric-draws", list(design_id = design$design_id, plan_id = plan$plan_id, seed = seed, reps = reps))),
    manifests = NULL), point_fit = point_fit)
}

pair_gstudy_estimate_table <- function(plan, bootstrap, n_units, scale) {
  out <- pair_result_estimate_table(plan, bootstrap, list(n_units = n_units, n_pairs = n_units), scale)
  out$cluster_definition <- "person_id (G-study object); Gaussian template parametric bootstrap"
  out$n_clusters <- as.integer(n_units)
  out
}

#' Estimate experimental current-design G-study coefficients
#'
#' This experimental function implements only the three frozen complete,
#' all-random observed-score templates. It does not conduct a D-study, search
#' an optimal design, or make an overall reliability verdict.
#'
#' @param design A validated [audit_design()] result.
#' @param target One explicit target scoring configuration or selector.
#' @param object The object of measurement; only `"person_id"` is supported.
#' @param random_facets One or two predeclared random context facets.
#' @param fixed_facets Must be `NULL` in v0.1.
#' @param replicate Must be `NULL` in v0.1.
#' @param template Frozen template selector.
#' @param decision Which frozen G-study coefficient(s) to return.
#' @param composite Must be `NULL` for the current observed design.
#' @param inference A [pair_inference()] specification.
#' @param control Optional [pair_g_control()] backend control.
#'
#' @return A `pair_gstudy` / `pair_result` object.
#' @examples
#' # This experimental function requires an eligible complete, all-random design
#' # and the Suggested package lme4. See ?score_gstudy for its frozen limits.
#' vignette("interpreting-an-audit", package = "PAIR")
#' @export
score_gstudy <- function(
  design,
  target,
  object,
  random_facets,
  fixed_facets = NULL,
  replicate = NULL,
  template = c("auto", "one_facet", "two_facet", "person_item_condition"),
  decision = c("relative", "absolute", "both"),
  composite = NULL,
  inference = pair_inference(method = "auto"),
  control = NULL
) {
  pair_assert_evidence_design(design, "generalizability")
  if (!pair_gstudy_scale_eligible(design$scale)) pair_abort("scale_metric_mismatch",
    "Experimental G-study requires continuous scores or ordinal equal-spacing = TRUE.", field = "scale")
  decision <- pair_match_arg(decision, c("relative", "absolute", "both"), "decision")
  template <- pair_gstudy_resolve_template(template, random_facets)
  contract <- pair_validate_gstudy_template_design(template, object, random_facets, fixed_facets, replicate)
  composite_contract <- pair_validate_gstudy_composite(composite)
  control <- pair_normalize_gstudy_control(control)
  observed <- pair_gstudy_observations(design, target, template, contract$random_facets)
  observed$observations$score <- pair_score_numeric(observed$observations$score, design$scale)
  divisors <- observed$divisors$divisors
  data <- pair_gstudy_internal_data(observed$observations, template, contract$random_facets)
  component_ids <- pair_gstudy_component_ids(template)
  requested <- switch(decision, relative = "relative_g", absolute = "absolute_phi", both = c("relative_g", "absolute_phi"))
  # Keep the optional-backend boundary ahead of result-plan construction so a
  # no-Suggests installation receives the documented typed condition.
  pair_gstudy_lmer_control(control)
  registry <- pair_gstudy_method_registry(); method <- registry[registry$template_id == template, , drop = FALSE]
  methods <- pair_method_record(method$method_id[[1L]],
    metric_definition = "REML variance components and frozen current-design G-study coefficients",
    estimator_or_model = method$model_notation[[1L]], missing_data_rule = "complete fully crossed scored cells only; no imputation",
    ci_method = "percentile_parametric_bootstrap", backend_id = "lme4_gstudy_reml",
    backend_version = as.character(utils::packageVersion("lme4")),
    backend_parameters = pair_gstudy_backend_contract(control),
    inference_validation_id = "m5-gstudy-parametric-bootstrap-v1", auto_inference_enabled = TRUE)
  estimands <- vctrs::vec_rbind(
    tibble::tibble(estimand_id = component_ids, metric = "variance_component", method_id = method$method_id[[1L]], primary = FALSE, required = FALSE, stratum = NA_character_),
    tibble::tibble(estimand_id = requested, metric = requested, method_id = method$method_id[[1L]], primary = TRUE, required = TRUE, stratum = NA_character_)
  )
  scope <- paste0("complete fully crossed ", template, "; object=person_id; facets=", paste(contract$random_facets, collapse = ","), "; current observed design")
  plan <- pair_build_analysis_plan(design, question = "How much observed-score variance belongs to persons and declared all-random measurement facets in the current design?",
    module = "generalizability", target = target, scope = scope, unit = "person", estimands = estimands, methods = methods,
    aggregation = pair_aggregation(unit = "person", method = "none"), inference = inference,
    conditions = c(template, contract$random_facets))
  ran <- pair_run_gstudy_parametric_bootstrap(data, design, plan, template, divisors, control, component_ids)
  n_persons <- as.integer(length(unique(observed$observations$person_id)))
  estimates <- pair_gstudy_estimate_table(plan, ran$bootstrap, n_persons, design$scale)
  # The selected decision limits the output without silently changing the fitted model.
  estimates <- estimates[estimates$estimand_id %in% c(component_ids, requested), , drop = FALSE]
  singular_issue <- if (isTRUE(ran$point_fit$singular)) pair_issue("gstudy_singular", "estimation", module = "generalizability",
    message = "The registered G-study fit is singular; boundary components are retained without a reliability verdict.") else pair_issue_table()
  diagnostics <- list(
    assumptions = pair_assumption_table(list(
      c("complete_fully_crossed_design", "met", "Validated observed cell map.", "No sparse/nested design was fitted.", NA_character_),
      c("all_random_facet_universe", "met", "Every selected facet is predeclared random.", "Inference is limited to the declared facet universe.", NA_character_),
      c("gaussian_observed_score", "not_checkable", "Not established by score data alone.", "Parametric-bootstrap interpretation is conditional on the Gaussian REML template.", NA_character_)
    )),
    variance_components = tibble::tibble(component_id = component_ids, estimate = as.double(ran$bootstrap$point$estimates[component_ids]), template_id = template),
    gstudy_fit = list(singular = isTRUE(ran$point_fit$singular), convergence = ran$point_fit$convergence,
      formula = paste(deparse(pair_gstudy_formula(template)), collapse = " "), method_id = method$method_id[[1L]], divisors = divisors)
  )
  missingness <- pair_missingness_for_plan(plan, nrow(observed$observations), nrow(observed$observations), 0L)
  acceptance_result <- pair_evaluate_acceptance(design$context$acceptance_criteria, plan, estimates, missingness, ran$bootstrap)
  all_issues <- pair_bind_issues(design$issues, ran$bootstrap$issues, singular_issue,
    pair_estimability_issues(estimates, "generalizability"), acceptance_result$issues)
  result <- pair_new_result(design, plan, estimates, diagnostics, missingness, acceptance_result$evaluation,
    all_issues, list(supported = "Experimental current-design variance decomposition and relative/absolute G-study coefficients for the declared all-random template.",
      unsupported = c("D-study", "optimal design", "overall reliability or quality verdict", "generalized binary/ordinal G-study", "unseen named-model generalization"),
      interpretation_limits = "Experimental result is conditional on the complete observed design, declared random universes, Gaussian REML template, and current observed facet counts."),
    ran$bootstrap, call = match.call(), analysis_class = "pair_gstudy")
  result$provenance$gstudy <- c(pair_gstudy_result_provenance_contract(control), list(
    template_id = template, method_id = method$method_id[[1L]], model_notation = method$model_notation[[1L]],
    lme4_formula = method$lme4_formula[[1L]], facet_roles = stats::setNames(rep("random", length(contract$random_facets)), contract$random_facets),
    component_mapping = pair_gstudy_component_registry()[pair_gstudy_component_registry()$template_id == template, , drop = FALSE],
    divisors = divisors, composite = composite_contract, condition_source = observed$condition_source,
    aggregation = "pre-aggregated canonical scores only; no silent averaging", interpretation_limits = result$evidence_claim$interpretation_limits
  ))
  pair_signal_issues(all_issues, strict = FALSE)
  result
}
