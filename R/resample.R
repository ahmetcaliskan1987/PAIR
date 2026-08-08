.pair_draw_failure_codes <- c(
  "no_matched_pairs",
  "insufficient_units",
  "zero_variance",
  "zero_denominator",
  "empty_category",
  "singular_model",
  "non_convergence",
  "absent_stratum",
  "empty_stratum"
)

pair_failure_to_estimability <- function(code) {
  switch(
    code,
    no_matched_pairs = "no_matched_pairs",
    insufficient_units = "insufficient_units",
    zero_variance = "zero_variance",
    zero_denominator = "zero_denominator",
    empty_category = "single_observed_category",
    singular_model = "singular_model",
    non_convergence = "nonidentifiable_variance_component",
    absent_stratum = "empty_stratum",
    empty_stratum = "empty_stratum",
    pair_contract_error("Unknown estimator failure code.", "reason_code")
  )
}

pair_estimator_failure <- function(output, estimand_id) {
  if (estimand_id %in% names(output$failures)) output$failures[[estimand_id]] else NULL
}

pair_estimator_output <- function(estimates, failures = character()) {
  if (!is.numeric(estimates) || !length(estimates) || is.null(names(estimates)) ||
      any(!nzchar(names(estimates))) || anyDuplicated(names(estimates))) {
    pair_contract_error("Estimator output must be a uniquely named numeric vector.", "estimates")
  }
  if (is.null(failures)) failures <- character()
  if (!is.character(failures) || (length(failures) && is.null(names(failures))) ||
      any(!failures %in% .pair_draw_failure_codes) ||
      any(!names(failures) %in% names(estimates))) {
    pair_contract_error("Estimator failure metadata is invalid.", "failures")
  }
  failed <- names(failures)
  invalid <- names(estimates)[!is.finite(estimates) | is.na(estimates)]
  if (!setequal(failed, invalid)) {
    pair_contract_error("Every non-finite estimate requires one stable failure code.", "failures")
  }
  normalized <- as.double(estimates)
  names(normalized) <- names(estimates)
  structure(
    list(estimates = normalized, failures = failures),
    names = c("estimates", "failures"),
    class = "pair_estimator_output"
  )
}

pair_call_estimator <- function(estimator, data, draw_id) {
  if (!is.function(estimator)) pair_contract_error("Estimator callback must be a function.", "estimator")
  emitted_warning <- NULL
  value <- tryCatch(
    withCallingHandlers(
      estimator(data, draw_id = draw_id),
      warning = function(cnd) {
        emitted_warning <<- conditionMessage(cnd)
        invokeRestart("muffleWarning")
      }
    ),
    error = function(cnd) {
      pair_abort(
        "backend_failure",
        "Estimator callback raised an unexpected backend error.",
        stage = "estimation",
        details = list(parent_class = class(cnd)[[1L]])
      )
    }
  )
  if (!is.null(emitted_warning)) {
    pair_abort(
      "backend_failure",
      "Estimator callback emitted an untranslated warning.",
      stage = "estimation"
    )
  }
  if (!inherits(value, "pair_estimator_output")) {
    if (is.numeric(value)) value <- pair_estimator_output(value)
    else pair_abort("backend_failure", "Estimator callback returned an invalid output type.")
  }
  value
}

pair_apply_joint_contrasts <- function(output, contrasts) {
  if (!length(contrasts)) return(output)
  estimates <- stats::setNames(output$estimates, names(output$estimates))
  failures <- output$failures
  for (contrast_id in names(contrasts)) {
    if (contrast_id %in% names(estimates)) {
      pair_abort(
        "backend_failure",
        "Estimator output duplicated a contrast reserved for joint-draw calculation.",
        estimand_id = contrast_id
      )
    }
    coefficients <- contrasts[[contrast_id]]
    absent <- setdiff(names(coefficients), names(estimates))
    if (length(absent)) {
      pair_abort(
        "backend_failure",
        "Joint contrast refers to an estimator component that was not returned.",
        estimand_id = contrast_id
      )
    }
    component_failures <- intersect(names(coefficients), names(failures))
    if (length(component_failures)) {
      estimates[[contrast_id]] <- NA_real_
      failures[[contrast_id]] <- failures[[component_failures[[1L]]]]
    } else {
      estimates[[contrast_id]] <- sum(coefficients * estimates[names(coefficients)])
    }
  }
  pair_estimator_output(estimates, failures)
}

pair_prepared_row_key <- function(data) {
  columns <- names(data)[pair_order_utf8(names(data))]
  vapply(seq_len(nrow(data)), function(i) {
    row <- lapply(columns, function(column) data[[column]][i])
    names(row) <- columns
    paste(sprintf("%02x", as.integer(pair_canonical_bytes(row))), collapse = "")
  }, character(1))
}

pair_order_prepared_data <- function(data) {
  if (!is.data.frame(data)) pair_contract_error("Prepared analysis data must be a data frame.", "data")
  if (!nrow(data)) return(tibble::as_tibble(data))
  tibble::as_tibble(data[order(pair_prepared_row_key(data), method = "radix"), , drop = FALSE])
}

pair_cluster_key <- function(x) {
  vapply(seq_along(x), function(i) {
    paste(sprintf("%02x", as.integer(pair_canonical_bytes(x[i]))), collapse = "")
  }, character(1))
}

pair_validate_cluster_strata <- function(data, cluster, strata) {
  if (!cluster %in% names(data)) {
    pair_contract_error("Resolved cluster field is absent from prepared analysis data.", "cluster")
  }
  if (anyNA(data[[cluster]])) {
    pair_contract_error("Resolved cluster field cannot contain missing values.", "cluster")
  }
  if (!is.null(strata)) {
    absent <- setdiff(strata, names(data))
    if (length(absent)) pair_contract_error("Strata fields are absent from prepared data.", "strata")
    cluster_strata <- split(
      do.call(paste, c(lapply(data[strata], as.character), sep = "\r")),
      pair_cluster_key(data[[cluster]])
    )
    if (any(vapply(cluster_strata, function(x) length(unique(x)) > 1L, logical(1)))) {
      pair_contract_error("A bootstrap cluster cannot cross declared strata.", "strata")
    }
  }
  invisible(data)
}

pair_resample_indices <- function(data, cluster, strata = NULL) {
  cluster_keys <- pair_cluster_key(data[[cluster]])
  if (is.null(strata)) {
    stratum_keys <- rep("all", nrow(data))
  } else {
    stratum_keys <- do.call(paste, c(lapply(data[strata], function(x) {
      ifelse(is.na(x), "<NA>", pair_cluster_key(x))
    }), sep = "\r"))
  }
  output <- integer()
  sampled_instances <- character()
  sampled_manifest <- list()
  strata_values <- pair_ordered_names(unique(stratum_keys))
  for (stratum in strata_values) {
    rows <- which(stratum_keys == stratum)
    clusters <- unique(cluster_keys[rows])
    clusters <- clusters[order(clusters, method = "radix")]
    sampled <- clusters[sample.int(length(clusters), length(clusters), replace = TRUE)]
    sampled_manifest[[stratum]] <- sampled
    for (draw_instance in seq_along(sampled)) {
      value <- sampled[[draw_instance]]
      selected_rows <- rows[cluster_keys[rows] == value]
      output <- c(output, selected_rows)
      # Distinguishes repeated cluster selections for original-family
      # denominators while preserving the ordinary resampling data values.
      sampled_instances <- c(
        sampled_instances,
        rep(paste0(stratum, "\r", draw_instance), length(selected_rows))
      )
    }
  }
  attr(output, "sampled_clusters") <- sampled_manifest
  attr(output, "sampled_cluster_instances") <- sampled_instances
  output
}

pair_auto_seed <- function(design_id, plan_id) {
  pair_assert_scalar_character(design_id, "design_id")
  pair_assert_scalar_character(plan_id, "plan_id")
  hash <- pair_fingerprint_object(
    "PAIR-auto-seed",
    list(
      design_id = design_id,
      plan_id = plan_id,
      rng_contract = pair_contract_version("rng_contract")
    )
  )
  value <- strtoi(substr(hash, 1L, 7L), base = 16L)
  as.integer((value %% (.Machine$integer.max - 1L)) + 1L)
}

pair_with_local_rng <- function(seed, code) {
  if (!is.function(code)) pair_contract_error("Local RNG body must be a function.")
  old_kind <- RNGkind()
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv, inherits = FALSE) else NULL
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) {
      assign(".Random.seed", old_seed, envir = .GlobalEnv)
    } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      rm(".Random.seed", envir = .GlobalEnv)
    }
  }, add = TRUE)
  RNGkind(kind = "Mersenne-Twister", normal.kind = "Inversion", sample.kind = "Rejection")
  set.seed(seed)
  code()
}

pair_seed_for_plan <- function(design, plan) {
  requested <- plan$inference$request$seed
  if (identical(requested, "auto")) pair_auto_seed(design$design_id, plan$plan_id) else as.integer(requested)
}

pair_bootstrap_issue <- function(failures, requested) {
  if (!nrow(failures)) return(pair_issue_table())
  pair_issue(
    "bootstrap_failures",
    "inference",
    module = "core",
    entity_ids = unique(failures$draw_id),
    message = "Some bootstrap draws failed and were retained in machine-readable failure records.",
    details = list(requested_reps = requested, failures = failures)
  )
}

pair_bootstrap_summary <- function(draws, point, inference, n_clusters) {
  alpha <- (1 - inference$request$level) / 2
  rows <- lapply(names(point$estimates), function(estimand_id) {
    point_failure <- pair_estimator_failure(point, estimand_id)
    values <- draws[, estimand_id]
    valid <- values[is.finite(values) & !is.na(values)]
    n_valid <- length(valid)
    n_failed <- nrow(draws) - n_valid
    failure_rate <- if (nrow(draws)) n_failed / nrow(draws) else NA_real_
    over_limit <- is.na(failure_rate) || failure_rate > inference$request$max_failure_rate || n_valid < 2L
    point_failed <- !is.null(point_failure)
    interval <- if (over_limit || point_failed) c(NA_real_, NA_real_) else
      as.double(stats::quantile(valid, probs = c(alpha, 1 - alpha), names = FALSE, type = 7))
    tibble::tibble(
      estimand_id = estimand_id,
      estimate = point$estimates[[estimand_id]],
      std_error = if (over_limit) NA_real_ else stats::sd(valid),
      conf_low = interval[[1L]],
      conf_high = interval[[2L]],
      conf_level = inference$request$level,
      n_clusters = as.integer(n_clusters),
      status = if (point_failed) "not_estimable" else if (over_limit) "estimate_only" else "complete",
      reason_code = if (point_failed) pair_failure_to_estimability(point_failure) else
        if (over_limit) "bootstrap_failure_limit" else NA_character_,
      requested_reps = as.integer(nrow(draws)),
      valid_reps = as.integer(n_valid),
      failed_reps = as.integer(n_failed),
      failure_rate = failure_rate
    )
  })
  vctrs::vec_rbind(!!!rows)
}

pair_inference_without_draws <- function(point, inference, reason_code) {
  pair_assert_estimability_reason(reason_code)
  summary <- vctrs::vec_rbind(!!!lapply(names(point$estimates), function(estimand_id) {
    point_failure <- pair_estimator_failure(point, estimand_id)
    tibble::tibble(
      estimand_id = estimand_id,
      estimate = point$estimates[[estimand_id]],
      std_error = NA_real_, conf_low = NA_real_, conf_high = NA_real_,
      conf_level = inference$request$level,
      n_clusters = as.integer(inference$n_clusters),
      status = if (is.null(point_failure)) "estimate_only" else "not_estimable",
      reason_code = if (is.null(point_failure)) reason_code else pair_failure_to_estimability(point_failure),
      requested_reps = as.integer(inference$request$reps),
      valid_reps = 0L, failed_reps = 0L, failure_rate = NA_real_
    )
  }))
  list(
    point = point,
    draws = matrix(numeric(), nrow = 0L, ncol = length(point$estimates),
      dimnames = list(NULL, names(point$estimates))),
    summary = summary,
    failures = tibble::tibble(draw_id = integer(), estimand_id = character(), reason_code = character()),
    issues = pair_issue(
      "inference_not_estimable", "inference", module = "core",
      message = paste0("Requested inference is not estimable: ", reason_code, "."),
      details = list(reason_code = reason_code)
    ),
    provenance = list(
      seed = NA_integer_, rngkind = NA_character_, requested_reps = inference$request$reps,
      valid_reps = 0L, failed_reps = 0L, per_estimand = summary[, c(
        "estimand_id", "requested_reps", "valid_reps", "failed_reps", "failure_rate"
      )]
    ),
    draw_source_id = NA_character_
  )
}

pair_run_cluster_bootstrap <- function(data, design, plan, estimator) {
  data <- pair_order_prepared_data(data)
  inference <- plan$inference
  point <- pair_apply_joint_contrasts(pair_call_estimator(estimator, data, 0L), plan$contrasts)
  if (inference$method == "none") {
    summary <- vctrs::vec_rbind(!!!lapply(names(point$estimates), function(estimand_id) {
      failure <- pair_estimator_failure(point, estimand_id)
      tibble::tibble(
        estimand_id = estimand_id, estimate = point$estimates[[estimand_id]],
        std_error = NA_real_, conf_low = NA_real_, conf_high = NA_real_, conf_level = NA_real_,
        n_clusters = as.integer(NA),
        status = if (is.null(failure)) "complete" else "not_estimable",
        reason_code = if (is.null(failure)) NA_character_ else pair_failure_to_estimability(failure),
        requested_reps = 0L, valid_reps = 0L, failed_reps = 0L, failure_rate = NA_real_
      )
    }))
    return(list(
      point = point, draws = matrix(numeric(), nrow = 0L, ncol = length(point$estimates)),
      summary = summary,
      failures = tibble::tibble(draw_id = integer(), estimand_id = character(), reason_code = character()),
      issues = pair_issue_table(),
      provenance = list(seed = NA_integer_, rngkind = NA_character_, requested_reps = 0L,
        valid_reps = 0L, failed_reps = 0L, per_estimand = summary[, c(
          "estimand_id", "requested_reps", "valid_reps", "failed_reps", "failure_rate"
        )]),
      draw_source_id = NA_character_
    ))
  }
  if (!identical(inference$status, "complete")) {
    return(pair_inference_without_draws(point, inference, inference$reason_code))
  }
  pair_validate_cluster_strata(data, inference$cluster, inference$request$strata)
  n_clusters <- length(unique(data[[inference$cluster]]))
  if (n_clusters < 2L) {
    inference$n_clusters <- as.integer(n_clusters)
    return(pair_inference_without_draws(point, inference, "insufficient_clusters"))
  }
  seed <- pair_seed_for_plan(design, plan)
  estimand_ids <- names(point$estimates)
  reps <- inference$request$reps
  execution <- pair_with_local_rng(seed, function() {
    draws <- matrix(
      NA_real_, nrow = reps, ncol = length(estimand_ids),
      dimnames = list(as.character(seq_len(reps)), estimand_ids)
    )
    failures <- list()
    manifests <- if (isTRUE(inference$request$keep_draws)) vector("list", reps) else NULL
    for (draw_id in seq_len(reps)) {
      index <- pair_resample_indices(data, inference$cluster, inference$request$strata)
      if (!is.null(manifests)) manifests[[draw_id]] <- attr(index, "sampled_clusters")
      draw_data <- data[index, , drop = FALSE]
      draw_data$.pair_resample_cluster_instance <- attr(index, "sampled_cluster_instances")
      output <- pair_apply_joint_contrasts(
        pair_call_estimator(estimator, draw_data, draw_id),
        plan$contrasts
      )
      absent <- setdiff(estimand_ids, names(output$estimates))
      if (length(absent)) pair_abort("backend_failure", "Bootstrap estimator omitted planned estimands.")
      draws[draw_id, ] <- output$estimates[estimand_ids]
      if (length(output$failures)) {
        failures[[draw_id]] <- tibble::tibble(
          draw_id = as.integer(draw_id),
          estimand_id = names(output$failures),
          reason_code = unname(output$failures)
        )
      }
    }
    list(
      draws = draws,
      failures = if (length(failures)) vctrs::vec_rbind(!!!failures) else
        tibble::tibble(draw_id = integer(), estimand_id = character(), reason_code = character()),
      manifests = manifests
    )
  })
  summary <- pair_bootstrap_summary(execution$draws, point, inference, n_clusters)
  issues <- pair_bootstrap_issue(execution$failures, reps)
  draw_source_id <- paste0("draws_", pair_fingerprint_object(
    "PAIR-joint-draws",
    list(design_id = design$design_id, plan_id = plan$plan_id, seed = seed, reps = reps)
  ))
  list(
    point = point,
    draws = execution$draws,
    summary = summary,
    failures = execution$failures,
    issues = issues,
    provenance = list(
      seed = seed,
      rngkind = c("Mersenne-Twister", "Inversion", "Rejection"),
      requested_reps = as.integer(reps),
      valid_reps = as.integer(sum(stats::complete.cases(execution$draws))),
      failed_reps = as.integer(sum(!stats::complete.cases(execution$draws))),
      per_estimand = summary[, c(
        "estimand_id", "requested_reps", "valid_reps", "failed_reps", "failure_rate"
      )],
      resample_contract_version = pair_contract_version("resample_contract"),
      rng_contract_version = pair_contract_version("rng_contract")
    ),
    draw_source_id = draw_source_id,
    manifests = execution$manifests
  )
}
