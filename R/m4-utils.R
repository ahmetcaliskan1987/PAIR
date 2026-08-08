# Internal helpers shared by the four frozen M4 stable evidence modules.

pair_m4_require_eligible <- function(design, module) {
  row <- pair_assert_evidence_design(design, module)
  if (!isTRUE(row$eligible[[1L]])) {
    pair_abort(
      "analysis_contract_violation",
      "The requested module is blocked by the frozen design contract.",
      module = module,
      blocked_reason = row$reason_code[[1L]]
    )
  }
  invisible(row)
}

pair_m4_metric_selection <- function(module, metrics, request = metrics, details = list()) {
  registry <- pair_m4_metric_registry(module)
  metrics <- pair_ordered_names(unique(metrics))
  if (!length(metrics) || !all(metrics %in% registry$metric_id)) {
    pair_contract_error("M4 metric selection contains an unregistered metric.", "metrics")
  }
  contracts <- registry[match(metrics, registry$metric_id), c(
    "metric_id", "method_id", "formula", "interpretation_restrictions"
  ), drop = FALSE]
  names(contracts) <- c("metric", "method_id", "formula", "output_contract")
  identity <- list(
    module = module, metrics = metrics, request = request, details = details,
    registry_version = pair_contract_version("method_registry")
  )
  structure(
    list(
      selection_id = paste0("m4_metrics_", pair_fingerprint_object("PAIR-M4-selection", identity)),
      request = request,
      selection_mode = if ("auto" %in% request) "auto" else "explicit_only",
      module = module,
      scale_key = NA_character_,
      mode = NULL,
      metrics = metrics,
      method_contracts = contracts,
      auto_dispatch = list(
        registry_version = pair_contract_version("method_registry"),
        decision = details,
        optional_dependency_independent = TRUE
      )
    ),
    class = "pair_metric_selection"
  )
}

pair_m4_methods <- function(module, metrics) {
  registry <- pair_m4_metric_registry(module)
  rows <- registry[match(pair_ordered_names(unique(metrics)), registry$metric_id), , drop = FALSE]
  if (anyNA(rows$metric_id)) pair_contract_error("Unknown M4 registry metric.", "metrics")
  out <- lapply(seq_len(nrow(rows)), function(i) {
    row <- rows[i, , drop = FALSE]
    validation_row <- pair_inference_validation_registry()
    validation_row <- validation_row[
      validation_row$validation_id == row$inference_validation_family[[1L]], , drop = FALSE
    ]
    if (nrow(validation_row) != 1L) {
      pair_contract_error("M4 metric has no frozen inference-validation registry row.")
    }
    validation <- list(
      id = validation_row$validation_id[[1L]],
      enabled = isTRUE(validation_row$auto_inference_enabled[[1L]])
    )
    pair_method_record(
      method_id = row$method_id[[1L]],
      metric_definition = row$formula[[1L]],
      estimator_or_model = row$formula[[1L]],
      missing_data_rule = row$missing_data_semantics[[1L]],
      ci_method = "percentile_cluster_bootstrap",
      backend_id = row$backend[[1L]],
      backend_parameters = list(
        registry_version = row$registry_version[[1L]],
        activation = row$activation[[1L]],
        denominator = row$denominator_definition[[1L]],
        aggregation = row$aggregation_behavior[[1L]]
      ),
      inference_validation_id = validation$id,
      auto_inference_enabled = validation$enabled
    )
  })
  out <- vctrs::vec_rbind(!!!out)
  out[!duplicated(out$method_id), , drop = FALSE]
}

pair_m4_estimand_rows <- function(metrics, methods, prefix = NULL, stratum = NULL,
                                  primary = TRUE, required = TRUE) {
  metrics <- pair_ordered_names(unique(metrics))
  if (is.null(prefix)) prefix <- stats::setNames(metrics, metrics)
  ids <- unname(prefix[metrics])
  if (anyNA(ids) || any(!nzchar(ids)) || anyDuplicated(ids)) {
    pair_contract_error("M4 estimand identifiers must be unique and non-empty.", "estimands")
  }
  registry <- do.call(vctrs::vec_rbind, lapply(c("robustness", "relations", "groups", "decisions"), pair_m4_metric_registry))
  method_id <- registry$method_id[match(metrics, registry$metric_id)]
  tibble::tibble(
    estimand_id = ids,
    metric = metrics,
    method_id = method_id,
    primary = rep(primary, length(metrics)),
    required = rep(required, length(metrics)),
    stratum = if (is.null(stratum)) rep(NA_character_, length(metrics)) else stratum
  )
}

pair_m4_weighted_median <- function(x, w) {
  keep <- is.finite(x) & is.finite(w) & w > 0
  if (!any(keep)) return(NA_real_)
  x <- x[keep]; w <- w[keep]
  index <- order(x, method = "radix")
  x <- x[index]; w <- w[index]
  x[[which(cumsum(w) >= sum(w) / 2)[[1L]]]]
}

pair_m4_failure <- function(value, n, denominator = n, variance = NULL) {
  if (is.finite(value)) return(NULL)
  if (is.null(denominator) || !is.finite(denominator) || denominator <= 0) return("zero_denominator")
  if (!is.null(variance) && (!is.finite(variance) || variance <= 0)) return("zero_variance")
  if (!is.finite(n) || n <= 0) return("no_matched_pairs")
  if (n < 2) return("insufficient_units")
  "zero_variance"
}

pair_m4_missingness <- function(plan, required, available, excluded,
                                policy = NULL, reasons = "unmatched_or_unscored") {
  ids <- plan$estimands$estimand_id
  at <- function(x, id, default) {
    if (length(x) == 1L && is.null(names(x))) return(x)
    if (!is.null(names(x)) && id %in% names(x)) return(x[[id]])
    default
  }
  vctrs::vec_rbind(!!!lapply(ids, function(id) {
    req <- as.integer(at(required, id, 0L))
    have <- as.integer(at(available, id, 0L))
    tibble::tibble(
      estimand_id = id,
      required_units = req,
      available_units = have,
      excluded_units = as.integer(at(excluded, id, max(0L, req - have))),
      coverage = if (req > 0L) have / req else 0,
      missing_policy = if (is.null(policy)) plan$aggregation$missing else policy,
      exclusion_reasons = list(if (req > have) reasons else character())
    )
  }))
}

pair_m4_safe_cor <- function(x, y, method) {
  keep <- is.finite(x) & is.finite(y)
  x <- x[keep]; y <- y[keep]
  if (length(x) < 2L) return(list(value = NA_real_, n = length(x), failure = "insufficient_units"))
  if (stats::var(x) <= 0 || stats::var(y) <= 0) return(list(value = NA_real_, n = length(x), failure = "zero_variance"))
  list(value = stats::cor(x, y, method = method), n = length(x), failure = NULL)
}

pair_m4_score_for_relation <- function(x, scale, method, criterion = FALSE) {
  if (method == "spearman") {
    if (scale$type == "continuous") return(as.double(x))
    return(as.double(match(as.character(x), scale$categories)))
  }
  if (method == "point_biserial" && criterion) {
    return(as.double(as.character(x) == scale$positive_category))
  }
  pair_score_numeric(x, scale)
}
