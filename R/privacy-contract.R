# Central privacy-suppression infrastructure. It assembles and applies a
# disclosure ledger; it does not calculate group evidence.

pair_robustness_weights <- function(
  pairs,
  weighting = c("per_pair", "per_original"),
  stratum = NULL
) {
  weighting <- pair_match_arg(weighting, c("per_pair", "per_original"), "weighting")
  required <- c("original_id", "eligible", "scored")
  if (!is.data.frame(pairs) || !all(required %in% names(pairs))) {
    pair_contract_error("Robustness weighting requires original_id, eligible, and scored columns.", "pairs")
  }
  if (!is.character(pairs$original_id) || anyNA(pairs$original_id) ||
      !is.logical(pairs$eligible) || anyNA(pairs$eligible) ||
      !is.logical(pairs$scored) || anyNA(pairs$scored)) {
    pair_contract_error("Robustness weighting columns have invalid types or missing values.", "pairs")
  }
  if (is.null(stratum)) stratum <- rep("all", nrow(pairs))
  if (length(stratum) != nrow(pairs) || anyNA(stratum)) {
    pair_contract_error("Robustness stratum must identify every pair.", "stratum")
  }
  analyzed <- pairs$eligible & pairs$scored
  weight <- rep(0, nrow(pairs))
  if (weighting == "per_pair") {
    weight[analyzed] <- 1
  } else {
    key <- paste(enc2utf8(as.character(stratum)), pairs$original_id, sep = "\r")
    m <- table(key[analyzed])
    weight[analyzed] <- 1 / as.double(m[key[analyzed]])
  }
  all_originals <- unique(paste(enc2utf8(as.character(stratum)), pairs$original_id, sep = "\r"))
  analyzed_originals <- unique(paste(
    enc2utf8(as.character(stratum[analyzed])), pairs$original_id[analyzed], sep = "\r"
  ))
  list(
    weights = weight,
    counts = list(
      n_original_total = as.integer(length(all_originals)),
      n_original_analyzed = as.integer(length(analyzed_originals)),
      n_pairs_eligible = as.integer(sum(pairs$eligible)),
      n_pairs_analyzed = as.integer(sum(analyzed))
    ),
    denominator_provenance = list(
      weighting = weighting,
      analysis_stratum = "current analysis stratum",
      valid_pair = "eligible AND scored",
      per_original_formula = "w_ij = 1 / m_i",
      zero_pair_originals = "excluded from point denominator; retained in coverage/failure accounting"
    )
  )
}

pair_suppression_ledger <- function(cells, partitions = NULL, privacy) {
  if (!inherits(privacy, "pair_privacy_spec")) {
    pair_contract_error("Suppression requires a validated privacy policy.", "privacy")
  }
  required <- c("cell_id", "n_eligible", "group_signature")
  if (!is.data.frame(cells) || !all(required %in% names(cells))) {
    pair_contract_error("Privacy cells require cell_id, n_eligible, and group_signature.", "cells")
  }
  cells <- tibble::as_tibble(cells)[, required]
  if (!is.character(cells$cell_id) || anyNA(cells$cell_id) || any(!nzchar(cells$cell_id)) ||
      anyDuplicated(cells$cell_id) || !is.character(cells$group_signature) ||
      anyNA(cells$group_signature) || !is.numeric(cells$n_eligible) ||
      anyNA(cells$n_eligible) || any(!is.finite(cells$n_eligible)) ||
      any(cells$n_eligible < 0 | cells$n_eligible != floor(cells$n_eligible))) {
    pair_contract_error("Privacy cells violate the typed cell contract.", "cells")
  }
  primary <- cells$n_eligible > 0 & cells$n_eligible < privacy$min_cell
  zero <- cells$n_eligible == 0
  cell_ledger <- tibble::tibble(
    quantity_id = cells$cell_id,
    quantity_type = "cell",
    group_signature = cells$group_signature,
    status = ifelse(primary, "suppressed", ifelse(zero, "not_estimable", "publishable")),
    reason_code = ifelse(primary, "privacy_suppression", ifelse(zero, "empty_stratum", NA_character_)),
    suppression_type = ifelse(primary, "primary", NA_character_),
    public_n = ifelse(primary, NA_integer_, as.integer(cells$n_eligible))
  )
  partition_ledger <- tibble::tibble(
    quantity_id = character(), quantity_type = character(), group_signature = character(),
    status = character(), reason_code = character(), suppression_type = character(),
    public_n = integer()
  )
  if (!is.null(partitions)) {
    p_required <- c("partition_id", "cell_id")
    if (!is.data.frame(partitions) || !all(p_required %in% names(partitions))) {
      pair_contract_error("Partitions require partition_id and cell_id.", "partitions")
    }
    partitions <- unique(tibble::as_tibble(partitions)[, p_required])
    if (!is.character(partitions$partition_id) || !is.character(partitions$cell_id) ||
        anyNA(partitions$partition_id) || anyNA(partitions$cell_id) ||
        any(!partitions$cell_id %in% cells$cell_id)) {
      pair_contract_error("Privacy partitions contain invalid or unknown identifiers.", "partitions")
    }
    split_cells <- split(partitions$cell_id, partitions$partition_id)
    partition_ledger <- vctrs::vec_rbind(!!!lapply(names(split_cells), function(partition_id) {
      ids <- unique(split_cells[[partition_id]])
      indexes <- match(ids, cells$cell_id)
      one_suppressed <- sum(primary[indexes]) == 1L
      total <- sum(cells$n_eligible[indexes])
      tibble::tibble(
        quantity_id = partition_id,
        quantity_type = "partition_total",
        group_signature = paste(sort(unique(cells$group_signature[indexes]), method = "radix"), collapse = "|"),
        status = if (isTRUE(privacy$suppress_complements) && one_suppressed) "suppressed" else "publishable",
        reason_code = if (isTRUE(privacy$suppress_complements) && one_suppressed) "privacy_suppression" else NA_character_,
        suppression_type = if (isTRUE(privacy$suppress_complements) && one_suppressed) "complementary" else NA_character_,
        public_n = if (isTRUE(privacy$suppress_complements) && one_suppressed) NA_integer_ else as.integer(total)
      )
    }))
  }
  out <- vctrs::vec_rbind(cell_ledger, partition_ledger)
  out <- out[pair_row_order(out, c("quantity_type", "quantity_id")), , drop = FALSE]
  structure(
    list(
      policy = list(
        min_cell = privacy$min_cell,
        suppress_complements = privacy$suppress_complements,
        policy_type = "disclosure_control_not_anonymity"
      ),
      ledger = out,
      algorithm = "PAIR-conservative-primary-plus-single-cell-complement-v1",
      result_schema_version = pair_contract_version("result_schema")
    ),
    class = "pair_suppression_ledger"
  )
}

pair_suppressed_quantity_ids <- function(ledger) {
  if (is.null(ledger)) return(character())
  if (!inherits(ledger, "pair_suppression_ledger")) {
    pair_contract_error("Privacy ledger has an invalid class.", "privacy_ledger")
  }
  ledger$ledger$quantity_id[ledger$ledger$status == "suppressed"]
}

pair_redact_keyed_table <- function(x, ledger) {
  ids <- pair_suppressed_quantity_ids(ledger)
  keys <- intersect(c("estimand_id", "cell_id", "quantity_id", "contrast_id"), names(x))
  if (!length(ids)) return(x)
  suppress <- if (length(keys)) {
    Reduce(`|`, lapply(keys, function(key) as.character(x[[key]]) %in% ids))
  } else {
    # A diagnostic table without a quantity key cannot prove that its numeric
    # values are independent of a protected estimand. Redact it conservatively.
    rep(TRUE, nrow(x))
  }
  if (!any(suppress)) return(x)
  numeric_columns <- names(x)[vapply(x, is.numeric, logical(1))]
  for (column in numeric_columns) x[[column]][suppress] <- NA
  sensitive_columns <- names(x)[grepl(
    "(^|_)(estimate|value|numerator|denominator|count|n|se|std_error|conf_low|conf_high)($|_)",
    names(x)
  )]
  sensitive_columns <- setdiff(sensitive_columns, numeric_columns)
  for (column in sensitive_columns) {
    if (is.list(x[[column]])) {
      x[[column]][suppress] <- rep(list(NULL), sum(suppress))
    } else {
      x[[column]][suppress] <- NA
    }
  }
  # `status`/`reason_code` are result-schema fields only when a table carries
  # an estimand/cell key.  Diagnostics such as the assumptions table use a
  # different status vocabulary and must not be overwritten by redaction.
  if (length(keys) && "status" %in% names(x)) x$status[suppress] <- "suppressed"
  if (length(keys) && "reason_code" %in% names(x)) x$reason_code[suppress] <- "privacy_suppression"
  x
}

pair_redact_nested_tables <- function(x, ledger) {
  if (is.data.frame(x)) return(pair_redact_keyed_table(x, ledger))
  if (!is.list(x)) return(x)
  lapply(x, pair_redact_nested_tables, ledger = ledger)
}

pair_redact_bootstrap <- function(bootstrap, ledger) {
  ids <- pair_suppressed_quantity_ids(ledger)
  if (!length(ids)) return(bootstrap)
  if (is.data.frame(bootstrap$draws) || is.matrix(bootstrap$draws)) {
    # Joint draws can algebraically reconstruct a suppressed contrast from
    # unsuppressed components. The conservative v0.1 contract therefore
    # releases no raw draw columns when any protected quantity is present.
    bootstrap$draws <- bootstrap$draws[, FALSE, drop = FALSE]
  }
  if (is.data.frame(bootstrap$summary)) {
    bootstrap$summary <- pair_redact_keyed_table(bootstrap$summary, ledger)
  }
  # Resample manifests can be combined with released cells; do not expose them
  # whenever any privacy-protected estimand is present.
  bootstrap$manifests <- list()
  bootstrap
}
