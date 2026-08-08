pair_normalize_mapping_entry <- function(x, canonical_name) {
  if (is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)) {
    return(list(column = x, numeric_id = FALSE))
  }
  if (is.list(x) && pair_is_scalar_character(x$column)) {
    numeric_id <- if (is.null(x$numeric_id)) FALSE else x$numeric_id
    pair_assert_flag(numeric_id, paste0("mapping$", canonical_name, "$numeric_id"))
    return(list(column = x$column, numeric_id = numeric_id))
  }
  pair_contract_error(
    "Mapping entries must be a column name or `list(column=, numeric_id=)`.",
    "mapping"
  )
}

pair_normalize_mapping <- function(mapping) {
  if (is.null(mapping)) return(NULL)
  if (is.character(mapping)) mapping <- as.list(mapping)
  if (!is.list(mapping) || is.null(names(mapping)) || anyNA(names(mapping)) ||
      any(!nzchar(names(mapping))) || anyDuplicated(names(mapping))) {
    pair_contract_error("{.arg mapping} must be a uniquely named character vector/list.", "mapping")
  }
  out <- lapply(names(mapping), function(name) {
    pair_normalize_mapping_entry(mapping[[name]], name)
  })
  names(out) <- names(mapping)
  out
}

pair_prepare_mapping <- function(data, format, mapping) {
  if (is.null(mapping)) return(NULL)
  flat_shape <- format == "flat" || (format == "auto" && is.data.frame(data))
  if (flat_shape) return(pair_normalize_mapping(mapping))
  if (!is.list(mapping) || is.null(names(mapping)) ||
      any(!names(mapping) %in% .pair_canonical_table_order)) {
    pair_contract_error("Bundle mapping must be named by canonical table.", "mapping")
  }
  lapply(mapping, pair_normalize_mapping)
}

pair_apply_flat_mapping <- function(data, mapping) {
  canonical_names <- unique(unlist(lapply(.pair_canonical_tables, function(x) names(x$columns))))
  if (is.null(mapping)) {
    use <- intersect(canonical_names, names(data))
    mapping <- stats::setNames(as.list(use), use)
  }
  entries <- lapply(names(mapping), function(name) {
    if (!name %in% canonical_names) {
      pair_contract_error("Unknown canonical mapping role {.val {name}}.", "mapping")
    }
    pair_normalize_mapping_entry(mapping[[name]], name)
  })
  names(entries) <- names(mapping)
  source_columns <- vapply(entries, `[[`, character(1), "column")
  absent <- setdiff(source_columns, names(data))
  if (length(absent)) {
    pair_abort(
      "schema_missing_column",
      "Mapped source columns are absent: {absent}.",
      columns = absent
    )
  }
  if (anyDuplicated(source_columns)) {
    pair_contract_error("One source column cannot map to multiple canonical roles.", "mapping")
  }
  out <- data[source_columns]
  names(out) <- names(entries)
  acknowledgements <- names(entries)[vapply(entries, `[[`, logical(1), "numeric_id")]
  attr(out, "pair_numeric_id_acknowledged") <- acknowledgements
  list(data = out, mapping = entries)
}

pair_apply_bundle_mapping <- function(bundle, mapping) {
  if (is.null(mapping)) return(bundle)
  if (!is.list(mapping) || is.null(names(mapping))) {
    pair_contract_error("Bundle mapping must be named by canonical table.", "mapping")
  }
  unknown <- setdiff(names(mapping), .pair_canonical_table_order)
  if (length(unknown)) {
    pair_contract_error("Unknown table in bundle mapping: {unknown}.", "mapping")
  }
  for (table in names(mapping)) {
    if (is.null(bundle[[table]])) next
    mapped <- pair_apply_flat_mapping(bundle[[table]], mapping[[table]])
    bundle[[table]] <- mapped$data
  }
  bundle
}

pair_stable_cell_id <- function(prefix, values) {
  paste0(prefix, "_", substr(pair_fingerprint_object(paste0("PAIR-", prefix), values), 1L, 24L))
}

pair_flat_to_bundle <- function(data, mapping, response_id_policy, rating_id_policy) {
  mapped <- pair_apply_flat_mapping(data, mapping)
  flat <- mapped$data
  ack <- attr(flat, "pair_numeric_id_acknowledged", exact = TRUE)
  if (!"response_id" %in% names(flat)) {
    if (response_id_policy == "require") {
      pair_abort(
        "schema_missing_column",
        "Flat data require an explicit {.field response_id} under this policy.",
        column = "response_id"
      )
    }
    if (!all(c("person_id", "item_id") %in% names(flat))) {
      pair_abort(
        "response_id_derivation_failed",
        "Deriving response IDs requires {.field person_id} and {.field item_id}.",
        columns = c("person_id", "item_id")
      )
    }
    person <- pair_as_id_field(flat$person_id, flat, "responses", "person_id")$value
    item <- pair_as_id_field(flat$item_id, flat, "responses", "item_id")$value
    flat$response_id <- vapply(seq_len(nrow(flat)), function(i) {
      pair_stable_cell_id("response", list(person_id = person[[i]], item_id = item[[i]]))
    }, character(1))
  }
  response_columns <- intersect(names(.pair_canonical_tables$responses$columns), names(flat))
  responses <- unique(flat[response_columns])
  if (!all(c("response_id", "person_id", "item_id") %in% names(responses))) {
    pair_abort(
      "schema_missing_column",
      "Flat data cannot construct the required responses table.",
      columns = setdiff(c("response_id", "person_id", "item_id"), names(responses))
    )
  }
  response_key <- responses$response_id
  if (anyDuplicated(response_key) && any(duplicated(responses$response_id))) {
    split_rows <- split(seq_len(nrow(responses)), responses$response_id)
    inconsistent <- vapply(split_rows, function(i) {
      length(unique(paste(responses$person_id[i], responses$item_id[i], sep = "\r"))) > 1L
    }, logical(1))
    if (any(inconsistent)) {
      pair_abort(
        "response_id_derivation_failed",
        "A response ID maps to more than one person-item cell.",
        entity_ids = names(inconsistent)[inconsistent]
      )
    }
  }
  responses <- responses[!duplicated(responses$response_id), , drop = FALSE]

  rating_columns <- intersect(names(.pair_canonical_tables$ratings$columns), names(flat))
  ratings <- flat[rating_columns]
  attr(ratings, "pair_numeric_id_acknowledged") <- intersect(ack, names(ratings))
  if (!"rating_id" %in% names(ratings)) {
    if (rating_id_policy == "require") {
      pair_abort(
        "schema_missing_column",
        "Flat data require an explicit {.field rating_id} under this policy.",
        column = "rating_id"
      )
    }
    key_names <- intersect(
      c("response_id", "scoring_config_id", "run_id", "batch_id", "time_id"),
      names(ratings)
    )
    if (!all(c("response_id", "scoring_config_id") %in% key_names)) {
      pair_abort(
        "rating_id_derivation_failed",
        "Deriving rating IDs requires response and scoring-config identifiers."
      )
    }
    key_values <- lapply(key_names, function(name) {
      value <- ratings[[name]]
      if (grepl("(^|_)id$", name) && name != "time_id") {
        pair_as_id_field(value, ratings, "ratings", name)$value
      } else {
        value
      }
    })
    names(key_values) <- key_names
    encoded_keys <- vapply(seq_len(nrow(ratings)), function(i) {
      values <- lapply(key_values, `[`, i)
      paste(sprintf("%02x", as.integer(pair_canonical_bytes(values))), collapse = "")
    }, character(1))
    duplicate <- duplicated(encoded_keys)
    if (any(duplicate)) {
      pair_abort(
        "duplicate_rating",
        "Duplicate rating cells must be resolved before deterministic rating-ID derivation.",
        rows = which(duplicate),
        columns = key_names
      )
    }
    ratings$rating_id <- vapply(seq_len(nrow(ratings)), function(i) {
      values <- lapply(key_values, `[`, i)
      pair_stable_cell_id("rating", values)
    }, character(1))
  }

  config_columns <- intersect(names(.pair_canonical_tables$scoring_configs$columns), names(flat))
  configs <- unique(flat[config_columns])
  if (!"scoring_config_id" %in% names(configs)) {
    pair_abort(
      "schema_missing_column",
      "Flat data cannot construct {.field scoring_config_id}.",
      column = "scoring_config_id"
    )
  }
  config_split <- split(seq_len(nrow(configs)), as.character(configs$scoring_config_id))
  inconsistent <- vapply(config_split, function(i) nrow(unique(configs[i, , drop = FALSE])) > 1L, logical(1))
  if (any(inconsistent)) {
    pair_abort(
      "analysis_contract_violation",
      "A scoring-config ID maps to inconsistent provenance rows.",
      entity_ids = names(inconsistent)[inconsistent]
    )
  }
  configs <- configs[!duplicated(configs$scoring_config_id), , drop = FALSE]
  attr(responses, "pair_numeric_id_acknowledged") <- intersect(ack, names(responses))
  attr(ratings, "pair_numeric_id_acknowledged") <- intersect(ack, names(ratings))
  attr(configs, "pair_numeric_id_acknowledged") <- intersect(ack, names(configs))
  list(responses = responses, ratings = ratings, scoring_configs = configs)
}

pair_prepare_data <- function(
  data,
  format,
  mapping,
  response_id_policy,
  rating_id_policy
) {
  detected <- format
  if (format == "auto") {
    if (inherits(data, "pair_data")) {
      detected <- "bundle"
    } else if (is.data.frame(data)) {
      detected <- "flat"
    } else if (is.list(data) && all(
      c("responses", "ratings", "scoring_configs") %in% names(data)
    )) {
      detected <- "bundle"
    } else {
      pair_abort(
        "analysis_contract_violation",
        "`format = \"auto\"` cannot classify this object by shape/class."
      )
    }
  }
  if (detected == "flat") {
    if (!is.data.frame(data)) {
      pair_abort("analysis_contract_violation", "Flat input must be a data frame.")
    }
    bundle <- pair_flat_to_bundle(data, mapping, response_id_policy, rating_id_policy)
  } else {
    if (inherits(data, "pair_data")) {
      if (!is.null(mapping)) {
        pair_contract_error("{.arg mapping} cannot remap an existing {.cls pair_data} object.", "mapping")
      }
      bundle <- data[.pair_canonical_table_order]
    } else {
      if (!is.list(data) || !all(c("responses", "ratings", "scoring_configs") %in% names(data))) {
        pair_abort(
          "schema_missing_table",
          "Bundle input requires responses, ratings, and scoring_configs tables."
        )
      }
      bundle <- pair_apply_bundle_mapping(data, mapping)
    }
  }
  complete_bundle <- stats::setNames(
    vector("list", length(.pair_canonical_table_order)),
    .pair_canonical_table_order
  )
  available <- intersect(names(bundle), .pair_canonical_table_order)
  complete_bundle[available] <- bundle[available]
  normalized <- do.call(
    pair_construct_data,
    c(complete_bundle, list(signal = FALSE))
  )
  if (inherits(data, "pair_data") && !identical(data$fingerprint, normalized$fingerprint)) {
    pair_abort(
      "analysis_contract_violation",
      "The supplied {.cls pair_data} object was mutated after fingerprinting."
    )
  }
  if (inherits(data, "pair_data")) {
    normalized$issues <- pair_bind_issues(normalized$issues, data$issues)
    normalized$normalization_log <- unique(vctrs::vec_rbind(
      normalized$normalization_log,
      data$normalization_log
    ))
  }
  list(data = normalized, format = detected)
}

pair_scale_labels <- function(score) {
  if (is.factor(score)) as.character(score) else
    if (is.numeric(score)) format(score, scientific = FALSE, trim = TRUE, digits = 22L) else
      as.character(score)
}

pair_validate_scale_data <- function(data, scale) {
  score <- data$ratings$score
  scored <- data$ratings$rating_status == "scored"
  issues <- pair_issue_table()
  normalization_log <- tibble::tibble(
    code = character(), table = character(), column = character(),
    n_affected = integer(), detail = character()
  )
  normalized <- FALSE
  if (scale$type == "continuous") {
    if (!is.numeric(score)) {
      pair_abort(
        "scale_value_mismatch",
        "Continuous scale requires numeric scored values.",
        column = "score"
      )
    }
    if (!is.null(scale$limits)) {
      invalid <- scored & (score < scale$limits[[1L]] | score > scale$limits[[2L]])
      if (any(invalid)) {
        pair_abort(
          "scale_value_mismatch",
          "Some scores fall outside the declared continuous limits.",
          rows = which(invalid)
        )
      }
    }
  } else {
    labels <- pair_scale_labels(score)
    invalid <- scored & !labels %in% scale$categories
    if (any(invalid)) {
      pair_abort(
        "scale_value_mismatch",
        "Observed score labels do not match the declared scale categories.",
        rows = which(invalid),
        values = unique(labels[invalid])
      )
    }
    if (scale$type == "ordinal" && is.factor(score) &&
        (!is.ordered(score) || !identical(levels(score), scale$categories))) {
      issues <- pair_issue(
        "ordered_factor_order_mismatch", "semantic",
        table = "ratings", column = "score",
        message = "Rating factor order differed from the declared ordinal scale and was normalized."
      )
      normalization_log <- tibble::tibble(
        code = "ordered_factor_order_mismatch",
        table = "ratings",
        column = "score",
        n_affected = as.integer(sum(scored)),
        detail = "Factor levels were normalized to the declared ordinal category order."
      )
      status <- attr(data$ratings, "pair_field_status", exact = TRUE)
      timezones <- attr(data$ratings, "pair_original_timezones", exact = TRUE)
      data$ratings$score <- ordered(labels, levels = scale$categories)
      attr(data$ratings, "pair_field_status") <- status
      attr(data$ratings, "pair_original_timezones") <- timezones
      normalized <- TRUE
    }
  }
  if (normalized) {
    bundle <- data[.pair_canonical_table_order]
    data <- do.call(pair_construct_data, c(bundle, list(signal = FALSE)))
  }
  list(data = data, issues = issues, normalization_log = normalization_log)
}

pair_build_pair_map <- function(data) {
  ratings <- data$ratings[data$ratings$rating_status == "scored", , drop = FALSE]
  if (!nrow(ratings)) {
    return(tibble::tibble(
      response_id = character(), config_a = character(), rating_a = character(),
      score_a = list(), config_b = character(), rating_b = character(), score_b = list()
    ))
  }
  left <- ratings[, c("response_id", "scoring_config_id", "rating_id", "score")]
  right <- left
  joined <- merge(left, right, by = "response_id", suffixes = c("_a", "_b"), sort = FALSE)
  configs <- pair_ordered_names(unique(c(joined$scoring_config_id_a, joined$scoring_config_id_b)))
  rank <- stats::setNames(seq_along(configs), configs)
  keep <- rank[joined$scoring_config_id_a] < rank[joined$scoring_config_id_b]
  joined <- joined[keep, , drop = FALSE]
  out <- tibble::tibble(
    response_id = joined$response_id,
    config_a = joined$scoring_config_id_a,
    rating_a = joined$rating_id_a,
    score_a = as.list(joined$score_a),
    config_b = joined$scoring_config_id_b,
    rating_b = joined$rating_id_b,
    score_b = as.list(joined$score_b)
  )
  if (nrow(out)) out[pair_row_order(out, c("response_id", "config_a", "rating_a", "config_b", "rating_b")), ] else out
}

pair_build_coverage <- function(data) {
  configs <- data$scoring_configs$scoring_config_id
  n_responses <- nrow(data$responses)
  rows <- lapply(configs, function(config) {
    x <- data$ratings[data$ratings$scoring_config_id == config, , drop = FALSE]
    scored <- length(unique(x$response_id[x$rating_status == "scored"]))
    tibble::tibble(
      scoring_config_id = config,
      n_responses = as.integer(n_responses),
      n_ratings = as.integer(nrow(x)),
      n_scored = as.integer(scored),
      n_unscored = as.integer(sum(x$rating_status != "scored")),
      coverage = if (n_responses) scored / n_responses else NA_real_
    )
  })
  vctrs::vec_rbind(!!!rows)
}

pair_build_missingness <- function(data) {
  x <- data$ratings
  combinations <- unique(x[, c("scoring_config_id", "rating_status")])
  combinations <- combinations[pair_row_order(combinations, c("scoring_config_id", "rating_status")), ]
  combinations$n <- vapply(seq_len(nrow(combinations)), function(i) {
    sum(x$scoring_config_id == combinations$scoring_config_id[[i]] &
      x$rating_status == combinations$rating_status[[i]])
  }, integer(1))
  tibble::as_tibble(combinations)
}

pair_build_structure <- function(data) {
  scored <- data$ratings[data$ratings$rating_status == "scored", , drop = FALSE]
  response_sets <- split(scored$response_id, scored$scoring_config_id)
  relation <- function(sets) {
    sets <- lapply(sets, unique)
    if (length(sets) < 2L) return("single_level")
    intersection <- Reduce(intersect, sets)
    if (all(vapply(sets[-1L], setequal, logical(1), y = sets[[1L]]))) "fully_crossed" else
      if (length(intersection)) "partially_crossed" else "disconnected"
  }
  source_counts <- table(data$scoring_configs$source)
  structure <- tibble::tibble(
    feature = c(
      "scoring_config_by_response", "response_within_person",
      "response_within_item", "scoring_config_within_source",
      "source_by_scoring_config"
    ),
    status = c(
      relation(response_sets),
      "nested_by_schema",
      "nested_by_schema",
      "nested_by_schema",
      if (all(source_counts == 1L)) "confounded" else "replicated_within_source"
    ),
    detail = c(
      "Observed scored-response sets across scoring configurations.",
      "Each canonical response belongs to one person.",
      "Each canonical response belongs to one item.",
      "Each scoring configuration declares one source.",
      "Source contrasts are confounded with configuration when each source has one configuration."
    )
  )
  response_lookup <- data$responses[, c("response_id", "person_id", "item_id")]
  rated <- merge(scored, response_lookup, by = "response_id", sort = FALSE)
  candidates <- list(
    person_id = rated$person_id,
    item_id = rated$item_id,
    scoring_config_id = rated$scoring_config_id,
    rater_id = data$scoring_configs$rater_id,
    run_id = scored$run_id,
    batch_id = scored$batch_id
  )
  dependency <- vctrs::vec_rbind(!!!lapply(names(candidates), function(name) {
    values <- candidates[[name]]
    tibble::tibble(
      cluster = name,
      available = any(!is.na(values)),
      n_levels = as.integer(length(unique(values[!is.na(values)]))),
      role = if (name %in% c("person_id", "item_id")) "crossed_candidate" else "nested_or_repeated_candidate"
    )
  }))
  list(structure = structure, dependency = dependency)
}

pair_source_missingness_issue <- function(data) {
  configs <- data$scoring_configs[, c("scoring_config_id", "source")]
  x <- merge(data$ratings, configs, by = "scoring_config_id", sort = FALSE)
  sources <- unique(x$source)
  if (length(sources) < 2L) return(pair_issue_table())
  profiles <- lapply(sources, function(source) {
    statuses <- x$rating_status[x$source == source]
    table(factor(statuses, levels = .pair_canonical_allowed_values$rating_status)) / length(statuses)
  })
  names(profiles) <- sources
  unequal <- any(vapply(profiles[-1L], function(p) !isTRUE(all.equal(p, profiles[[1L]])), logical(1)))
  if (!unequal) return(pair_issue_table())
  pair_issue(
    "source_specific_missingness", "design", module = "all",
    message = "Rating-status profiles differ by source; missing and unscored mechanisms must be reported separately.",
    details = profiles
  )
}

pair_provenance_issue <- function(data, context) {
  requirements <- context$provenance_requirements
  required <- requirements$field[requirements$requirement == "required"]
  required <- intersect(required, names(data$scoring_configs))
  if (!length(required)) return(pair_issue_table())
  missing <- lapply(required, function(column) which(is.na(data$scoring_configs[[column]])))
  names(missing) <- required
  affected <- unique(unlist(missing, use.names = FALSE))
  if (!length(affected)) return(pair_issue_table())
  pair_issue(
    "incomplete_provenance", "semantic", module = "all",
    table = "scoring_configs", entity_ids = data$scoring_configs$scoring_config_id[affected],
    message = "Required scoring provenance is incomplete.",
    details = missing
  )
}

pair_module_row <- function(module, eligible, lifecycle, reason_code = NA_character_) {
  tibble::tibble(
    module = module,
    eligible = eligible,
    lifecycle = lifecycle,
    reason_code = reason_code
  )
}

pair_robustness_manifest <- function(expectations) {
  if (!length(expectations)) {
    return(tibble::tibble(
      condition_id = character(), expected_behavior = character(),
      expected_direction = character(), construct_review_status = character(),
      family_id = character()
    ))
  }
  rows <- lapply(expectations, function(x) {
    tibble::tibble(
      condition_id = x$condition_id,
      expected_behavior = x$expected_behavior,
      expected_direction = x$expected_direction,
      construct_review_status = x$construct_review_status,
      family_id = if (is.null(x$family_id)) NA_character_ else x$family_id
    )
  })
  out <- vctrs::vec_rbind(!!!rows)
  if (anyDuplicated(out$condition_id)) {
    pair_contract_error("Context robustness condition identifiers must be unique.", "robustness")
  }
  out[pair_row_order(out, "condition_id"), , drop = FALSE]
}

pair_validate_robustness_manifest <- function(context, conditions) {
  expected <- pair_robustness_manifest(context$robustness)
  if (!nrow(expected) || is.null(conditions) || !nrow(conditions)) {
    return(invisible(FALSE))
  }
  observed <- conditions[, names(expected), drop = FALSE]
  common <- intersect(expected$condition_id, observed$condition_id)
  for (condition_id in common) {
    lhs <- expected[expected$condition_id == condition_id, , drop = FALSE]
    rhs <- observed[observed$condition_id == condition_id, , drop = FALSE]
    mismatch <- vapply(setdiff(names(expected), "condition_id"), function(field) {
      identical(lhs[[field]][[1L]], rhs[[field]][[1L]]) == FALSE
    }, logical(1))
    if (any(mismatch)) {
      pair_abort(
        "robustness_expectation_conflict",
        "Context and conditions robustness expectations conflict.",
        condition_id = condition_id,
        fields = names(mismatch)[mismatch]
      )
    }
  }
  invisible(all(expected$condition_id %in% observed$condition_id) &&
    all(observed$condition_id %in% expected$condition_id))
}

pair_validate_criterion_manifest <- function(data, context) {
  if (is.null(data$criteria) || !nrow(data$criteria) ||
      is.null(context$external_criteria) || !length(context$external_criteria)) {
    return(invisible(FALSE))
  }
  specs <- context$external_criteria
  ids <- vapply(specs, `[[`, character(1), "criterion_id")
  if (anyDuplicated(ids)) {
    pair_contract_error("Criterion specification identifiers must be unique.", "external_criteria")
  }
  observed_ids <- unique(data$criteria$criterion_id)
  absent <- setdiff(observed_ids, ids)
  if (length(absent)) {
    pair_abort(
      "foreign_key_violation",
      "Canonical criterion observations do not resolve to context criterion specifications.",
      criterion_ids = absent
    )
  }
  selected <- pair_validate_criterion_selection(specs, observed_ids)
  for (spec in selected) {
    rows <- data$criteria[data$criteria$criterion_id == spec$criterion_id, , drop = FALSE]
    if (any(rows$unit != spec$unit)) {
      pair_abort(
        "criterion_unit_mismatch",
        "Criterion observation units disagree with the validated criterion specification.",
        criterion_id = spec$criterion_id,
        declared_unit = spec$unit,
        observed_units = unique(rows$unit)
      )
    }
    labels <- pair_scale_labels(rows$value)
    if (spec$scale$type == "continuous" && !is.numeric(rows$value)) {
      pair_abort("scale_value_mismatch", "Continuous criterion observations must be numeric.")
    }
    if (spec$scale$type != "continuous" && any(!is.na(labels) & !labels %in% spec$scale$categories)) {
      pair_abort(
        "scale_value_mismatch",
        "Criterion observations do not match the declared criterion scale.",
        criterion_id = spec$criterion_id
      )
    }
  }
  invisible(TRUE)
}

pair_block_row <- function(module, block_type, reason_code, detail) {
  tibble::tibble(
    module = module, block_type = block_type,
    reason_code = reason_code, detail = detail
  )
}

pair_build_eligibility <- function(data, context, pair_map) {
  eligible <- list()
  blocked <- list()
  add <- function(module, ok, lifecycle, type, code, detail) {
    eligible[[length(eligible) + 1L]] <<- pair_module_row(
      module, ok, lifecycle, if (ok) NA_character_ else code
    )
    if (!ok) blocked[[length(blocked) + 1L]] <<- pair_block_row(module, type, code, detail)
  }
  two_configs <- nrow(data$scoring_configs) >= 2L
  matched <- nrow(pair_map) > 0L
  for (module in c("agreement", "differences")) {
    ok <- two_configs && matched
    code <- if (!two_configs) "insufficient_scoring_configurations" else "no_matched_pairs"
    add(module, ok, "stable", "estimability", code, "Two configurations with matched scored responses are required.")
  }
  run_variation <- length(unique(data$ratings$run_id[!is.na(data$ratings$run_id)])) >= 2L
  config_identity <- data$scoring_configs[, intersect(
    c("source", "rater_id", "model_id", "prompt_id"), names(data$scoring_configs)
  )]
  replicated_config <- anyDuplicated(config_identity) > 0L
  named_condition_variation <- any(table(data$scoring_configs$source) >= 2L)
  add(
    "stability", run_variation || replicated_config || named_condition_variation, "stable", "contract",
    "repeated_measure_structure_missing",
    "Stability requires explicit repeated runs or replicated source/configuration identity."
  )
  has_conditions <- !is.null(data$conditions) && nrow(data$conditions) > 0L
  reviewed <- has_conditions && all(data$conditions$construct_review_status == "approved")
  context_expectations <- length(context$robustness) > 0L
  expectation_ids <- if (context_expectations) {
    unique(unlist(lapply(context$robustness, `[[`, "condition_id"), use.names = FALSE))
  } else character()
  linked_expectations <- has_conditions && context_expectations &&
    isTRUE(pair_validate_robustness_manifest(context, data$conditions))
  robust_ok <- has_conditions && reviewed && context_expectations && linked_expectations
  robust_code <- if (!has_conditions) "condition_table_missing" else
    if (!reviewed) "construct_review_missing" else
      if (!context_expectations) "robustness_contract_missing" else "robustness_condition_link_missing"
  add(
    "robustness", robust_ok, "stable", "contract", robust_code,
    "Robustness requires linked conditions, construct review, and context expectations."
  )
  has_criteria <- !is.null(data$criteria) && nrow(data$criteria) > 0L
  criteria_declared <- !is.null(context$external_criteria) && length(context$external_criteria) > 0L
  criterion_manifest_ok <- if (has_criteria && criteria_declared) {
    isTRUE(pair_validate_criterion_manifest(data, context))
  } else FALSE
  leakage_free <- criteria_declared && all(vapply(
    context$external_criteria,
    function(x) x$target_relation != "algebraic_derivative",
    logical(1)
  ))
  relation_ok <- has_criteria && criteria_declared && criterion_manifest_ok && leakage_free
  relation_code <- if (!has_criteria) "criterion_table_missing" else
    if (!criteria_declared) "external_criteria_missing" else
      if (!leakage_free) "criterion_target_leakage" else "aggregation_level_mismatch"
  add(
    "relations", relation_ok, "stable", "contract", relation_code,
    "Relations require canonical criterion data and a context declaration."
  )
  groups_declared <- !is.null(context$groups)
  privacy <- groups_declared && !is.null(context$groups$privacy)
  group_variables <- if (groups_declared) {
    vapply(context$groups$specs, `[[`, character(1), "variable")
  } else character()
  group_columns <- if (groups_declared && !is.null(data$persons)) {
    all(group_variables %in% names(data$persons))
  } else FALSE
  reference_levels <- if (group_columns) {
    all(vapply(context$groups$specs, function(spec) {
      spec$reference_level %in% as.character(data$persons[[spec$variable]])
    }, logical(1)))
  } else FALSE
  authorized <- groups_declared && all(vapply(
    context$groups$specs, `[[`, logical(1), "use_authorized"
  ))
  group_ok <- groups_declared && privacy && group_columns && reference_levels && authorized
  group_code <- if (!groups_declared) "group_contract_missing" else
    if (!privacy) "privacy_policy_required" else
      if (!authorized) "group_use_not_authorized" else
        if (!group_columns) "group_columns_missing" else "group_reference_level_missing"
  add(
    "groups", group_ok, "stable", "contract", group_code,
    "Group diagnostics require declared variables, persons-table columns, and disclosure policy."
  )
  decision_ok <- !is.null(context$decision_policy) &&
    (context$decision_policy$unit == "response" ||
      !is.null(context$decision_policy$aggregation) || !is.null(context$aggregation))
  decision_code <- if (is.null(context$decision_policy)) {
    "decision_policy_missing"
  } else {
    "decision_aggregation_missing"
  }
  add(
    "decisions", decision_ok, "stable", "contract", decision_code,
    "Decision concordance requires an explicit cut, boundary, and unit policy."
  )
  scale_ok <- context$scale$type == "continuous" ||
    (context$scale$type == "ordinal" && isTRUE(context$scale$equal_spacing))
  facets_ok <- length(context$facets) > 0L
  facet_locations <- if (facets_ok) lapply(context$facets, function(f) {
    .pair_canonical_table_order[vapply(.pair_canonical_table_order, function(tbl) {
      !is.null(data[[tbl]]) && f$name %in% names(data[[tbl]])
    }, logical(1))]
  }) else list()
  facet_columns <- facets_ok && all(lengths(facet_locations) > 0L)
  facet_levels_ok <- facet_columns && all(vapply(seq_along(context$facets), function(i) {
    facet <- context$facets[[i]]
    table <- facet_locations[[i]][[1L]]
    values <- data[[table]][[facet$name]]
    facet$role == "fixed" || length(unique(values[!is.na(values)])) >= 2L
  }, logical(1)))
  g_ok <- scale_ok && facets_ok && facet_columns && facet_levels_ok
  g_code <- if (!scale_ok) "gstudy_scale_ineligible" else
    if (!facets_ok) "facet_declaration_missing" else
      if (!facet_columns) "facet_data_missing" else "facet_connectivity_insufficient"
  add(
    "generalizability", g_ok, "experimental", "contract", g_code,
    "Experimental G-study requires an eligible scale and declared, observed facets."
  )
  list(
    eligible = vctrs::vec_rbind(!!!eligible),
    blocked = if (length(blocked)) vctrs::vec_rbind(!!!blocked) else tibble::tibble(
      module = character(), block_type = character(), reason_code = character(), detail = character()
    )
  )
}

pair_design_inventory <- function(data) {
  vctrs::vec_rbind(!!!lapply(.pair_canonical_table_order, function(table) {
    value <- data[[table]]
    tibble::tibble(
      table = table,
      present = !is.null(value),
      n_rows = as.integer(if (is.null(value)) 0L else nrow(value)),
      n_columns = as.integer(if (is.null(value)) 0L else ncol(value))
    )
  }))
}

pair_new_design <- function(fields, arguments) {
  id_payload <- list(
    design_schema_version = pair_contract_version("design_schema"),
    design_contract_version = pair_contract_version("design_contract"),
    data_fingerprint = fields$data_fingerprint,
    context_id = fields$context$context_id,
    arguments = arguments
  )
  fields$design_id <- paste0("design_", pair_fingerprint_object("PAIR-design", id_payload))
  fields$schema_version <- pair_contract_version("design_schema")
  fields <- fields[c("design_id", "schema_version", setdiff(names(fields), c("design_id", "schema_version")))]
  structure(fields, class = "pair_design")
}

#' Validate data and freeze the observable audit design
#'
#' @param data A [pair_data()] object, canonical bundle, or flat data frame.
#' @param context Optional complete [audit_context()] object. If omitted, a
#'   persistent incomplete CLI context is created and warned about.
#' @param scale Required when `context = NULL`; otherwise omitted or identical
#'   to `context$scale`.
#' @param mapping Explicit external-column to canonical-role mapping.
#' @param format Input shape. `"auto"` dispatches by object class/shape only.
#' @param response_id_policy Response-ID policy for flat input.
#' @param rating_id_policy Rating-ID policy for flat input.
#' @param duplicate_policy Fixed to `"error"` in v0.1.
#' @param strict Promote only the two frozen normalization warnings:
#'   unacknowledged numeric ID conversion and ordered-factor order mismatch.
#'
#' @return A `pair_design` object containing diagnostics and coarse module
#'   eligibility, but no evidence estimates.
#' @examples
#' vignette("getting-started", package = "PAIR")
#' @export
audit_design <- function(
  data,
  context = NULL,
  scale = NULL,
  mapping = NULL,
  format = c("auto", "bundle", "flat"),
  response_id_policy = c("require", "derive_person_item"),
  rating_id_policy = c("derive_from_keys", "require"),
  duplicate_policy = "error",
  strict = TRUE
) {
  format <- pair_match_arg(format, c("auto", "bundle", "flat"), "format")
  response_id_policy <- pair_match_arg(
    response_id_policy, c("require", "derive_person_item"), "response_id_policy"
  )
  rating_id_policy <- pair_match_arg(
    rating_id_policy, c("derive_from_keys", "require"), "rating_id_policy"
  )
  pair_assert_choice(duplicate_policy, "error", "duplicate_policy")
  pair_assert_flag(strict, "strict")
  if (is.null(context)) {
    if (!inherits(scale, "pair_scale_spec")) {
      pair_contract_error("{.arg scale} is required when {.arg context} is `NULL`.", "scale")
    }
    context <- pair_incomplete_context(scale)
  } else {
    if (!inherits(context, "pair_context")) {
      pair_contract_error("{.arg context} must be a {.cls pair_context} object.", "context")
    }
    if (!is.null(scale) && !identical(
      pair_canonical_bytes(scale), pair_canonical_bytes(context$scale)
    )) {
      pair_abort(
        "scale_metric_mismatch",
        "Explicit {.arg scale} must be identical to the context scale."
      )
    }
    scale <- context$scale
  }
  mapping_normalized <- pair_prepare_mapping(data, format, mapping)
  prepared <- pair_prepare_data(
    data, format, mapping_normalized, response_id_policy, rating_id_policy
  )
  semantic <- pair_validate_scale_data(prepared$data, scale)
  canonical <- semantic$data
  issues <- pair_bind_issues(
    canonical$issues,
    context$issues,
    semantic$issues,
    pair_source_missingness_issue(canonical),
    pair_provenance_issue(canonical, context)
  )
  pair_map <- pair_build_pair_map(canonical)
  structure <- pair_build_structure(canonical)
  eligibility <- pair_build_eligibility(canonical, context, pair_map)
  arguments <- list(
    format = prepared$format,
    mapping = mapping_normalized,
    response_id_policy = response_id_policy,
    rating_id_policy = rating_id_policy,
    duplicate_policy = duplicate_policy
  )
  out <- pair_new_design(
    list(
      data_fingerprint = canonical$fingerprint,
      context = context,
      pair_data = canonical,
      scale = scale,
      inventory = pair_design_inventory(canonical),
      pair_map = pair_map,
      coverage = pair_build_coverage(canonical),
      missingness = pair_build_missingness(canonical),
      structure = structure$structure,
      dependency = structure$dependency,
      eligible_modules = eligibility$eligible,
      blocked_modules = eligibility$blocked,
      issues = issues,
      normalization_log = unique(vctrs::vec_rbind(
        canonical$normalization_log,
        semantic$normalization_log
      )),
      arguments = arguments
    ),
    arguments
  )
  pair_signal_issues(issues, strict = strict)
  out
}

#' @export
print.pair_design <- function(x, ...) {
  cat("<pair_design>\n")
  cat("  id: ", x$design_id, "\n", sep = "")
  cat("  context: ", x$context$status, "\n", sep = "")
  cat("  eligible modules: ", sum(x$eligible_modules$eligible), "/", nrow(x$eligible_modules), "\n", sep = "")
  invisible(x)
}
