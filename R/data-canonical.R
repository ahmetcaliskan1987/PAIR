pair_table_status_input <- function(data) {
  table_status <- attr(data, "pair_field_status", exact = TRUE)
  if (is.null(table_status)) {
    table_status <- list()
  } else if (is.data.frame(table_status)) {
    table_status <- as.list(table_status)
  }
  if (!is.list(table_status)) {
    pair_abort(
      "invalid_not_applicable",
      "The `pair_field_status` table attribute must be a named list or data frame."
    )
  }
  table_status
}

pair_numeric_id_acknowledged <- function(data, column) {
  table_ack <- attr(data, "pair_numeric_id_acknowledged", exact = TRUE)
  vector_ack <- attr(data[[column]], "pair_numeric_id_acknowledged", exact = TRUE)
  isTRUE(vector_ack) || (!is.null(table_ack) && column %in% as.character(table_ack))
}

pair_status_vector <- function(data, column, values, table_status) {
  status <- ifelse(is.na(values), "missing", "observed")
  declared <- table_status[[column]]
  if (is.null(declared)) {
    declared <- attr(data[[column]], "pair_field_status", exact = TRUE)
  }
  if (!is.null(declared)) {
    if (!is.character(declared) || length(declared) != length(values) || anyNA(declared) ||
        any(!declared %in% .pair_canonical_allowed_values$field_status)) {
      pair_abort(
        "invalid_not_applicable",
        "Field status for {.field {column}} must use observed/missing/not_applicable once per row.",
        column = column
      )
    }
    status <- declared
  }
  invalid_observed <- status == "observed" & is.na(values)
  invalid_absent <- status %in% c("missing", "not_applicable") & !is.na(values)
  if (any(invalid_observed | invalid_absent)) {
    pair_abort(
      "invalid_not_applicable",
      "Field status and value presence disagree for {.field {column}}.",
      column = column,
      rows = which(invalid_observed | invalid_absent)
    )
  }
  status
}

pair_empty_column <- function(type, n) {
  if (type %in% c("score", "value")) {
    if (is.logical(x) && all(is.na(x))) {
      x <- rep(NA_real_, length(x))
    }
    return(rep(NA_real_, n))
  }
  if (type == "character_or_datetime") {
    return(rep(NA_character_, n))
  }
  proto <- pair_type_prototype(type)
  vctrs::vec_init(proto, n)
}

pair_as_character_field <- function(x, table, column) {
  if (is.factor(x)) {
    x <- as.character(x)
  }
  if (!is.character(x)) {
    pair_abort(
      "schema_type_mismatch",
      "{.field {table}${column}} must be character.",
      table = table,
      column = column
    )
  }
  enc2utf8(x)
}

pair_as_numeric_field <- function(x, table, column) {
  if (!is.numeric(x)) {
    pair_abort(
      "schema_type_mismatch",
      "{.field {table}${column}} must be numeric.",
      table = table,
      column = column
    )
  }
  as.double(x)
}

pair_as_id_field <- function(x, data, table, column) {
  issue <- pair_issue_table()
  if (is.factor(x)) {
    x <- as.character(x)
  }
  if (is.numeric(x)) {
    if (any(!is.na(x) & (!is.finite(x) | x != floor(x)))) {
      pair_abort(
        "schema_type_mismatch",
        "Numeric IDs in {.field {table}${column}} must be finite integers.",
        table = table,
        column = column
      )
    }
    converted <- ifelse(
      is.na(x),
      NA_character_,
      format(x, scientific = FALSE, trim = TRUE, digits = 22L)
    )
    if (anyDuplicated(converted[!is.na(converted)]) > 0L &&
        anyDuplicated(x[!is.na(x)]) == 0L) {
      pair_abort(
        "id_coercion_collision",
        "Numeric-to-character conversion collided in {.field {table}${column}}.",
        table = table,
        column = column
      )
    }
    if (!pair_numeric_id_acknowledged(data, column)) {
      issue <- pair_issue(
        "id_numeric_coercion_unacknowledged",
        "normalization",
        table = table,
        column = column,
        entity_ids = which(!is.na(x)),
        message = paste0(
          "Numeric IDs in `", table, "$", column, "` were converted to character; ",
          "leading zeroes already lost upstream cannot be recovered."
        ),
        hint = "Supply character IDs or explicitly acknowledge numeric ID semantics."
      )
    }
    return(list(value = enc2utf8(converted), issue = issue))
  }
  if (!is.character(x)) {
    pair_abort(
      "schema_type_mismatch",
      "IDs in {.field {table}${column}} must be character or integer-valued numeric.",
      table = table,
      column = column
    )
  }
  list(value = enc2utf8(x), issue = issue)
}

pair_parse_datetime <- function(x, table, column) {
  issues <- pair_issue_table()
  original_tz <- NULL
  if (inherits(x, "POSIXlt")) {
    x <- as.POSIXct(x)
  }
  if (inherits(x, "POSIXct")) {
    original_tz <- pair_posix_timezone(x)
    if (!nzchar(original_tz)) {
      issues <- pair_issue(
        "timestamp_timezone_unspecified", "normalization",
        table = table, column = column,
        message = paste0("Timezone was unspecified for `", table, "$", column, "`.")
      )
    }
    out <- as.POSIXct(as.double(x), origin = "1970-01-01", tz = "UTC")
    return(list(value = out, timezone = original_tz, issues = issues))
  }
  if (!is.character(x)) {
    pair_abort(
      "schema_type_mismatch",
      "{.field {table}${column}} must be POSIXct or ISO-8601 character data.",
      table = table,
      column = column
    )
  }
  has_zone <- is.na(x) | grepl("(Z|[+-][0-9]{2}:[0-9]{2})$", x)
  if (any(!has_zone)) {
    issues <- pair_issue(
      "timestamp_timezone_unspecified", "normalization",
      table = table, column = column,
      entity_ids = which(!has_zone),
      message = paste0("Timezone was unspecified for some `", table, "$", column, "` values.")
    )
  }
  parse_one <- function(value) {
    if (is.na(value)) {
      return(as.POSIXct(NA, tz = "UTC"))
    }
    normalized <- sub("Z$", "+0000", value)
    normalized <- sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", normalized)
    formats <- c("%Y-%m-%dT%H:%M:%OS%z", "%Y-%m-%d %H:%M:%OS%z")
    if (!grepl("[+-][0-9]{4}$", normalized)) {
      formats <- c("%Y-%m-%dT%H:%M:%OS", "%Y-%m-%d %H:%M:%OS")
    }
    parsed <- as.POSIXct(NA, tz = "UTC")
    for (fmt in formats) {
      parsed <- as.POSIXct(strptime(normalized, format = fmt, tz = "UTC"))
      if (!is.na(parsed)) break
    }
    parsed
  }
  out <- do.call(c, lapply(x, parse_one))
  class(out) <- c("POSIXct", "POSIXt")
  attr(out, "tzone") <- "UTC"
  invalid <- !is.na(x) & is.na(out)
  if (any(invalid)) {
    pair_abort(
      "invalid_timestamp",
      "Some values in {.field {table}${column}} are not valid ISO-8601 timestamps.",
      table = table,
      column = column,
      rows = which(invalid)
    )
  }
  list(
    value = out,
    timezone = if (all(has_zone)) "encoded_per_value" else "unspecified_assumed_UTC",
    issues = issues
  )
}

pair_normalize_column <- function(x, type, data, table, column) {
  if (type == "character" && grepl("(^|_)id$", column)) {
    id <- pair_as_id_field(x, data, table, column)
    return(list(value = id$value, issues = id$issue, timezone = NULL))
  }
  if (type == "character") {
    return(list(
      value = pair_as_character_field(x, table, column),
      issues = pair_issue_table(), timezone = NULL
    ))
  }
  if (type == "double") {
    return(list(
      value = pair_as_numeric_field(x, table, column),
      issues = pair_issue_table(), timezone = NULL
    ))
  }
  if (type == "datetime") {
    return(pair_parse_datetime(x, table, column))
  }
  if (type == "character_or_datetime") {
    if (inherits(x, c("POSIXct", "POSIXlt"))) {
      return(pair_parse_datetime(x, table, column))
    }
    return(list(
      value = pair_as_character_field(x, table, column),
      issues = pair_issue_table(), timezone = NULL
    ))
  }
  if (type %in% c("score", "value")) {
    if (is.ordered(x)) {
      return(list(value = x, issues = pair_issue_table(), timezone = NULL))
    }
    if (is.factor(x)) {
      return(list(value = as.character(x), issues = pair_issue_table(), timezone = NULL))
    }
    if (!is.atomic(x) || is.complex(x) || is.raw(x)) {
      pair_abort(
        "schema_type_mismatch",
        "{.field {table}${column}} has an unsupported score/value type.",
        table = table,
        column = column
      )
    }
    if (is.numeric(x)) x <- as.double(x)
    if (is.character(x)) x <- enc2utf8(x)
    return(list(value = x, issues = pair_issue_table(), timezone = NULL))
  }
  pair_contract_error("Unknown canonical schema type.")
}

pair_row_order <- function(data, keys) {
  if (!nrow(data)) {
    return(integer())
  }
  components <- lapply(keys, function(key) {
    x <- data[[key]]
    vapply(seq_len(nrow(data)), function(i) {
      paste(sprintf("%02x", as.integer(pair_canonical_bytes(x[i]))), collapse = "")
    }, character(1))
  })
  do.call(order, c(components, list(method = "radix", na.last = TRUE)))
}

pair_duplicate_key <- function(data, keys) {
  encoded <- lapply(keys, function(key) {
    x <- data[[key]]
    vapply(seq_len(nrow(data)), function(i) {
      paste(sprintf("%02x", as.integer(pair_canonical_bytes(x[i]))), collapse = "")
    }, character(1))
  })
  duplicated(do.call(paste, c(encoded, sep = "\r")))
}

pair_normalize_table <- function(data, table) {
  if (!is.data.frame(data)) {
    pair_abort(
      "schema_type_mismatch",
      "Canonical table {.val {table}} must be a data frame.",
      table = table
    )
  }
  spec <- .pair_canonical_tables[[table]]
  missing_required <- setdiff(spec$required, names(data))
  if (length(missing_required)) {
    pair_abort(
      "schema_missing_column",
      "Canonical table {.val {table}} is missing required columns: {missing_required}.",
      table = table,
      columns = missing_required
    )
  }
  unknown <- setdiff(names(data), names(spec$columns))
  if (length(unknown) && !isTRUE(spec$extension_columns)) {
    pair_abort(
      "analysis_contract_violation",
      "Canonical table {.val {table}} contains unsupported extension columns: {unknown}.",
      table = table,
      columns = unknown
    )
  }
  table_status <- pair_table_status_input(data)
  input_timezones <- attr(data, "pair_original_timezones", exact = TRUE)
  if (is.null(input_timezones)) input_timezones <- list()
  n <- nrow(data)
  core_names <- names(spec$columns)
  extension_names <- if (isTRUE(spec$extension_columns)) {
    pair_ordered_names(setdiff(names(data), core_names))
  } else {
    character()
  }
  out <- list()
  status_out <- list()
  timezone_out <- list()
  issues <- pair_issue_table()
  normalization_log <- tibble::tibble(
    code = character(), table = character(), column = character(),
    n_affected = integer(), detail = character()
  )
  for (column in c(core_names, extension_names)) {
    if (!column %in% names(data)) {
      value <- pair_empty_column(spec$columns[[column]], n)
      status <- rep("missing", n)
      if (table == "scoring_configs" && column %in% c(
        "provider", "model_id", "model_version", "interface", "prompt_id",
        "prompt_version", "temperature", "top_p", "retry_policy", "parsing_policy",
        "fallback_policy"
      ) && "source" %in% names(data)) {
        status[data$source == "human" & !is.na(data$source)] <- "not_applicable"
      }
      out[[column]] <- value
      status_out[[column]] <- status
      if (spec$columns[[column]] == "datetime") timezone_out[[column]] <- ""
      next
    }
    type <- if (column %in% core_names) spec$columns[[column]] else {
      if (inherits(data[[column]], c("POSIXct", "POSIXlt"))) "datetime" else
        if (is.numeric(data[[column]])) "double" else "character"
    }
    normalized <- pair_normalize_column(data[[column]], type, data, table, column)
    out[[column]] <- normalized$value
    status_out[[column]] <- pair_status_vector(data, column, normalized$value, table_status)
    declared_status <- !is.null(table_status[[column]]) ||
      !is.null(attr(data[[column]], "pair_field_status", exact = TRUE))
    if (!declared_status && table == "scoring_configs" && column %in% c(
      "provider", "model_id", "model_version", "interface", "prompt_id",
      "prompt_version", "temperature", "top_p", "retry_policy", "parsing_policy",
      "fallback_policy"
    ) && "source" %in% names(out)) {
      human_absent <- out$source == "human" & is.na(normalized$value)
      status_out[[column]][human_absent] <- "not_applicable"
    }
    if (column %in% names(input_timezones)) {
      timezone_out[[column]] <- input_timezones[[column]]
    } else if (!is.null(normalized$timezone)) {
      timezone_out[[column]] <- normalized$timezone
    }
    issues <- pair_bind_issues(issues, normalized$issues)
    if (nrow(normalized$issues)) {
      normalization_log <- vctrs::vec_rbind(
        normalization_log,
        tibble::tibble(
          code = normalized$issues$code,
          table = table,
          column = column,
          n_affected = normalized$issues$n_affected,
          detail = normalized$issues$message
        )
      )
    }
  }
  out <- tibble::as_tibble(out)
  id_columns <- intersect(
    c(spec$primary_key, names(out)[grepl("(^|_)id$", names(out))]),
    names(out)
  )
  for (column in id_columns) {
    if (column %in% spec$required && anyNA(out[[column]])) {
      pair_abort(
        "schema_type_mismatch",
        "Required identifier {.field {table}${column}} cannot be missing.",
        table = table,
        column = column
      )
    }
  }
  duplicate <- pair_duplicate_key(out, spec$primary_key)
  if (any(duplicate)) {
    code <- if (table == "ratings") {
      "duplicate_rating"
    } else if (table == "rating_conditions") {
      "duplicate_rating_condition_mapping"
    } else {
      "analysis_contract_violation"
    }
    pair_abort(
      code,
      "Duplicate primary key detected in canonical table {.val {table}}.",
      table = table,
      columns = spec$primary_key,
      rows = which(duplicate)
    )
  }
  ord <- pair_row_order(out, spec$primary_key)
  out <- out[ord, , drop = FALSE]
  status_out <- lapply(status_out, function(x) x[ord])
  attr(out, "pair_field_status") <- status_out
  attr(out, "pair_original_timezones") <- timezone_out
  list(table = out, issues = issues, normalization_log = normalization_log)
}

pair_ordered_names <- function(x) {
  if (!length(x)) character() else x[pair_order_utf8(x)]
}

pair_validate_foreign_keys <- function(tables) {
  for (i in seq_len(nrow(.pair_canonical_foreign_keys))) {
    fk <- .pair_canonical_foreign_keys[i, ]
    child <- tables[[fk$table]]
    parent <- tables[[fk$parent_table]]
    if (is.null(child)) next
    if (is.null(parent)) {
      if (isTRUE(fk$parent_table_optional)) next
      pair_abort(
        "schema_missing_table",
        "Canonical parent table {.val {fk$parent_table}} is required by {.val {fk$table}}.",
        table = fk$table,
        parent_table = fk$parent_table
      )
    }
    child_values <- child[[fk$column]]
    invalid <- !is.na(child_values) & !child_values %in% parent[[fk$parent_column]]
    if (any(invalid)) {
      pair_abort(
        "foreign_key_violation",
        "Foreign-key violation from {.field {fk$table}${fk$column}} to {.field {fk$parent_table}${fk$parent_column}}.",
        table = fk$table,
        column = fk$column,
        parent_table = fk$parent_table,
        rows = which(invalid)
      )
    }
  }
  invisible(tables)
}

pair_validate_table_semantics <- function(tables) {
  ratings <- tables$ratings
  if (any(!ratings$rating_status %in% .pair_canonical_allowed_values$rating_status)) {
    pair_abort(
      "analysis_contract_violation",
      "Unknown value in {.field ratings$rating_status}.",
      values = unique(ratings$rating_status[!ratings$rating_status %in%
        .pair_canonical_allowed_values$rating_status])
    )
  }
  invalid_score <- (ratings$rating_status == "scored" & is.na(ratings$score)) |
    (ratings$rating_status != "scored" & !is.na(ratings$score))
  if (any(invalid_score)) {
    pair_abort(
      "rating_status_score_mismatch",
      "Scored ratings require a score; non-scored ratings require a missing score.",
      rows = which(invalid_score)
    )
  }
  cell_keys <- c("response_id", "scoring_config_id", "run_id", "batch_id", "time_id")
  duplicate_cells <- pair_duplicate_key(ratings, cell_keys)
  if (any(duplicate_cells)) {
    pair_abort(
      "duplicate_rating",
      "Duplicate response/configuration/run rating cell detected.",
      rows = which(duplicate_cells),
      columns = cell_keys
    )
  }
  excluded_without_reason <- ratings$rating_status == "excluded" &
    (is.na(ratings$exclusion_reason) | !nzchar(ratings$exclusion_reason))
  if (any(excluded_without_reason)) {
    pair_abort(
      "analysis_contract_violation",
      "Excluded ratings require {.field exclusion_reason}.",
      rows = which(excluded_without_reason)
    )
  }
  configs <- tables$scoring_configs
  if (any(!configs$source %in% .pair_canonical_allowed_values$source)) {
    pair_abort("analysis_contract_violation", "Unknown scoring-config source.")
  }
  if (any(!configs$score_origin %in% .pair_canonical_allowed_values$score_origin)) {
    pair_abort("analysis_contract_violation", "Unknown scoring-config score origin.")
  }
  computed <- configs$score_origin == "pair_computed_aggregation"
  if (any(computed & (is.na(configs$aggregation_policy) | !nzchar(configs$aggregation_policy)))) {
    pair_abort(
      "invalid_reference_provenance",
      "PAIR-computed aggregation configs require an explicit aggregation policy.",
      rows = which(computed & (is.na(configs$aggregation_policy) | !nzchar(configs$aggregation_policy)))
    )
  }
  external <- configs$score_origin %in% c("external_consensus", "external_adjudication")
  invalid_external <- external & (
    is.na(configs$construction_process_id) |
      is.na(configs$construction_protocol_version)
  )
  if (any(invalid_external)) {
    pair_abort(
      "invalid_reference_provenance",
      "External consensus/adjudication scoring configs require construction process and protocol provenance.",
      rows = which(invalid_external)
    )
  }
  criteria <- tables$criteria
  if (!is.null(criteria)) {
    if (any(!criteria$unit %in% .pair_canonical_allowed_values$criterion_unit)) {
      pair_abort("analysis_contract_violation", "Criterion unit must be `person` or `response`.")
    }
    valid_ids <- ifelse(
      criteria$unit == "person",
      criteria$unit_id %in% tables$responses$person_id,
      criteria$unit_id %in% tables$responses$response_id
    )
    if (any(!valid_ids)) {
      pair_abort(
        "foreign_key_violation",
        "Criterion unit IDs do not resolve to canonical persons/responses.",
        rows = which(!valid_ids)
      )
    }
  }
  conditions <- tables$conditions
  if (!is.null(conditions)) {
    if (any(!conditions$expected_behavior %in% .pair_canonical_allowed_values$expected_behavior) ||
        any(!conditions$expected_direction %in% .pair_canonical_allowed_values$expected_direction)) {
      pair_abort("analysis_contract_violation", "Unknown robustness expectation value.")
    }
    if (any(!conditions$construct_review_status %in%
            .pair_canonical_allowed_values$construct_review_status)) {
      pair_abort(
        "analysis_contract_violation",
        "Construct review status must be approved, rejected, or not_reviewed.",
        values = unique(conditions$construct_review_status[
          !conditions$construct_review_status %in%
            .pair_canonical_allowed_values$construct_review_status
        ])
      )
    }
    invalid_direction <- conditions$expected_behavior == "invariant" &
      conditions$expected_direction != "not_applicable"
    if (any(invalid_direction)) {
      pair_abort(
        "analysis_contract_violation",
        "Invariant conditions require `expected_direction = \"not_applicable\"`.",
        rows = which(invalid_direction)
      )
    }
    invalid_change <- conditions$expected_behavior == "change" &
      conditions$expected_direction == "not_applicable"
    if (any(invalid_change)) {
      pair_abort(
        "analysis_contract_violation",
        "Change conditions require higher, lower, or either direction.",
        rows = which(invalid_change)
      )
    }
  }
  scoring_conditions <- tables$scoring_conditions
  if (!is.null(scoring_conditions)) {
    invalid_label <- is.na(scoring_conditions$condition_label) |
      !nzchar(trimws(scoring_conditions$condition_label))
    if (any(invalid_label)) {
      pair_abort(
        "analysis_contract_violation",
        "Scoring-condition labels must be non-missing, non-empty human-readable labels.",
        table = "scoring_conditions",
        column = "condition_label",
        rows = which(invalid_label)
      )
    }
  }
  invisible(tables)
}

pair_table_fingerprint_payload <- function(table) {
  if (is.null(table)) return(NULL)
  list(
    columns = names(table),
    values = unclass(table),
    field_status = attr(table, "pair_field_status", exact = TRUE),
    original_timezones = attr(table, "pair_original_timezones", exact = TRUE)
  )
}

pair_data_fingerprint <- function(tables) {
  payload <- lapply(.pair_canonical_table_order, function(name) {
    pair_table_fingerprint_payload(tables[[name]])
  })
  names(payload) <- .pair_canonical_table_order
  pair_fingerprint_object(
    "PAIR-data",
    list(
      schema_version = pair_contract_version("canonical_schema"),
      canonicalization_version = pair_contract_version("canonicalization"),
      tables = payload
    )
  )
}

pair_construct_data <- function(
  responses,
  ratings,
  scoring_configs,
  persons = NULL,
  items = NULL,
  criteria = NULL,
  conditions = NULL,
  scoring_conditions = NULL,
  rating_conditions = NULL,
  signal = TRUE
) {
  supplied <- list(
    responses = responses, ratings = ratings, scoring_configs = scoring_configs,
    persons = persons, items = items, criteria = criteria, conditions = conditions,
    scoring_conditions = scoring_conditions, rating_conditions = rating_conditions
  )
  tables <- stats::setNames(vector("list", length(.pair_canonical_table_order)), .pair_canonical_table_order)
  issues <- pair_issue_table()
  normalization_log <- tibble::tibble(
    code = character(), table = character(), column = character(),
    n_affected = integer(), detail = character()
  )
  for (table in .pair_canonical_table_order) {
    if (is.null(supplied[[table]])) next
    normalized <- pair_normalize_table(supplied[[table]], table)
    tables[[table]] <- normalized$table
    issues <- pair_bind_issues(issues, normalized$issues)
    normalization_log <- vctrs::vec_rbind(normalization_log, normalized$normalization_log)
  }
  pair_validate_foreign_keys(tables)
  pair_validate_table_semantics(tables)
  fingerprint <- pair_data_fingerprint(tables)
  out <- c(
    list(
      schema_version = pair_contract_version("canonical_schema"),
      canonicalization_version = pair_contract_version("canonicalization"),
      fingerprint = fingerprint
    ),
    tables,
    list(normalization_log = normalization_log, issues = issues)
  )
  out <- structure(out, class = "pair_data")
  if (signal) pair_signal_issues(issues, strict = FALSE)
  out
}

#' Construct canonical relational PAIR data
#'
#' @param responses,ratings,scoring_configs Required canonical tables.
#' @param persons,items,criteria,conditions Optional canonical tables.
#' @param scoring_conditions Optional scoring-protocol condition dictionary.
#' @param rating_conditions Optional one-to-zero-or-one mapping from ratings to
#'   scoring-protocol conditions.
#'
#' @details
#' Numeric identifiers are converted deterministically to character and emit a
#' stable warning because already-lost leading zeroes cannot be reconstructed.
#' Character identifiers such as `"001"` are preserved exactly. Advanced data
#' importers may explicitly acknowledge numeric ID semantics using the
#' `pair_numeric_id_acknowledged` column or table attribute. A table-level
#' `pair_field_status` attribute may provide per-column `observed`, `missing`,
#' or `not_applicable` tags; tags are included in the fingerprint.
#'
#' @return A canonical, deterministically ordered `pair_data` object.
#' @examples
#' responses <- data.frame(response_id = "r1", person_id = "p1", item_id = "i1")
#' ratings <- data.frame(
#'   rating_id = c("a1", "h1"), response_id = "r1",
#'   scoring_config_id = c("ai", "human"), score = c(1, 1),
#'   rating_status = "scored"
#' )
#' scoring_configs <- data.frame(
#'   scoring_config_id = c("ai", "human"), source = c("ai", "human"),
#'   rater_id = c("model", "teacher"), model_id = c("m1", NA),
#'   prompt_id = c("p1", NA), score_origin = "individual_rating"
#' )
#' pair_data(responses, ratings, scoring_configs)
#' @export
pair_data <- function(
  responses,
  ratings,
  scoring_configs,
  persons = NULL,
  items = NULL,
  criteria = NULL,
  conditions = NULL,
  scoring_conditions = NULL,
  rating_conditions = NULL
) {
  pair_construct_data(
    responses = responses,
    ratings = ratings,
    scoring_configs = scoring_configs,
    persons = persons,
    items = items,
    criteria = criteria,
    conditions = conditions,
    scoring_conditions = scoring_conditions,
    rating_conditions = rating_conditions,
    signal = TRUE
  )
}

#' @export
print.pair_data <- function(x, ...) {
  counts <- vapply(.pair_canonical_table_order, function(name) {
    table <- x[[name]]
    if (is.null(table)) 0L else nrow(table)
  }, integer(1))
  cat("<pair_data> ", x$fingerprint, "\n", sep = "")
  cat("  rows: ", paste(names(counts), counts, sep = "=", collapse = ", "), "\n", sep = "")
  invisible(x)
}
