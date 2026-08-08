pair_contract_error <- function(message, field = NULL, code = "analysis_contract_violation") {
  message <- pair_format_condition_message(message, parent.frame())
  pair_abort(
    code,
    message,
    field = field
  )
}

pair_is_scalar_character <- function(x, allow_na = FALSE) {
  is.character(x) && length(x) == 1L &&
    (allow_na || !is.na(x)) && (is.na(x) || nzchar(x))
}

pair_assert_scalar_character <- function(x, name, allow_null = FALSE) {
  if (allow_null && is.null(x)) {
    return(invisible(x))
  }
  if (!pair_is_scalar_character(x)) {
    pair_contract_error(
      "{.arg {name}} must be one non-missing, non-empty character value.",
      field = name
    )
  }
  invisible(x)
}

pair_assert_flag <- function(x, name) {
  if (!is.logical(x) || length(x) != 1L || is.na(x)) {
    pair_contract_error("{.arg {name}} must be `TRUE` or `FALSE`.", field = name)
  }
  invisible(x)
}

pair_match_arg <- function(x, choices, name) {
  if (!is.character(x) || length(x) < 1L || anyNA(x)) {
    pair_contract_error("{.arg {name}} must be one of the documented values.", field = name)
  }
  if (length(x) > 1L && identical(x, choices)) {
    return(x[[1L]])
  }
  if (length(x) != 1L || !x %in% choices) {
    pair_contract_error(
      "{.arg {name}} must be one of {.or {.val {choices}}}.",
      field = name
    )
  }
  x
}

pair_assert_choice <- function(x, choices, name, allow_null = FALSE) {
  if (allow_null && is.null(x)) {
    return(invisible(x))
  }
  if (!pair_is_scalar_character(x) || !x %in% choices) {
    pair_contract_error(
      "{.arg {name}} must be one of {.or {.val {choices}}}.",
      field = name
    )
  }
  invisible(x)
}

pair_assert_number <- function(
  x,
  name,
  lower = -Inf,
  upper = Inf,
  lower_open = FALSE,
  upper_open = FALSE,
  allow_null = FALSE
) {
  if (allow_null && is.null(x)) {
    return(invisible(x))
  }
  valid <- is.numeric(x) && length(x) == 1L && !is.na(x) && is.finite(x)
  if (valid) {
    valid <- if (lower_open) x > lower else x >= lower
    valid <- valid && if (upper_open) x < upper else x <= upper
  }
  if (!valid) {
    pair_contract_error("{.arg {name}} is outside its documented numeric contract.", field = name)
  }
  invisible(x)
}

pair_assert_integerish <- function(x, name, lower = 1L) {
  pair_assert_number(x, name, lower = lower)
  if (x != floor(x)) {
    pair_contract_error("{.arg {name}} must be integer-valued.", field = name)
  }
  invisible(x)
}

pair_new_spec <- function(fields, class) {
  fields$schema_version <- pair_contract_version("spec_schema")
  fields <- fields[c("schema_version", setdiff(names(fields), "schema_version"))]
  structure(fields, class = c(class, "pair_spec"))
}

pair_is_inert_value <- function(x, depth = 0L) {
  if (depth > 100L || is.function(x) || is.environment(x) ||
      inherits(x, "formula") || typeof(x) == "externalptr") {
    return(FALSE)
  }
  if (is.null(x) || is.atomic(x) || inherits(x, c("Date", "POSIXt"))) {
    return(TRUE)
  }
  if (is.data.frame(x)) {
    return(all(vapply(x, pair_is_inert_value, logical(1), depth = depth + 1L)))
  }
  if (is.list(x)) {
    return(all(vapply(x, pair_is_inert_value, logical(1), depth = depth + 1L)))
  }
  FALSE
}

pair_validate_metadata <- function(x, name = "metadata") {
  if (!is.list(x) || !pair_is_inert_value(x)) {
    pair_abort(
      "invalid_metadata",
      "{.arg {name}} must be an inert, JSON-like named list.",
      field = name
    )
  }
  if (length(x) && (is.null(names(x)) || anyNA(names(x)) || any(!nzchar(names(x))))) {
    pair_abort(
      "invalid_metadata",
      "{.arg {name}} must use non-empty names at its top level.",
      field = name
    )
  }
  invisible(x)
}

pair_as_spec_list <- function(x, class, name, allow_null = FALSE) {
  if (allow_null && is.null(x)) {
    return(NULL)
  }
  if (inherits(x, class)) {
    return(x)
  }
  if (is.list(x) && length(x) && all(vapply(x, inherits, logical(1), what = class))) {
    return(x)
  }
  pair_contract_error("{.arg {name}} must contain validated {.cls {class}} object(s).", field = name)
}

pair_issue_table <- function() {
  tibble::tibble(
    severity = character(), code = character(), stage = character(),
    module = character(), table = character(), column = character(),
    entity_ids = list(), n_affected = integer(), message = character(),
    hint = character(), details = list()
  )
}

pair_issue <- function(
  code,
  stage,
  severity = NULL,
  module = NA_character_,
  table = NA_character_,
  column = NA_character_,
  entity_ids = character(),
  message,
  hint = NA_character_,
  details = list()
) {
  pair_assert_condition_code(code)
  if (is.null(severity)) {
    severity <- .pair_condition_registry$default_severity[
      match(code, .pair_condition_registry$code)
    ]
  }
  tibble::tibble(
    severity = severity,
    code = code,
    stage = stage,
    module = module,
    table = table,
    column = column,
    entity_ids = list(as.character(entity_ids)),
    n_affected = as.integer(length(entity_ids)),
    message = message,
    hint = hint,
    details = list(details)
  )
}

pair_bind_issues <- function(...) {
  values <- list(...)
  values <- values[vapply(values, nrow, integer(1)) > 0L]
  if (!length(values)) {
    return(pair_issue_table())
  }
  unique(vctrs::vec_rbind(!!!values))
}

pair_signal_issue <- function(issue, strict = FALSE) {
  code <- issue$code[[1L]]
  severity <- issue$severity[[1L]]
  if (strict && code %in% pair_strict_condition_codes()) {
    pair_abort(code, issue$message[[1L]], issue = issue)
  }
  if (identical(severity, "warning")) {
    pair_warn(code, issue$message[[1L]], issue = issue)
  }
  invisible(issue)
}

pair_signal_issues <- function(issues, strict = FALSE) {
  if (!nrow(issues)) {
    return(invisible(issues))
  }
  key <- paste(issues$code, issues$stage, issues$table, issues$column, sep = "\r")
  for (i in which(!duplicated(key))) {
    pair_signal_issue(issues[i, , drop = FALSE], strict = strict)
  }
  invisible(issues)
}
