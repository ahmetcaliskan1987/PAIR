.pair_canonical_table_order <- c(
  "responses",
  "ratings",
  "scoring_configs",
  "persons",
  "items",
  "criteria",
  "conditions",
  "scoring_conditions",
  "rating_conditions"
)

.pair_canonical_tables <- list(
  responses = list(
    columns = c(
      response_id = "character",
      person_id = "character",
      item_id = "character",
      form_id = "character",
      task_id = "character"
    ),
    required = c("response_id", "person_id", "item_id"),
    primary_key = "response_id",
    extension_columns = FALSE
  ),
  ratings = list(
    columns = c(
      rating_id = "character",
      response_id = "character",
      scoring_config_id = "character",
      score = "score",
      rating_status = "character",
      run_id = "character",
      batch_id = "character",
      time_id = "character_or_datetime",
      exclusion_reason = "character"
    ),
    required = c(
      "rating_id",
      "response_id",
      "scoring_config_id",
      "score",
      "rating_status"
    ),
    primary_key = "rating_id",
    extension_columns = FALSE
  ),
  scoring_configs = list(
    columns = c(
      scoring_config_id = "character",
      source = "character",
      rater_id = "character",
      provider = "character",
      model_id = "character",
      model_version = "character",
      interface = "character",
      prompt_id = "character",
      prompt_version = "character",
      rubric_id = "character",
      rubric_version = "character",
      temperature = "double",
      top_p = "double",
      seed = "character",
      retry_policy = "character",
      parsing_policy = "character",
      fallback_policy = "character",
      aggregation_policy = "character",
      scored_at = "datetime",
      batch_id = "character",
      preprocessing_version = "character",
      score_origin = "character",
      construction_process_id = "character",
      construction_protocol_version = "character"
    ),
    required = c(
      "scoring_config_id",
      "source",
      "rater_id",
      "score_origin"
    ),
    primary_key = "scoring_config_id",
    extension_columns = FALSE
  ),
  persons = list(
    columns = c(person_id = "character"),
    required = "person_id",
    primary_key = "person_id",
    extension_columns = TRUE
  ),
  items = list(
    columns = c(
      item_id = "character",
      form_id = "character",
      domain_id = "character",
      task_id = "character"
    ),
    required = "item_id",
    primary_key = "item_id",
    extension_columns = TRUE
  ),
  criteria = list(
    columns = c(
      criterion_id = "character",
      unit = "character",
      unit_id = "character",
      value = "value",
      time_id = "character_or_datetime"
    ),
    required = c("criterion_id", "unit", "unit_id", "value"),
    primary_key = c("criterion_id", "unit", "unit_id", "time_id"),
    extension_columns = FALSE
  ),
  conditions = list(
    columns = c(
      condition_id = "character",
      original_response_id = "character",
      perturbed_response_id = "character",
      perturbation_type = "character",
      expected_behavior = "character",
      expected_direction = "character",
      construct_review_status = "character",
      family_id = "character"
    ),
    required = c(
      "condition_id",
      "original_response_id",
      "perturbed_response_id",
      "perturbation_type",
      "expected_behavior",
      "expected_direction",
      "construct_review_status",
      "family_id"
    ),
    primary_key = "condition_id",
    extension_columns = FALSE
  ),
  scoring_conditions = list(
    columns = c(
      condition_id = "character",
      condition_label = "character"
    ),
    required = c("condition_id", "condition_label"),
    primary_key = "condition_id",
    extension_columns = FALSE
  ),
  rating_conditions = list(
    columns = c(
      rating_id = "character",
      condition_id = "character"
    ),
    required = c("rating_id", "condition_id"),
    primary_key = "rating_id",
    extension_columns = FALSE
  )
)

.pair_canonical_foreign_keys <- tibble::tibble(
  table = c(
    "ratings",
    "ratings",
    "responses",
    "responses",
    "conditions",
    "conditions",
    "rating_conditions",
    "rating_conditions"
  ),
  column = c(
    "response_id",
    "scoring_config_id",
    "person_id",
    "item_id",
    "original_response_id",
    "perturbed_response_id",
    "rating_id",
    "condition_id"
  ),
  parent_table = c(
    "responses",
    "scoring_configs",
    "persons",
    "items",
    "responses",
    "responses",
    "ratings",
    "scoring_conditions"
  ),
  parent_column = c(
    "response_id",
    "scoring_config_id",
    "person_id",
    "item_id",
    "response_id",
    "response_id",
    "rating_id",
    "condition_id"
  ),
  parent_table_optional = c(FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
)

.pair_canonical_allowed_values <- list(
  rating_status = c(
    "scored",
    "unscored",
    "parse_failure",
    "provider_failure",
    "excluded"
  ),
  source = c("human", "ai"),
  score_origin = c(
    "individual_rating",
    "pair_computed_aggregation",
    "external_consensus",
    "external_adjudication"
  ),
  criterion_unit = c("person", "response"),
  expected_behavior = c("invariant", "change"),
  expected_direction = c("higher", "lower", "either", "not_applicable"),
  construct_review_status = c("approved", "rejected", "not_reviewed"),
  field_status = c("observed", "missing", "not_applicable")
)

pair_type_prototype <- function(type) {
  switch(
    type,
    character = character(),
    double = double(),
    integer = integer(),
    logical = logical(),
    datetime = as.POSIXct(character(), tz = "UTC"),
    score = vctrs::unspecified(),
    value = vctrs::unspecified(),
    character_or_datetime = vctrs::unspecified(),
    list = list(),
    stop(sprintf("Unknown PAIR schema type: %s", type), call. = FALSE)
  )
}

pair_ptype_from_columns <- function(columns) {
  vectors <- lapply(unname(columns), pair_type_prototype)
  names(vectors) <- names(columns)
  tibble::as_tibble(vctrs::new_data_frame(vectors, n = 0L))
}

#' Return the versioned canonical-schema prototype
#'
#' M0 exposes definitions and zero-row prototypes only. It does not normalize,
#' validate, or construct a `pair_data` object.
#'
#' @return An internal schema-prototype list.
#' @noRd
pair_canonical_schema <- function() {
  tables <- lapply(.pair_canonical_tables, function(spec) {
    spec$prototype <- pair_ptype_from_columns(spec$columns)
    spec
  })

  structure(
    list(
      schema_version = pair_contract_version("canonical_schema"),
      canonicalization_version = pair_contract_version("canonicalization"),
      table_order = .pair_canonical_table_order,
      tables = tables,
      foreign_keys = .pair_canonical_foreign_keys,
      allowed_values = .pair_canonical_allowed_values
    ),
    class = "pair_schema_prototype"
  )
}

.pair_result_top_level_fields <- c(
  "analysis",
  "analysis_id",
  "schema_version",
  "status",
  "reason_code",
  "call",
  "context",
  "design",
  "plan",
  "estimates",
  "diagnostics",
  "missingness",
  "acceptance_evaluation",
  "issues",
  "evidence_claim",
  "provenance",
  "artifacts"
)

.pair_result_table_columns <- list(
  estimates = c(
    estimand_id = "character",
    metric = "character",
    estimate = "double",
    std_error = "double",
    conf_low = "double",
    conf_high = "double",
    conf_level = "double",
    n_units = "integer",
    n_pairs = "integer",
    n_clusters = "integer",
    cluster_definition = "character",
    aggregation_level = "character",
    reference_policy = "character",
    method_id = "character",
    scale = "character",
    unit = "character",
    stratum = "character",
    status = "character",
    reason_code = "character"
  ),
  issues = c(
    severity = "character",
    code = "character",
    stage = "character",
    module = "character",
    table = "character",
    column = "character",
    entity_ids = "list",
    n_affected = "integer",
    message = "character",
    hint = "character",
    details = "list"
  ),
  assumptions = c(
    assumption_id = "character",
    status = "character",
    evidence = "character",
    implication = "character",
    issue_code = "character"
  ),
  methods = c(
    method_id = "character",
    metric_definition = "character",
    weights_or_categories = "list",
    estimator_or_model = "character",
    missing_data_rule = "character",
    ci_method = "character",
    backend_id = "character",
    backend_version = "character",
    backend_parameters = "list",
    inference_validation_id = "character",
    auto_inference_enabled = "logical"
  ),
  acceptance = c(
    criterion_id = "character",
    module = "character",
    estimand_id = "character",
    metric = "character",
    scope = "character",
    registration = "character",
    verdict = "character",
    reason_code = "character",
    operator = "character",
    threshold = "double",
    tolerance = "list",
    uncertainty_rule = "character",
    min_coverage = "double",
    observed_coverage = "double",
    estimate = "double",
    conf_low = "double",
    conf_high = "double",
    draw_source_id = "character",
    criterion_version = "character"
  )
)

#' Return the versioned result-schema prototype
#'
#' M0 defines field and table contracts only. It does not construct a
#' `pair_result` object or calculate an estimand.
#'
#' @return An internal result-schema prototype list.
#' @noRd
pair_result_schema <- function() {
  table_prototypes <- lapply(
    .pair_result_table_columns,
    pair_ptype_from_columns
  )

  structure(
    list(
      schema_version = pair_contract_version("result_schema"),
      top_level_fields = .pair_result_top_level_fields,
      table_prototypes = table_prototypes,
      result_status = c("complete", "partial", "not_estimable"),
      estimate_status = c("complete", "estimate_only", "not_estimable", "suppressed"),
      acceptance_status = c("met", "not_met", "indeterminate", "not_evaluated"),
      assumption_status = c(
        "met",
        "not_met",
        "not_checkable",
        "not_applicable"
      ),
      warning_source = "issues[severity == 'warning', ]"
    ),
    class = "pair_result_schema_prototype"
  )
}
