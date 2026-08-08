pair_fixture_tables <- function(
  score = c(1, 2, 1, 2),
  rating_status = rep("scored", 4L),
  include_persons = FALSE
) {
  responses <- tibble::tibble(
    response_id = c("001", "002"),
    person_id = c("p01", "p02"),
    item_id = c("i01", "i01")
  )
  ratings <- tibble::tibble(
    rating_id = c("h001", "h002", "a001", "a002"),
    response_id = c("001", "002", "001", "002"),
    scoring_config_id = c("human", "human", "ai", "ai"),
    score = score,
    rating_status = rating_status
  )
  scoring_configs <- tibble::tibble(
    scoring_config_id = c("human", "ai"),
    source = c("human", "ai"),
    rater_id = c("teacher", "model"),
    model_id = c(NA_character_, "model-v1"),
    prompt_id = c(NA_character_, "prompt-v1"),
    score_origin = c("individual_rating", "individual_rating")
  )
  persons <- if (include_persons) {
    tibble::tibble(person_id = c("p01", "p02"), group = c("A", "B"))
  } else NULL
  list(
    responses = responses,
    ratings = ratings,
    scoring_configs = scoring_configs,
    persons = persons
  )
}

pair_fixture_data <- function(...) {
  tables <- pair_fixture_tables(...)
  do.call(PAIR::pair_data, tables)
}

pair_fixture_scale <- function() {
  PAIR::pair_scale("ordinal", categories = c("1", "2"), equal_spacing = FALSE)
}

pair_fixture_group <- function(reference_level = "A", use_authorized = TRUE) {
  PAIR::pair_group(
    variable = "group",
    purpose = "predeclared diagnostic screening",
    reference_level = reference_level,
    use_authorized = use_authorized,
    authorization_basis = "documented study protocol",
    authorization_provenance = list(protocol_id = "groups-v1")
  )
}

pair_fixture_criterion <- function(
  criterion_id = "c1",
  unit = "response",
  scale = pair_fixture_scale(),
  aggregation = NULL,
  target_relation = "independent_source"
) {
  PAIR::pair_criterion(
    criterion_id = criterion_id,
    unit = unit,
    scale = scale,
    expected_direction = "higher",
    timing = "before_target",
    source = "external assessment",
    provenance = list(study_id = "criterion-study-v1"),
    independence_status = "independent",
    independence_rationale = "Collected by an external assessment process.",
    construct_rationale = "Measures a predeclared related construct.",
    version = "1",
    aggregation = aggregation,
    target_relation = target_relation
  )
}

pair_fixture_criterion_evidence <- function() {
  PAIR::pair_criterion_evidence(
    criterion_id = "criterion",
    source_identity = "external criterion study",
    evidence_provenance = list(study_id = "gold-study-v1"),
    independence_status = "independent",
    independence_rationale = "The reference was produced independently.",
    timing_relation = "before_target",
    timing_rationale = "Collected before target scoring.",
    construct_alignment_rationale = "Aligned through an external validation study.",
    positive_class = "positive",
    positive_class_source = "registered criterion protocol",
    version = "1"
  )
}

pair_fixture_context <- function(
  scale = pair_fixture_scale(),
  groups = NULL,
  decision_policy = NULL,
  external_criteria = NULL,
  facets = NULL,
  robustness = NULL,
  provenance_requirements = NULL
) {
  PAIR::audit_context(
    purpose = "psychometric audit",
    construct = "constructed response quality",
    population = "target learners",
    intended_use = "quality assurance",
    stakes = "moderate",
    ai_role = "second_rater",
    scale = scale,
    groups = groups,
    decision_policy = decision_policy,
    external_criteria = external_criteria,
    facets = facets,
    robustness = robustness,
    provenance_requirements = provenance_requirements
  )
}

capture_pair_warnings <- function(expr) {
  codes <- character()
  value <- withCallingHandlers(
    expr,
    pair_warning = function(cnd) {
      codes <<- c(codes, cnd$code)
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, codes = codes)
}
