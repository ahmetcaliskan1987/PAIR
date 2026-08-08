m2_fixture_bundle <- function(repeated_person = TRUE, one_cluster = FALSE) {
  if (one_cluster) {
    responses <- tibble::tibble(
      response_id = "r01", person_id = "p01", item_id = "i01"
    )
  } else if (repeated_person) {
    responses <- tibble::tibble(
      response_id = sprintf("r%02d", 1:6),
      person_id = rep(sprintf("p%02d", 1:3), each = 2),
      item_id = rep(c("i01", "i02"), 3)
    )
  } else {
    responses <- tibble::tibble(
      response_id = sprintf("r%02d", 1:4),
      person_id = sprintf("p%02d", 1:4),
      item_id = rep("i01", 4)
    )
  }
  n <- nrow(responses)
  ratings <- tibble::tibble(
    rating_id = c(paste0("h_", responses$response_id), paste0("a_", responses$response_id)),
    response_id = rep(responses$response_id, 2),
    scoring_config_id = rep(c("human", "ai"), each = n),
    score = c(seq_len(n) - 1, seq_len(n)),
    rating_status = "scored"
  )
  scoring_configs <- tibble::tibble(
    scoring_config_id = c("human", "ai"),
    source = c("human", "ai"),
    rater_id = c("teacher", "model"),
    model_id = c(NA_character_, "model-v1"),
    prompt_id = c(NA_character_, "prompt-v1"),
    score_origin = "individual_rating"
  )
  persons <- tibble::tibble(
    person_id = unique(responses$person_id),
    school_id = if (one_cluster) "s01" else
      rep(c("s01", "s02"), length.out = length(unique(responses$person_id)))
  )
  list(
    responses = responses,
    ratings = ratings,
    scoring_configs = scoring_configs,
    persons = persons
  )
}

m2_fixture_criterion <- function(
  threshold = 0.5,
  uncertainty_rule = "point_estimate",
  registration = "predeclared",
  operator = ">=",
  tolerance = NULL
) {
  suppressWarnings(PAIR::pair_acceptance_criterion(
    id = paste("criterion", threshold, uncertainty_rule, registration, sep = "-"),
    module = "differences",
    estimand = "difference",
    metric = "mean_difference",
    scope = "all",
    operator = operator,
    threshold = threshold,
    tolerance = tolerance,
    uncertainty_rule = uncertainty_rule,
    min_coverage = 0.8,
    missing_policy = "require_complete",
    rationale = "M2 engine fixture only",
    owner = "test suite",
    version = "1",
    registered_at = "2026-01-01T00:00:00Z",
    registration = registration
  ))
}

m2_fixture_design <- function(
  repeated_person = TRUE,
  one_cluster = FALSE,
  facets = NULL,
  criteria = list()
) {
  bundle <- m2_fixture_bundle(repeated_person, one_cluster)
  context <- PAIR::audit_context(
    purpose = "M2 engine mechanics",
    construct = "test-only synthetic score",
    population = "synthetic fixtures",
    intended_use = "software verification",
    stakes = "low",
    ai_role = "research",
    scale = PAIR::pair_scale("continuous", limits = c(-100, 100)),
    facets = facets,
    acceptance_criteria = criteria
  )
  data <- do.call(PAIR::pair_data, bundle)
  suppressWarnings(PAIR::audit_design(data, context = context, strict = FALSE))
}

m2_fixture_methods <- function(auto_inference_enabled = TRUE) {
  PAIR:::pair_method_record(
    method_id = "m2_toy_dependent_means_v1",
    metric_definition = "Test-only arithmetic means and their dependent contrast",
    estimator_or_model = "deterministic fixture callback",
    missing_data_rule = "require_complete",
    backend_id = "pair_m2_fixture",
    backend_version = "1",
    backend_parameters = list(test_only = TRUE),
    inference_validation_id = if (auto_inference_enabled) "m2-common-mechanics-v1" else NA_character_,
    auto_inference_enabled = auto_inference_enabled
  )
}

m2_fixture_estimands <- function() {
  tibble::tibble(
    estimand_id = c("target_mean", "comparator_mean", "difference"),
    metric = c("mean", "mean", "mean_difference"),
    method_id = "m2_toy_dependent_means_v1",
    primary = c(FALSE, FALSE, TRUE),
    required = TRUE,
    stratum = NA_character_
  )
}

m2_fixture_plan <- function(
  design,
  inference = PAIR::pair_inference(reps = 64L, seed = "auto", keep_draws = TRUE),
  methods = m2_fixture_methods()
) {
  PAIR:::pair_build_analysis_plan(
    design = design,
    question = "What is the test-only dependent mean contrast?",
    module = "differences",
    target = "ai",
    comparator = "human",
    scope = "all",
    unit = "response",
    estimands = m2_fixture_estimands(),
    methods = methods,
    inference = inference,
    contrasts = list(difference = c(target_mean = 1, comparator_mean = -1))
  )
}

m2_fixture_prepared <- function(design) {
  frame <- PAIR:::pair_design_unit_frame(design)
  index <- match(frame$response_id, design$pair_data$responses$response_id)
  frame$target <- seq_len(nrow(frame))
  frame$comparator <- frame$target - 1
  frame[index, , drop = FALSE]
}

m2_toy_estimator <- function(data, draw_id) {
  PAIR:::pair_estimator_output(c(
    target_mean = mean(data$target),
    comparator_mean = mean(data$comparator)
  ))
}

m2_failure_estimator <- function(failing_draws) {
  force(failing_draws)
  function(data, draw_id) {
    if (draw_id %in% failing_draws) {
      return(PAIR:::pair_estimator_output(
        c(target_mean = NA_real_, comparator_mean = NA_real_),
        c(target_mean = "zero_variance", comparator_mean = "zero_variance")
      ))
    }
    m2_toy_estimator(data, draw_id)
  }
}

m2_run_fixture <- function(
  design = m2_fixture_design(),
  plan = NULL,
  estimator = m2_toy_estimator,
  prepared = NULL,
  signal = FALSE,
  missingness = NULL,
  privacy_ledger = NULL
) {
  if (is.null(plan)) plan <- m2_fixture_plan(design)
  if (is.null(prepared)) prepared <- m2_fixture_prepared(design)
  suppressWarnings(PAIR:::pair_run_common_engine(
    design = design,
    plan = plan,
    prepared = prepared,
    estimator = estimator,
    counts = list(n_units = nrow(prepared), n_pairs = nrow(prepared)),
    missingness = missingness,
    privacy_ledger = privacy_ledger,
    signal = signal
  ))
}
