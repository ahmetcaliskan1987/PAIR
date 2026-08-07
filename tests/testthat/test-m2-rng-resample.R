test_that("auto seed is deterministic for design and normalized plan", {
  design <- m2_fixture_design()
  first <- m2_fixture_plan(design)
  second <- m2_fixture_plan(design)

  expect_identical(PAIR:::pair_seed_for_plan(design, first), PAIR:::pair_seed_for_plan(design, second))
  expect_identical(PAIR:::pair_seed_for_plan(design, first), PAIR:::pair_auto_seed(design$design_id, first$plan_id))
  expect_type(PAIR:::pair_seed_for_plan(design, first), "integer")
})

test_that("M2 RNG contract has cross-platform golden values", {
  expect_identical(
    PAIR:::pair_auto_seed("design_fixture_v1", "plan_fixture_v1"),
    63956319L
  )
  data <- data.frame(
    cluster = c("c1", "c1", "c2", "c3", "c3"),
    row = 1:5
  )
  index <- PAIR:::pair_with_local_rng(123L, function() {
    PAIR:::pair_resample_indices(data, "cluster")
  })
  expect_identical(as.integer(index), c(4L, 5L, 4L, 5L, 4L, 5L))
})

test_that("canonical row order leaves design, plan, and auto seed unchanged", {
  bundle <- m2_fixture_bundle()
  context <- audit_context(
    purpose = "M2 engine mechanics", construct = "synthetic score",
    population = "fixtures", intended_use = "verification", stakes = "low",
    ai_role = "research", scale = pair_scale("continuous", limits = c(-100, 100))
  )
  first_data <- do.call(pair_data, bundle)
  reversed <- lapply(bundle, function(x) if (is.data.frame(x)) x[nrow(x):1, , drop = FALSE] else x)
  second_data <- do.call(pair_data, reversed)
  first_design <- suppressWarnings(audit_design(first_data, context = context, strict = FALSE))
  second_design <- suppressWarnings(audit_design(second_data, context = context, strict = FALSE))
  first_plan <- m2_fixture_plan(first_design)
  second_plan <- m2_fixture_plan(second_design)

  expect_identical(first_design$design_id, second_design$design_id)
  expect_identical(first_plan$plan_id, second_plan$plan_id)
  expect_identical(
    PAIR:::pair_seed_for_plan(first_design, first_plan),
    PAIR:::pair_seed_for_plan(second_design, second_plan)
  )
})

test_that("common engine restores existing global seed and RNGkind", {
  old_kind <- RNGkind()
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)

  RNGkind("Mersenne-Twister", "Box-Muller", "Rejection")
  set.seed(9182)
  before_seed <- get(".Random.seed", envir = .GlobalEnv)
  before_kind <- RNGkind()
  m2_run_fixture()

  expect_identical(get(".Random.seed", envir = .GlobalEnv), before_seed)
  expect_identical(RNGkind(), before_kind)
})

test_that("common engine does not create a global seed when none existed", {
  old_kind <- RNGkind()
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  old_seed <- if (had_seed) get(".Random.seed", envir = .GlobalEnv) else NULL
  on.exit({
    do.call(RNGkind, as.list(old_kind))
    if (had_seed) assign(".Random.seed", old_seed, envir = .GlobalEnv)
    else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)
  }, add = TRUE)
  if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) rm(".Random.seed", envir = .GlobalEnv)

  m2_run_fixture()
  expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
})

test_that("explicit seed reproduces exact draws and estimates", {
  design <- m2_fixture_design()
  inference <- pair_inference(reps = 80L, seed = 712L, keep_draws = TRUE)
  plan <- m2_fixture_plan(design, inference)
  first <- m2_run_fixture(design, plan)
  second <- m2_run_fixture(design, plan)

  expect_identical(first$artifacts$bootstrap_draws, second$artifacts$bootstrap_draws)
  expect_identical(first$estimates, second$estimates)
  expect_identical(first$provenance$seed, 712L)
  expect_identical(first$provenance$rngkind, c("Mersenne-Twister", "Inversion", "Rejection"))
})

test_that("joint contrast is computed inside every shared draw", {
  result <- m2_run_fixture()
  draws <- result$artifacts$bootstrap_draws

  expect_equal(draws[, "difference"], draws[, "target_mean"] - draws[, "comparator_mean"])
  expect_equal(unname(draws[, "difference"]), rep(1, nrow(draws)), tolerance = 1e-12)
  expect_identical(result$artifacts$draw_source_id, result$provenance$draw_source_id)
})

test_that("cluster resampling retains every row within sampled clusters", {
  design <- m2_fixture_design(repeated_person = TRUE)
  data <- PAIR:::pair_order_prepared_data(m2_fixture_prepared(design))
  index <- PAIR:::pair_with_local_rng(42L, function() {
    PAIR:::pair_resample_indices(data, "person_id")
  })
  sampled <- data[index, , drop = FALSE]
  original_cells <- table(data$person_id, data$response_id)
  sampled_cells <- table(
    factor(sampled$person_id, levels = rownames(original_cells)),
    factor(sampled$response_id, levels = colnames(original_cells))
  )

  for (person in rownames(original_cells)) {
    observed <- sampled_cells[person, original_cells[person, ] > 0, drop = TRUE]
    if (length(observed)) expect_length(unique(as.integer(observed)), 1L)
  }
})

test_that("one cluster yields explicit partial inference without row fallback", {
  design <- m2_fixture_design(one_cluster = TRUE)
  plan <- m2_fixture_plan(design)
  result <- m2_run_fixture(design, plan)

  expect_identical(plan$inference$status, "not_estimable")
  expect_identical(plan$inference$reason_code, "insufficient_clusters")
  expect_identical(result$status, "partial")
  expect_true(all(result$estimates$status == "estimate_only"))
  expect_true(all(result$estimates$reason_code == "insufficient_clusters"))
  expect_identical(unique(result$estimates$cluster_definition), "response_id")
})

test_that("multiway refusal preserves point estimate and never relabels person CI", {
  facets <- list(
    pair_facet("person_id", "random", "sampled persons", sampling_unit = TRUE),
    pair_facet("item_id", "random", "sampled items", sampling_unit = TRUE)
  )
  design <- m2_fixture_design(facets = facets)
  plan <- m2_fixture_plan(design)
  result <- m2_run_fixture(design, plan)

  expect_identical(result$status, "partial")
  expect_true(all(is.finite(result$estimates$estimate)))
  expect_true(all(is.na(result$estimates$conf_low)))
  expect_true(all(result$estimates$reason_code == "multiway_inference_not_supported_v0_1"))
  expect_true(all(c("person_id", "item_id") %in%
    strsplit(unique(result$estimates$cluster_definition), " \\+ ")[[1L]]))
  expect_false(any(grepl("person bootstrap", result$estimates$cluster_definition, fixed = TRUE)))
})
