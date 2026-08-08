test_that("one_facet registry freezes the prescribed model, components, and divisors", {
  method <- subset(PAIR:::pair_gstudy_method_registry(), template_id == "one_facet")
  components <- subset(PAIR:::pair_gstudy_component_registry(), template_id == "one_facet")
  estimands <- subset(PAIR:::pair_gstudy_estimand_registry(), template_id == "one_facet")

  expect_identical(method$method_id, "pair_gstudy_one_facet_reml_v1")
  expect_identical(method$model_notation, "Y_pf = mu + P_p + F_f + PF_pf,e")
  expect_identical(
    method$lme4_formula,
    "score ~ 1 + (1|person_id) + (1|{facet})"
  )
  expect_identical(method$residual_mapping, "lme4 residual = sigma2_PF,e")
  expect_identical(components$component_id, c("sigma2_P", "sigma2_F", "sigma2_PF_e"))
  expect_identical(components$relative_divisor, c(NA, NA, "n_f"))
  expect_identical(components$absolute_divisor, c(NA, "n_f", "n_f"))
  expect_identical(estimands$estimand_id, c("relative_g", "absolute_phi"))
  expect_identical(estimands$error_variance, c(
    "sigma2_PF_e/n_f",
    "(sigma2_F + sigma2_PF_e)/n_f"
  ))
  expect_identical(
    estimands$coefficient_formula,
    c("sigma2_P/(sigma2_P+delta2)", "sigma2_P/(sigma2_P+Delta2)")
  )
  expect_true(all(estimands$divisor_1 == "n_f = eligible unique observed facet count"))
  expect_true(all(is.na(estimands$divisor_2)))
})

test_that("two_facet registry freezes the prescribed model, components, and divisors", {
  method <- subset(PAIR:::pair_gstudy_method_registry(), template_id == "two_facet")
  components <- subset(PAIR:::pair_gstudy_component_registry(), template_id == "two_facet")
  estimands <- subset(PAIR:::pair_gstudy_estimand_registry(), template_id == "two_facet")

  expect_identical(method$method_id, "pair_gstudy_two_facet_reml_v1")
  expect_identical(
    method$model_notation,
    "Y_pab = mu + P_p + A_a + B_b + PA_pa + PB_pb + AB_ab + PAB_pab,e"
  )
  expect_match(method$lme4_formula, "person_id:\\{facet_a\\}")
  expect_match(method$lme4_formula, "\\{facet_a\\}:\\{facet_b\\}")
  expect_identical(method$residual_mapping, "lme4 residual = sigma2_PAB,e")
  expect_identical(
    components$component_id,
    c("sigma2_P", "sigma2_A", "sigma2_B", "sigma2_PA", "sigma2_PB", "sigma2_AB", "sigma2_PAB_e")
  )
  expect_identical(
    components$relative_divisor,
    c(NA, NA, NA, "n_a", "n_b", NA, "n_a*n_b")
  )
  expect_identical(
    components$absolute_divisor,
    c(NA, "n_a", "n_b", "n_a", "n_b", "n_a*n_b", "n_a*n_b")
  )
  expect_identical(estimands$error_variance, c(
    "sigma2_PA/n_a + sigma2_PB/n_b + sigma2_PAB_e/(n_a*n_b)",
    paste0(
      "sigma2_A/n_a + sigma2_B/n_b + sigma2_AB/(n_a*n_b) + ",
      "sigma2_PA/n_a + sigma2_PB/n_b + sigma2_PAB_e/(n_a*n_b)"
    )
  ))
  expect_true(all(estimands$divisor_1 == "n_a = eligible unique observed facet_A count"))
  expect_true(all(estimands$divisor_2 == "n_b = eligible unique observed facet_B count"))
})

test_that("current observed complete crossings determine the frozen divisors", {
  one <- expand.grid(
    person_id = c("p1", "p2"),
    prompt_id = c("a", "b", "c"),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  one$score <- seq_len(nrow(one))
  one_divisors <- PAIR:::pair_gstudy_current_design_divisors(
    "one_facet", one, "person_id", "prompt_id"
  )
  expect_identical(one_divisors$divisors, c(n_f = 3L))
  expect_identical(one_divisors$n_person, 2L)
  expect_true(one_divisors$complete_fully_crossed)

  two <- expand.grid(
    person_id = c("p1", "p2"),
    prompt_id = c("a", "b", "c"),
    occasion_id = c("t1", "t2"),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  two$score <- seq_len(nrow(two))
  two_divisors <- PAIR:::pair_gstudy_current_design_divisors(
    "two_facet", two, "person_id", c("prompt_id", "occasion_id")
  )
  expect_identical(two_divisors$divisors, c(n_a = 3L, n_b = 2L))
  expect_identical(two_divisors$n_cells, 12L)
})

test_that("incomplete or nested observed crossings are explicitly blocked", {
  incomplete <- expand.grid(
    person_id = c("p1", "p2"),
    prompt_id = c("a", "b"),
    occasion_id = c("t1", "t2"),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )
  incomplete <- incomplete[-1, ]
  incomplete$score <- seq_len(nrow(incomplete))
  condition <- rlang::catch_cnd(
    PAIR:::pair_gstudy_current_design_divisors(
      "two_facet", incomplete, "person_id", c("prompt_id", "occasion_id")
    )
  )
  expect_s3_class(condition, "pair_error_analysis_contract_violation")
  expect_identical(condition$reason_code, "incomplete_or_nonfully_crossed_design")

  nested <- data.frame(
    person_id = rep(c("p1", "p2"), each = 2L),
    prompt_id = rep(c("a", "b"), each = 2L),
    occasion_id = c("a_1", "a_2", "b_1", "b_2"),
    score = seq_len(4L)
  )
  nested_condition <- rlang::catch_cnd(
    PAIR:::pair_gstudy_current_design_divisors(
      "two_facet", nested, "person_id", c("prompt_id", "occasion_id")
    )
  )
  expect_s3_class(nested_condition, "pair_error_analysis_contract_violation")
  expect_identical(nested_condition$reason_code, "incomplete_or_nonfully_crossed_design")
})

test_that("person object, all-random facets, and no replicate are global template restrictions", {
  expect_error(
    PAIR:::pair_validate_gstudy_template_design(
      "one_facet", "response_id", "prompt_id"
    ),
    class = "pair_error_analysis_contract_violation"
  )
  expect_error(
    PAIR:::pair_validate_gstudy_template_design(
      "two_facet", "person_id", c("prompt_id", "occasion_id"),
      fixed_facets = "model_id"
    ),
    class = "pair_error_gstudy_fixed_facet_unsupported"
  )
  expect_error(
    PAIR:::pair_validate_gstudy_template_design(
      "one_facet", "person_id", "prompt_id", replicate = "run_id"
    ),
    class = "pair_error_gstudy_replicate_unsupported"
  )
})

test_that("template provenance retains every exact contract registry", {
  provenance <- PAIR:::pair_gstudy_result_provenance_contract()
  expect_identical(provenance$template_contract_version, 2L)
  expect_identical(provenance$method_registry_version, 5L)
  expect_identical(provenance$estimand_contract_version, 5L)
  expect_identical(provenance$template_registry$template_id, c(
    "one_facet", "two_facet", "person_item_condition"
  ))
  expect_identical(provenance$method_registry$method_id, c(
    "pair_gstudy_one_facet_reml_v1",
    "pair_gstudy_two_facet_reml_v1",
    "pair_gstudy_person_item_condition_reml_v1"
  ))
})

test_that("G-study contract repair still has no estimator", {
  expect_false("score_gstudy" %in% getNamespaceExports("PAIR"))
})
