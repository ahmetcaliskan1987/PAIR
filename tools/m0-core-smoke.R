suppressPackageStartupMessages(library(PAIR))

versions <- PAIR:::pair_contract_versions()
conditions <- PAIR:::pair_condition_registry()
canonical <- PAIR:::pair_canonical_schema()
result <- PAIR:::pair_result_schema()

stopifnot(
  identical(versions$canonical_schema, 1L),
  identical(versions$result_schema, 1L),
  identical(canonical$table_order[[1L]], "responses"),
  "not_estimable" %in% result$result_status,
  identical(
    PAIR:::pair_sha256(raw()),
    paste0(
      "e3b0c44298fc1c149afbf4c8996fb924",
      "27ae41e4649b934ca495991b7852b855"
    )
  ),
  !anyDuplicated(conditions$code)
)

forbidden_loaded <- intersect(
  c("shiny", "lme4", "irrCAC", "SimplyAgree"),
  loadedNamespaces()
)
if (length(forbidden_loaded) > 0L) {
  stop(
    "Heavy Suggested namespaces were loaded: ",
    paste(forbidden_loaded, collapse = ", "),
    call. = FALSE
  )
}

cat("PAIR M0 core smoke test: OK\n")
