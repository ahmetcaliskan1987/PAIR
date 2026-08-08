# M6 core-only smoke: loading PAIR and inspecting the optional launcher must
# not load Shiny or any optional analytic backend.
stopifnot(requireNamespace("PAIR", quietly = TRUE))
forbidden <- c("shiny", "lme4", "irr", "irrCAC", "psych", "SimplyAgree")
stopifnot(!any(forbidden %in% loadedNamespaces()))
stopifnot(is.function(PAIR::run_app))
stopifnot(!any(forbidden %in% loadedNamespaces()))
cat("PAIR M6 core smoke test: OK\n")
