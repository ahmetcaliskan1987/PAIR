# Core-only Pre-M5 smoke: constructing and inspecting the G-study control
# contract must not load or require the Suggested lme4 backend.

stopifnot(requireNamespace("PAIR", quietly = TRUE))
forbidden <- c("shiny", "lme4", "irr", "irrCAC", "psych", "SimplyAgree")
stopifnot(!any(forbidden %in% loadedNamespaces()))

control <- PAIR::pair_g_control()
mapping <- PAIR:::pair_gstudy_control_mapping(control)
backend <- PAIR:::pair_gstudy_backend_registry()

stopifnot(
  inherits(control, "pair_g_control"),
  identical(control$optimizer, "nloptwrap"),
  identical(mapping$optimizer, "nloptwrap"),
  identical(mapping$optCtrl$algorithm, "NLOPT_LN_BOBYQA"),
  identical(backend$fallback_permitted, FALSE),
  !any(forbidden %in% loadedNamespaces())
)
