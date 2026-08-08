# M5 experimental G-study inference validation

The M5 validation uses independently generated Gaussian person and random-facet
effects for each frozen complete-crossing template. The generator does not call
PAIR's estimator. Each fitted dataset is evaluated by the locked `lme4` REML
template and its same-template simulate-and-refit percentile bootstrap.

The short CRAN-path smoke checks point recovery direction, finite coefficient
output, deterministic seeded draws, and recorded fit failures. It is not a
claim of universal coverage, convergence, or applicability outside the declared
complete all-random observed-score templates. Extended coverage calibration is
scheduled separately; no Wald interval or optimizer fallback is enabled.
