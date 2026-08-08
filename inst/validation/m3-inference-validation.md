# M3 inference-validation record

This record was generated with `tools/m3-inference-calibration.R` on
2026-08-08. The locked calibration used 300 independently generated data sets,
200 independent response clusters per data set, and 499 paired percentile
bootstrap repetitions. A family passes when the nominal 0.95 target lies in
the exact 95% Monte Carlo interval for observed coverage and the interval
failure rate is at most 0.05.

Generators, analytic truths, and calibration estimators are implemented in the
standalone script and do not call PAIR's production metric implementations.
Production formulas, common-engine integration, adapter equivalence, and
bootstrap reproducibility are checked separately by the M3 testthat suite.

The `--quick` execution smoke (60 data sets, 60 units, 199 repetitions) is not
the registry gate. It exposed the expected small-sample sensitivity of
percentile kappa intervals: coverage 0.85 with exact Monte Carlo interval
[0.7343, 0.9290]. PAIR therefore makes no universal small-sample coverage claim;
the result schema continues to expose denominators, failure rates, interval
method, and interpretation limits. The registered calibration design and its
Monte Carlo uncertainty are in `m3-inference-validation.csv`.
