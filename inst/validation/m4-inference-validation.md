# M4 inference-validation record

This record validates the frozen M4 percentile cluster-bootstrap families
independently of PAIR production estimators.  Each family used 300 seeded
Monte Carlo trials, 200 analysis units, and 499 bootstrap repetitions per
trial.  The accompanying CSV records empirical coverage, exact binomial 95%
Monte Carlo intervals, average bias/interval width, and bootstrap failure
rate.

All 11 families passed the registry criterion: nominal 0.95 is inside the
Monte Carlo interval and the observed bootstrap failure rate is at most 0.05.
The record supports only the listed data-generating designs.  It does not
claim calibration for sparse cells, crossed multiway sampling, undisclosed
group cells, different estimands, or untested cluster structures.

The robustness generator uses two perturbations per original family and
resamples original families as distinct draws; it therefore checks the
per-original weighting behavior without calling PAIR production code.
