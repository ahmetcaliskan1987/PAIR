# PAIR 0.0.0.9000

## Pre-M3 contract repair

- Added the backend-independent `pair_icc()` / `pair_icc_spec` contract and a
  conservative, versioned `irr` support matrix.
- Added deterministic M3 metric-selection contracts, including explicit
  `category_step_distance`, Gwet AC1/AC2 mappings, and repeatability
  coefficient gating.
- Assigned observed stability evidence to `score_stability()` and retained
  random-facet variance/generalizability decomposition under experimental
  `score_gstudy()`.
- No M3 evidence calculation function was implemented.

## M2 common engine

- Added an internal deterministic, versioned `pair_analysis_plan` contract.
- Added the common `pair_result` schema, accessors, status semantics, and
  method-provenance foreign keys.
- Added single-process design-aware cluster bootstrap with local deterministic
  RNG, joint contrasts, percentile intervals, and machine-readable draw
  failures.
- Added criterion-level acceptance evaluation for predeclared and post-hoc
  criteria; no overall audit verdict is produced.
- Kept all evidence functions, G-study fitting, and Shiny outside M2.

## M1 contracts

- Added configuration constructors, context, canonical relational data,
  fingerprinting, design validation, eligibility, and typed conditions.

## M0 package skeleton

- Established package metadata, namespace, documentation, testing, and CI.
- Added versioned condition-code, schema-prototype, and fingerprint scaffolding.
- No evidence-analysis or Shiny functionality is implemented.
