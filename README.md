# PAIR

PAIR is being developed as a design-aware psychometric evidence-auditing
framework for pre-generated human and automated scores.

## Development status

This repository currently contains the M0-M2 infrastructure and the pre-M3
contract baseline:

- package metadata, typed conditions, canonical data, context and design;
- deterministic SHA-256 fingerprints and versioned schemas;
- common analysis-plan, result, resampling and acceptance infrastructure;
- backend-independent ICC and deterministic M3 metric-selection contracts;
- local and seven-job cross-platform CI definitions.

The nine stable evidence functions and experimental `score_gstudy()` are not
yet implemented. There is no Shiny application, scoring engine, evidence
calculation engine, or compiled code in this baseline.

The versioned normative baseline is tracked in
[`docs/04_v0.1_methodological_specification.md`](docs/04_v0.1_methodological_specification.md)
and
[`docs/05_software_architecture_specification.md`](docs/05_software_architecture_specification.md).

## License

MIT © 2026 Ahmet Çalışkan and Abdullah Faruk Kılıç.
