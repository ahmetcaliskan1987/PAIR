# PAIR

PAIR is an R package for design-aware psychometric auditing of **already
produced** human and automated scores. It does not call an LLM or other scoring
service, generate response text, certify a model, or produce an overall AI
quality score. It helps an audit retain the context, provenance, design,
uncertainty, disclosure, and interpretation limits needed to read evidence
responsibly.

## Scope in 0.1.0

The stable v0.1 workflow comprises canonical data, audit context and design,
then evidence for agreement, score differences,
repeatability/reproducibility, robustness, relations to declared external
criteria, disclosure-governed group patterns, and operational decision
concordance. These are nine stable components when context and design are
counted alongside the seven evidence modules.

`score_gstudy()` is the one **experimental** component. It is limited to the
frozen complete-crossing, all-random current-design templates and uses the
optional `lme4` backend. D-studies, latent-reference models, DIF/MFRM adapters,
drift analysis, and an overall audit verdict are outside v0.1.

## Minimal reproducible workflow

```r
library(PAIR)

scale <- pair_scale("ordinal", c("low", "mid", "high"))
context <- audit_context(
  purpose = "Synthetic demonstration audit",
  construct = "constructed-response quality",
  population = "synthetic examinees",
  intended_use = "method demonstration",
  stakes = "low",
  ai_role = "research",
  scale = scale
)

responses <- data.frame(
  response_id = paste0("r", 1:6),
  person_id = paste0("p", 1:6),
  item_id = rep(c("i1", "i2"), each = 3)
)
ratings <- data.frame(
  rating_id = paste0("rating", 1:12),
  response_id = rep(responses$response_id, 2),
  scoring_config_id = rep(c("ai", "human"), each = 6),
  score = c("low", "mid", "mid", "high", "mid", "high",
            "low", "low", "mid", "mid", "high", "high"),
  rating_status = "scored"
)
scoring_configs <- data.frame(
  scoring_config_id = c("ai", "human"),
  source = c("ai", "human"),
  rater_id = c("model", "teacher"),
  model_id = c("model-v1", NA),
  prompt_id = c("prompt-v1", NA),
  score_origin = "individual_rating"
)

data <- pair_data(responses, ratings, scoring_configs)
design <- audit_design(data, context, strict = FALSE)
agreement <- score_agreement(
  design, "ai", "human", metrics = "exact_agreement",
  inference = pair_inference(method = "none")
)
estimates(agreement)
```

See `vignette("getting-started", package = "PAIR")` for this workflow and
`vignette("interpreting-an-audit", package = "PAIR")` for interpretation,
privacy, robustness, group, and decision examples using only synthetic data.

## Interpretation and disclosure limits

PAIR returns evidence, not a universal psychometric judgment. Predeclared
acceptance criteria are evaluated only at their registered scope; they do not
become an overall audit approval. Gold-standard language is available only
when the declared structural evidence supports that reference role.

- `not_estimable` means the plan was valid but an estimate could not be
  calculated from the observed data. Read the `reason_code`.
- `suppressed` means a declared disclosure policy redacted the estimate and its
  sensitive denominator; it is not a zero or missing result.
- `context_incomplete` identifies the documented command-line fallback. It
  blocks context-dependent claims and is never silently repaired; the Shiny
  workflow requires a complete context.

## Local Shiny presentation

The optional local presentation layer is launched only in an interactive
session and only when `shiny` is installed:

```r
if (interactive()) {
  PAIR::run_app()
}
```

The Context tab opens in **Basic** mode for a standard AI–human scoring audit.
Its optional human comparator must be explicitly enabled and declared with a
scoring-configuration ID and rationale; it is a comparator, not a gold
standard. **Advanced** mode exposes the existing aggregation, full reference,
criterion, group/privacy, robustness, decision, facet, and acceptance
declarations. Switching modes preserves entered values, but inactive hidden
declarations are not included when a context is validated.

It delegates canonical validation, analysis, and privacy enforcement to the R
engine. It does not upload scores to an AI service.

## Citation and license

Use `citation("PAIR")` for the package citation. PAIR is released under the
MIT license. See [LICENSE](LICENSE).
