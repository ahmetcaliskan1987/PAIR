# PAIR — Software Architecture Specification

**Belge türü:** Kodlama öncesi yazılım sözleşmesi<br>
**Hedef sürüm:** PAIR v0.1<br>
**Durum:** **Implementation baseline — pre-M3 contract repair v2**<br>
**Dayanak:** Dondurulmuş [v0.1 metodolojik şartname](04_v0.1_methodological_specification.md)<br>
**Kapsam dışı:** Yeni estimand, yeni validity/fairness iddiası ve v0.2 analizleri

## 1. Karar özeti

PAIR v0.1, birbirine gevşek bağlanmış birden fazla paket olarak değil, **tek bir R paketi** olarak geliştirilecektir. Paket içinde üç kesin sınır bulunur:

1. **Contract katmanı:** `pair_context`, canonical data, `pair_design`, validation ve analysis-plan nesneleri.
2. **Engine katmanı:** estimand, backend, bootstrap/CI, acceptance evaluation ve standart sonuç nesneleri.
3. **Presentation katmanı:** `print()`/`summary()`/plot/report adaptörleri ve Shiny modülleri.

Bağımlılık yönü yalnız aşağı doğrudur. R engine, Shiny'yi bilmez; Shiny ise aynı public R API'yi çağırır. UI içinde ayrı istatistik formülü, ayrı validation kuralı veya ayrı acceptance değerlendirmesi bulunmaz.

```mermaid
flowchart LR
  UI["Shiny modules"] --> API["Public R API"]
  CLI["R scripts / notebooks"] --> API
  API --> PLAN["Typed analysis plan + validation"]
  PLAN --> EST["Estimand / backend registry"]
  EST --> INF["Shared bootstrap and CI"]
  INF --> ACC["Acceptance evaluation"]
  ACC --> RES["pair_result subclasses"]
  RES --> PRES["Print, tables, plots, reports"]
  RES --> UI
  CTX["pair_context"] --> PLAN
  DES["pair_design"] --> PLAN
```

### Dondurulan ana kararlar

- Bütün evidence fonksiyonları ham veri yerine doğrulanmış bir `pair_design` alır.
- Public API'de non-standard evaluation veya çıplak `...` kullanılmaz; sütun ve facet seçimleri karakter adlarıyla yapılır.
- Engine'de list-based S3 kullanılır; R6 yalnız Shiny session state için dahi gerekli değildir.
- `pair_result` nesneleri ortak ve makine-okunur bir şema taşır.
- `force = TRUE`, `na.rm = TRUE`, sessiz duplicate aggregation veya sessiz backend fallback yoktur.
- Ordinal `equal_spacing`, reference/gold-standard dili, predeclared/post-hoc criteria ve eligibility kapıları contract katmanında uygulanır; modüller bunları yeniden yorumlamaz.
- Varsayılan uncertainty motoru paired, design-aware bootstrap'tır.
- v0.1 bootstrap'ı tek süreçte ve deterministik çalışır. Paralellik, cross-platform RNG sözleşmesi ayrıca doğrulanmadan public özellik yapılmaz.
- Shiny optional'dır; analitik paket Shiny kurulmadan yüklenir ve çalışır.
- `score_gstudy()` deneysel kalır; `lme4` optional backend'dir. `gtheory` dependency değildir.

## 2. Paket yapısı

Önerilen source tree aşağıdadır. Dosya adları sorumluluk sınırıdır; yalnız dosya büyüklüğüne göre keyfî bölünmez.

```text
PAIR/
├── DESCRIPTION
├── NAMESPACE
├── LICENSE
├── NEWS.md
├── README.md
├── R/
│   ├── pair-package.R
│   ├── context-specs.R
│   ├── context.R
│   ├── data-schema.R
│   ├── data-normalize.R
│   ├── validation.R
│   ├── conditions.R
│   ├── design.R
│   ├── analysis-plan.R
│   ├── result.R
│   ├── inference-spec.R
│   ├── resample-plan.R
│   ├── bootstrap.R
│   ├── acceptance.R
│   ├── backend-registry.R
│   ├── backend-agreement.R
│   ├── backend-gstudy.R
│   ├── score-agreement.R
│   ├── score-differences.R
│   ├── score-stability.R
│   ├── score-robustness.R
│   ├── score-relations.R
│   ├── group-diagnostics.R
│   ├── decision-concordance.R
│   ├── score-gstudy.R
│   ├── methods-print.R
│   ├── methods-summary.R
│   ├── methods-coerce.R
│   ├── methods-plot.R
│   ├── app.R
│   ├── app-state.R
│   ├── mod-data.R
│   ├── mod-context.R
│   ├── mod-design.R
│   ├── mod-evidence.R
│   ├── mod-gstudy.R
│   └── mod-report.R
├── man/
├── inst/
│   ├── app/www/
│   ├── extdata/
│   └── rmarkdown/templates/pair-report/
├── tests/testthat/
│   ├── fixtures/
│   ├── _snaps/
│   ├── helper-generators.R
│   ├── test-contract-*.R
│   ├── test-score-*.R
│   ├── test-bootstrap-*.R
│   ├── test-simulation-*.R
│   └── test-shiny-*.R
├── vignettes/
├── data-raw/
│   └── simulation/
└── tools/
```

### Yapı kuralları

- `R/` altındaki dosyalar kaynak kodun tek gerçeğidir. Shiny'de kopya hesaplama bulunmaz.
- `inst/app/www/` yalnız statik UI varlıklarını taşır. Bir `inst/app/app.R` gerekirse yalnız `PAIR::run_app()` çağıran ince bir bootstrap dosyası olabilir.
- Machine-readable schema dışarı aktarılacaksa `R/data-schema.R` kaynak alınarak üretilir; elle tutulan ikinci bir schema kopyası oluşturulmaz.
- `data/` yalnız belgelenmiş, küçük örnek veri gerçekten gerekiyorsa eklenir. Dosya tabanlı örnekler `inst/extdata/`, simulation üretim kodu `data-raw/simulation/` altında kalır.
- `src/` v0.1'de yoktur. Profiling kanıtlamadan C/C++ katmanı eklenmez.
- R dosyalarında `library()`/`require()` çağrısı, working-directory varsayımı, global option değişikliği veya package-load sırasında hesaplama yapılmaz.
- Public adlar `snake_case`, S3 sınıfları `pair_*`, internal yardımcılar açıklayıcı ve package-private olur.

Bu yapı, R Core'un standart package directory ve namespace modeline uyar; zorunlu olmayan klasörler boş bırakılmaz veya oluşturulmaz.

## 3. Nesne modeli ve S3 sözleşmesi

### 3.1 Neden S3?

PAIR nesneleri çoğunlukla sürümlenmiş, doğrulanmış listeler ve tablolardır. Kalıtım ihtiyacı küçüktür; kullanıcıların `str()`, `unclass()` ve standart R araçlarıyla nesneleri inceleyebilmesi değerlidir. Bu nedenle v0.1 engine list-based S3 kullanır. S4, R7 ve R6 core contract'a alınmaz.

Her constructor iki kademelidir:

- `new_pair_*()`: internal, ucuz structural constructor;
- public constructor: normalize eder, tam validate eder ve ancak geçerliyse nesne üretir.

Nesneler semantik olarak immutable'dır: public işlev mevcut nesneyi yerinde değiştirmez, yeni nesne döndürür.

### 3.2 Sınıf hiyerarşisi

| Sınıf | Parent | Rol |
|---|---|---|
| `pair_context` | — | study charter, iddia sınırı, scale, provenance ve criteria; CLI fallback'ında incomplete olabilir |
| `pair_data` | — | canonical ilişkisel veri bundle'ı |
| `pair_design` | — | doğrulanmış data + context + pair/cell maps + eligibility |
| `pair_inference` | — | CI/bootstrap sözleşmesi |
| `pair_analysis_plan` | — | tek bir fonksiyon çağrısının normalize edilmiş immutable planı; internal |
| `pair_result` | — | bütün evidence sonuçlarının ortak parent'ı |
| `pair_agreement` | `pair_result` | `score_agreement()` sonucu |
| `pair_differences` | `pair_result` | `score_differences()` sonucu |
| `pair_stability` | `pair_result` | `score_stability()` sonucu |
| `pair_robustness` | `pair_result` | `score_robustness()` sonucu |
| `pair_relations` | `pair_result` | `score_relations()` sonucu |
| `pair_group_diagnostics` | `pair_result` | `group_diagnostics()` sonucu |
| `pair_decision_concordance` | `pair_result` | `decision_concordance()` sonucu |
| `pair_gstudy` | `pair_result` | deneysel `score_gstudy()` sonucu |
| `pair_validation` | — | issues tablosu ve geçerlilik özeti |

Bir analiz sonucu için class vector örneği `c("pair_agreement", "pair_result")` olur. Bir nesneye aynı anda birden fazla evidence subclass'ı verilmez.

### 3.3 `pair_context`

Tam bir `pair_context` için zorunlu top-level alanlar:

| Alan | İçerik |
|---|---|
| `context_id` | normalize edilmiş içerikten deterministik kimlik |
| `schema_version` | context object schema sürümü |
| `status` | `complete` veya yalnız CLI fallback'ında `incomplete` |
| `purpose` | çalışmanın sorusu/amacı |
| `construct` | hedef construct ve kapsam sınırı |
| `population` | hedef popülasyon |
| `intended_use` | score kullanım/yorum tanımı |
| `stakes` | `low`, `moderate`, `high` |
| `ai_role` | `research`, `quality_assurance`, `second_rater`, `primary`, `sole` |
| `scale` | doğrulanmış `pair_scale_spec` |
| `reference` | comparator/reference rolü ve varsa gold-standard gerekçesi |
| `aggregation` | operational score üretim politikası |
| `decision_policy` | cut ve kategori politikası; yoksa `NULL` |
| `groups` | predeclared group değişkenleri ve mahremiyet kuralları |
| `external_criteria` | dış ölçüt tanımları |
| `facets` | fixed/random/replicate ve universe beyanları |
| `robustness` | perturbation expectation sözleşmesi |
| `acceptance_criteria` | sürümlenmiş kullanıcı kriterleri |
| `provenance_requirements` | required/recommended/not-applicable alanlar |
| `plan_status` | `confirmatory` veya `exploratory` |
| `unresolved` | sonraki modülleri bloklayan veya sınırlayan kararlar |
| `metadata` | isimli, JSON-benzeri ek alanlar; executable object içermez |

`pair_context` veri veya istatistik tutmaz. Gold-standard statüsü bir string değiştirilerek açılamaz; `pair_reference_spec` içinde `role`, `construction`, validated `criterion_evidence` ve `rationale` birlikte doğrulanır. Evidence yalnız structural completeness'i gösterir; bilimsel gold-standard kalitesini PAIR sertifikalandırmaz.

### 3.4 `pair_design`

`pair_design`, analysis-ready tek kapıdır ve şunları taşır:

- `design_id`, `schema_version` ve canonical-data fingerprint;
- `context` snapshot'ı; kullanıcı context vermemişse açıkça `incomplete` işaretli minimal context;
- `data` olarak bir `pair_data`;
- tek, açık analiz scale'i;
- source/config/facet envanteri;
- common pair maps ve hücre haritaları;
- response, person, item, config, run, condition ve group coverage;
- missingness ve unscored/failure özetleri;
- crossing/nesting/confounding diagnostics;
- coarse `eligible_modules` ve `blocked_modules` tabloları;
- acceptance-criterion eligibility;
- kalıcı `issues` ve normalization log'u.

`pair_design` oluşturulduktan sonra kullanıcı canonical tabloları dışarıdan değiştiremez. Yeni veri veya context yeni `audit_design()` çağrısı gerektirir. Bu kural Shiny cache invalidation ve reproducibility için zorunludur.

### 3.5 Ortak `pair_result` şeması

Her subclass aynı adlandırılmış alanları taşır:

| Alan | Sözleşme |
|---|---|
| `analysis` | sabit module adı |
| `analysis_id` | design + normalize plan + estimand-contract + seçili backend sürümünden deterministik kimlik |
| `schema_version` | result schema sürümü |
| `status` | `complete`, `partial` veya `not_estimable`; aşağıdaki result-status sözleşmesine tabidir ve acceptance sonucu değildir |
| `reason_code` | overall `partial/not_estimable` nedenini özetleyen stable code; ayrıntı estimand/diagnostic satırlarındadır |
| `call` | kullanıcı çağrısının güvenli, değerlendirilmeyen temsili |
| `context` | gerekli iddia/terminoloji alanlarının küçük snapshot'ı |
| `design` | n, unit, pair/cluster coverage, scale, aggregation ve fingerprint özeti |
| `plan` | question, target/comparator, reference policy, estimand, aggregation ve inference'ı içeren normalize plan |
| `estimates` | her satırı açık metric/estimand olan standart tablo |
| `diagnostics` | assumptions-check tablosu dâhil isimli diagnostic tabloları; verdict içermez |
| `missingness` | estimand-specific payda, exclusion ve failure nedenleri |
| `acceptance_evaluation` | kriter bazında `met`, `not_met`, `indeterminate` veya `not_evaluated` |
| `issues` | makine-okunur warning/info kayıtları |
| `evidence_claim` | desteklenen/desteklenmeyen sınırlı iddia ve interpretation limits |
| `provenance` | PAIR/R/backend sürümleri, metric-specific method registry, seed, RNG, zaman ve config özeti |
| `artifacts` | isteğe bağlı bootstrap draw veya plot-data; varsayılan küçük |

`estimates` minimum olarak `estimand_id`, `metric`, `estimate`, `std_error`, `conf_low`, `conf_high`, `conf_level`, `n_units`, `n_pairs`, `n_clusters`, `cluster_definition`, `aggregation_level`, `reference_policy`, `method_id`, `scale`, `unit`, `stratum`, `status` ve `reason_code` sütunlarını taşır. Satır status'u `complete`, `estimate_only`, `not_estimable` veya privacy policy uygulandığında `suppressed` olabilir. Uygulanmayan değer `NA` olabilir; fakat `status` ve `reason_code` olmadan boş/`NA` satır dönmez. `method_id`, `provenance$methods` içindeki metric definition, weights, model/ICC form, missing-data rule, CI method ve backend parameter mapping kaydına foreign key'dir.

#### Metodolojik alanların kayıpsız software mapping'i

| Metodolojik zorunluluk | `pair_result` karşılığı |
|---|---|
| `question` | `plan$question`; module contract'taki psikometrik sorunun concrete target/comparator/scope ile doldurulmuş hali |
| `n_units` | her `estimates` satırında estimand-specific; `design$counts` içinde overall analiz birimi envanteri |
| `n_pairs` | her paired estimand satırında; `design$pair_coverage` içinde aday/uygun pair özeti |
| `n_clusters` | her inferential estimand satırında; CI yoksa dahi gözlenen bağımsız cluster sayısı |
| cluster tanımı | `estimates$cluster_definition` ve normalize `plan$inference`; sampling unit, nested/higher cluster ve resample rule kayıpsız tutulur |
| `aggregation_level` | `estimates$aggregation_level` ile `plan$unit` + tam `plan$aggregation`; yalnız `response/person` etiketi değil method, weights, coverage ve missing policy de korunur |
| `reference_policy` | `plan$reference_policy` ile `context$reference`; target/comparator yönü, role, construction provenance, allowed terminology ve gold-standard evidence durumu kaydedilir |
| `assumptions_checked` | `diagnostics$assumptions`: `assumption_id`, `status` (`met`, `not_met`, `not_checkable`, `not_applicable`), `evidence`, `implication`, `issue_code` |
| metric-specific method details | `estimates$method_id` → `provenance$methods`; metric definition, weights/categories, estimator/model form, backend ve sürümü, CI ve missingness ayrıntısı |
| `interpretation_limits` | `evidence_claim$interpretation_limits`; ayrıca ilişkili machine-readable kodlar `issues` içinde |
| `warnings` | tek gerçek kaynak olan `issues[severity == "warning", ]`; `pair_warnings(x)` accessor'ı bu filtreyi döndürür, ikinci kopya saklanmaz |

`issues` metodolojik `warnings` alanını genişletir: `warning` satırları bire bir warnings karşılığıdır; `info` satırları disclosure/provenance notlarıdır. Call'ı durduran errors sonuç nesnesine dönmez. Estimability kaynaklı durumlar error değildir; sonuçta `status/reason_code` ve gerektiğinde warning olarak korunur.

#### Result-status ve estimability sözleşmesi

- `complete`: istenen/`auto` contract'taki bütün zorunlu point estimand ve istenen inference bileşenleri üretildi.
- `partial`: en az bir geçerli estimand üretildi; fakat istenen başka bir estimand veya onun zorunlu CI/diagnostic bileşeni `not_estimable` oldu. Point estimate var, CI üretilemiyorsa ilgili satır `status = "estimate_only"`, result `partial` olur. Yalnız optional presentation öğesinin bulunmaması `partial` yapmaz.
- `not_estimable`: specification ve methodology contract geçerlidir, fakat hiçbir birincil point estimand veri/design degeneracy nedeniyle hesaplanamaz. Fonksiyon normal bir `pair_result` subclass'ı döndürür; boş tablo yerine estimand satırı ve stable `reason_code` verir.

Başlangıç estimability reason registry'si `no_matched_pairs`, `insufficient_units`, `insufficient_clusters`, `single_observed_category`, `zero_variance`, `empty_stratum`, `zero_denominator`, `bootstrap_failure_limit`, `singular_model`, `nonidentifiable_variance_component` ve `multiway_inference_not_supported_v0_1` kodlarını içerir. `privacy_suppression` estimability reason değil, yalnız `suppressed` satır status'una ait disclosure reason'dır. Bu durumlar `strict` ile error'a yükseltilmez. Bilinmeyen selector, yasak metric/scale birleşimi veya çelişkili argüman ise estimability değil contract violation'dır ve typed error verir.

Raw öğrenci yanıt metni hiçbir sonuç nesnesine kopyalanmaz. Sonuçlar canonical puan tablosunu da tekrar taşımaz; `design_id`, özet ve gerekli row-key'lerle kaynağa bağlanır.

### 3.6 Ortak yöntemler

v0.1'de desteklenecek S3 yöntemleri:

- `print()` kısa kimlik, scale, n, durum, ana estimand'lar ve issues sayısını verir;
- `summary()` ana tabloları ve interpretation limits'i döndürür;
- `as.data.frame()` yalnız `estimates` tablosuna coercion yapar;
- `plot()` yalnız engine tarafından hazırlanmış plot-data'yı görselleştirir; yeni istatistik hesaplamaz;
- `autoplot()` varsa `ggplot2` Suggested dependency'sini koşullu kullanır.

`broom::tidy()` zorunlu contract değildir. Böylece core API, `broom` generic/sürümüne bağlanmaz. Kullanıcıya gerektiğinde açık `estimates(x)`, `diagnostics(x)`, `issues(x)`, `pair_warnings(x)` ve `acceptance(x)` accessor generic'leri sağlanır; `pair_warnings(x)` yalnız issues tablosunu severity'ye göre filtreler ve bunların hiçbiri kopya hesaplama yapmaz.

Object schema sürümü package SemVer'dan ayrıdır. İleride kaydedilmiş RDS nesneleri için internal `upgrade_pair_object()` gerekir; v0.1, bilinmeyen daha yeni schema'yı sessizce açmaz.

## 4. Configuration nesneleri

Uzun, serbest biçimli listeler ve magic string'ler yerine küçük doğrulanmış spec constructor'ları kullanılır. Bunlar yeni analiz değildir; on public evidence fonksiyonunun argüman sözleşmesidir.

```r
pair_scale(
  type,
  categories = NULL,
  positive_category = NULL,
  equal_spacing = FALSE,
  limits = NULL,
  label = NULL
)

pair_selector(
  source,
  rater_id = NULL,
  scoring_config_id = NULL,
  model_id = NULL,
  prompt_id = NULL,
  run_id = NULL
)

pair_reference(
  role,
  construction,
  selector = NULL,
  aggregation = NULL,
  construction_provenance = NULL,
  rationale,
  criterion_evidence = NULL
)

pair_aggregation(
  unit = c("response", "person"),
  method = c("none", "sum", "mean", "majority"),
  min_coverage = NULL,
  weights = NULL,
  missing = c("require_complete", "available_with_coverage")
)

pair_icc(
  model,
  definition,
  unit,
  target,
  aggregation
)

pair_inference(
  method = c("auto", "cluster_bootstrap", "parametric_bootstrap", "analytic", "none"),
  level = 0.95,
  reps = 2000L,
  clusters = "auto",
  strata = NULL,
  seed = "auto",
  keep_draws = FALSE,
  max_failure_rate = 0.05
)

pair_decision_policy(
  cuts,
  boundary,
  unit,
  labels,
  rounding_rule = c("none", "round", "floor", "ceiling"),
  rounding_digits = NULL,
  missing = c("error", "no_score_category", "manual_review", "complete_case"),
  no_score_label = NULL,
  higher_is_positive = TRUE,
  positive_category = NULL,
  aggregation = NULL,
  aggregation_provenance = NULL,
  cut_sweep = NULL
)

pair_privacy(
  min_cell,
  suppress_complements = TRUE,
  display_ids = FALSE
)

pair_criterion(
  criterion_id, unit, scale,
  expected_direction = c("unspecified", "higher", "lower"),
  timing, source, provenance,
  independence_status,
  independence_rationale, construct_rationale, version,
  aggregation = NULL,
  target_relation = c("independent_source", "partially_derived", "algebraic_derivative", "unknown"),
  metadata = list()
)

pair_group(
  variable, purpose, reference_level, use_authorized,
  authorization_basis, authorization_provenance,
  metadata = list()
)

pair_cut_sweep(
  values, rationale, owner, source, registered_at, version,
  registration = c("predeclared", "post_hoc"),
  provenance = list()
)

pair_criterion_evidence(
  criterion_id, source_identity, evidence_provenance,
  independence_status, independence_rationale,
  timing_relation, timing_rationale,
  construct_alignment_rationale,
  positive_class, positive_class_source, version,
  metadata = list()
)
```

`pair_scale(type = ...)` için izinli değerler `binary`, `ordinal`, `continuous`dır; ordinal scale'de sıralı `categories`, binary scale'de ayrıca `positive_category` zorunludur. `equal_spacing` yalnız ordinal scale'de anlam taşır. `pair_decision_policy()` içindeki `boundary`, `unit`, labels ve missing/no-score policy explicit contract'tır; rounding classification'dan önce uygulanır. PAIR cut'ın tarafını, karar düzeyini veya no-score davranışını tahmin etmez. Aggregation varsa `aggregation_provenance` ve operational `min_coverage` gerekir; package evrensel coverage eşiği uydurmaz.

`pair_reference()` rolleri `comparator`, `operational_reference` veya yalnız yeterli evidence ile `gold_standard`; construction değerleri `single_rater`, `computed_mean`, `computed_majority`, `external_consensus`, `external_adjudication` veya `other_precomputed`dır.

`mean`, `sum` ve `majority` açık kurallarla PAIR tarafından hesaplanabilir aggregation'lardır. **Consensus ve adjudication aggregation method değildir.** Bunlar önceden yürütülmüş human reference-construction süreçlerinin ürünüdür. `external_consensus` ve `external_adjudication` skorları canonical `ratings` tablosuna önceden üretilmiş ayrı bir `scoring_config_id` ile girer; `selector` onu seçer ve `aggregation = NULL` olur. PAIR ham rater puanlarından kendi kendine consensus/adjudicated score üretmez. Reference provenance en az process/protocol kimliği, katılımcı roller, resolution rule, tarih/sürüm ve source rating bağlantısını taşır.

`pair_privacy(min_cell = ...)` içindeki eşik kullanıcı/context disclosure policy'sinden zorunlu olarak gelir; package default'u yoktur. Bu değer yalnız çıktı disclosure/suppression kuralıdır, psikometrik sample-size veya inferential adequacy eşiği değildir.

`pair_icc()` backend-independent `pair_icc_spec` döndürür. Canonical alanlar `model`, `definition`, `unit`, `target` ve tam `pair_aggregation_spec`tir; deterministic `icc_id` yalnız bu semantik alanlardan oluşturulur, backend adı/sürümü kimliğe girmez. İzinli değerler: model için `one_way_random`, `two_way_random`, `two_way_mixed`; definition için `absolute_agreement`, `consistency`; unit için `single`, `average`; target için `named_raters`, `rater_universe`. `one_way_random` yalnız `absolute_agreement + rater_universe`; `two_way_random` yalnız `rater_universe`; `two_way_mixed` yalnız `named_raters` hedefiyle geçerlidir. `single` için aggregation method `none`; `average` için weights'siz `mean` ve explicit `min_coverage` zorunludur. ICC scale gate'i continuous veya ordinal + `equal_spacing = TRUE`dır.

Ek internal/public constructor aileleri `pair_reference()`, `pair_facet()`, `pair_robustness_expectation()` ve `pair_acceptance_criterion()` olur. Bir acceptance criterion şu alanları zorunlu tutar: `id`, `module`, tam estimand/metric, scope, operator, threshold/tolerance, uncertainty rule, minimum coverage, missing policy, rationale, owner, version, registration time ve kullanıcının `predeclared`/`post_hoc` beyanı. PAIR bu zamanlamayı dışarıdan doğruladığını iddia etmez; beyanı değişmeden raporlar.

Spec nesneleri character shorthand kabul edebilir, fakat public fonksiyonun başında tek canonical nesneye çevrilir. Shiny aynı constructor'ları kullanır.

## 5. On fonksiyonun gerçek R API'si

### 5.1 Ortak API kuralları

- Evidence fonksiyonlarının ilk argümanı daima `design` ve türü `pair_design` olur.
- `audit_context()` data almaz; `audit_design()` context ve data'yı birleştirir.
- Target/comparator seçimleri `pair_selector()` veya doğrulanabilir tekil character shorthand ile yapılır; bare column expression kullanılmaz.
- `metrics = "auto"`, scale ve methodology contract'ın izin verdiği kapalı metric setini seçer. Kullanıcı açık metric isterse aynı gate'ler uygulanır.
- `inference` her modülde aynı `pair_inference` nesnesidir.
- Context'teki eşleşen acceptance criteria otomatik değerlendirilir; fonksiyona geçici threshold argümanı eklenmez.
- `NULL`, “context/design'dan tek anlamlı değer çıkar” demektir. Birden fazla anlamlı seçenek varsa fonksiyon tahmin yürütmek yerine typed error verir.
- Hiçbir API `force`, genel `na.rm`, `quietly_ignore` veya sonuç değiştirici `...` taşımaz.

#### Ortak metric-selection sözleşmesi

Üç M3 fonksiyonu aynı versioned normalizer'ı kullanır:

- `metrics = "auto"`: yalnız registry'deki scale/mode-specific auto bundle;
- `metrics = c("auto", "optional_metric")`: auto bundle + explicit ve eligible optional metric;
- `metrics = c("metric_a", "metric_b")`: yalnız explicit requested eligible metric seti.

Metric identifier'ları tekrarlarından arındırılır ve registry'nin canonical sırasına getirilir. Dolayısıyla `c("rmse", "mae")` ile `c("mae", "rmse")` aynı `pair_metric_selection`, selection ID ve analysis plan üretir. `"auto"` ile `c("auto", "category_step_distance")` farklı plandır. Bilinmeyen explicit metric contract error; bilinen fakat module × scale × equal-spacing × mode açısından yasak metric `scale_metric_mismatch` typed error'ıdır. Optional package availability normalizer girdisi değildir ve auto plan'ı değiştiremez. Canonical seçim `plan$metric_selection`, exact definition/method-ID kayıtları `plan$metric_selection$method_contracts`, dispatch satırı ve registry sürümü `plan$auto_dispatch` altında tutulur.

#### Deterministik `auto` dispatch sözleşmesi

`auto`, kurulu Suggested package'lara veya veri sonucunun büyüklüğüne göre değişen heuristic değildir. Dispatch girdileri yalnız normalize `module × scale × equal_spacing × design eligibility × context policy`dir. Seçilen bundle `plan$auto_dispatch` altında registry sürümü ve karar satırıyla kaydedilir.

| Modül / scale | `auto` point-estimand ve zorunlu diagnostic bundle'ı | Ek design gate |
|---|---|---|
| Agreement / binary | exact agreement, 2×2 table, Cohen κ | paired target–comparator |
| Agreement / ordinal, `equal_spacing = FALSE` | exact, adjacent, linear-weighted κ, quadratic-weighted κ, transition matrix | ordered categories |
| Agreement / ordinal, `equal_spacing = TRUE` | önceki bundle + MAE + RMSE | explicit equal-spacing |
| Agreement / continuous | mean paired difference, MAE, RMSE, Lin CCC, Bland–Altman mean/LoA | paired numeric scores |
| Differences / binary veya ordinal non-equal | higher/equal/lower, transition probabilities, conditional transition, spread/compression ve extreme-category movement tabloları | comparator categories ve matched pairs |
| Differences / ordinal equal veya continuous | mean/median signed difference, MAE, RMSE, conditional mean difference, calibration intercept/slope, spread/compression ve BA trend | numeric-distance contract |
| Stability / scale-uygun | ilgili agreement bundle + `response_switch_rate`, scale-appropriate `transition_information`, `facet_pair_coverage`; numeric-distance scale'de ayrı `within_response_range`, `within_response_sd`, `within_response_mad` | explicit `mode`, varied/held facets ve repeats; RC auto değildir |
| Robustness / binary veya ordinal non-equal | invariance için exact/transition; change expectation için `expected_change_detection_rate` ve yalnız higher/lower direction için `direction_compliance` | context-linked original–perturbed family + `construct_review_status="approved"` expectation |
| Robustness / ordinal equal veya continuous | önceki expectation oranları + signed/absolute Δ dağılımı | numeric-distance contract |
| Relations | aşağıdaki method table'ındaki tek association estimand; comparator varsa dependent contrast | criterion ve aynı aggregation level |
| Groups | eligible agreement + differences; decision policy varsa decision; non-scored status varsa failure tabloları | predeclared group + disclosure policy |
| Decisions | decision agreement, transition matrix, directional/asymmetric switch ve net decision difference | operational aggregation + cut/boundary policy |

Agreement `auto` bundle'ına Gwet AC1/AC2, ICC, Pearson/Spearman veya optional adapter metric'i girmez. Binary AC1'in stable ID'si `gwet_ac1`; ordinal AC2'nin explicit weight-bearing ID'leri `gwet_ac2_linear` ve `gwet_ac2_quadratic`dır. ICC yalnız explicit `icc = pair_icc(...)` ile; `category_step_distance` yalnız explicit metric talebiyle eklenir. Human benchmark yalnız context'te belirli `pair_reference`/benchmark selector'ı önceden atanmışsa `auto` ile aynı joint resample'a girer; yalnız veride bir human config bulunması seçim için yeterli değildir.

`score_relations(method = "auto")` kararı:

| Target/criterion scale birleşimi | Method |
|---|---|
| herhangi bir ordinal non-equal değişken | Spearman |
| bir binary, bir continuous/equal-spacing değişken | point-biserial |
| iki binary değişken | Pearson, binary coding/positive categories method details'te açık |
| iki continuous/equal-spacing değişken | Pearson |

`group_diagnostics(evidence = "auto")` yalnız prerequisites'i karşılayan tek evidence family'yi versioned preference tablosuyla seçer: agreement → differences → failures → decisions. Inapplicable family hata veya eksik estimand sayılmaz. Buna karşılık planlanmış bir bileşenin geçerli selectors'a rağmen veride hesaplanamaması `partial/not_estimable` sözleşmesine girer. `decision_concordance()` classification metric'lerini yalnız `reference_policy$role = "gold_standard"`, validated criterion evidence, positive class ve uygun classification design birlikte varsa ekleyebilir; aksi halde tarafsız directional discordance dili kullanır.

Optional adapter kurulumu `auto` metric setini değiştirmez. Aynı design ve context, farklı library kurulumlarında aynı analysis plan'ı üretir; yalnız açıkça istenmiş optional metric eksik backend nedeniyle typed dependency error verebilir.

### 5.2 `audit_context()` → `pair_context`

```r
audit_context(
  purpose,
  construct,
  population,
  intended_use,
  stakes,
  ai_role,
  scale,
  reference = NULL,
  aggregation = NULL,
  decision_policy = NULL,
  groups = NULL,
  external_criteria = NULL,
  facets = NULL,
  robustness = NULL,
  acceptance_criteria = list(),
  provenance_requirements = NULL,
  plan_status = c("exploratory", "confirmatory"),
  metadata = list()
)
```

`stakes` yalnız `low`, `moderate`, `high`; `ai_role` yalnız `research`, `quality_assurance`, `second_rater`, `primary`, `sole` değerlerinden biri olabilir ve ikisi de explicit verilmelidir. `scale` doğrulanmış bir `pair_scale` olmalıdır. `reference = NULL` agreement/difference analizini engellemez; yalnız reference-yüklü dili kapatır. Varsayılan `plan_status = "exploratory"`dır; PAIR bir çağrıyı sessizce confirmatory saymaz. `metadata` atomic vector, liste ve data-frame benzeri inert veri içerebilir; function, formula, environment veya external pointer içeremez.

### 5.3 `audit_design()` → `pair_design`

```r
audit_design(
  data,
  context = NULL,
  scale = NULL,
  mapping = NULL,
  format = c("auto", "bundle", "flat"),
  response_id_policy = c("require", "derive_person_item"),
  rating_id_policy = c("derive_from_keys", "require"),
  duplicate_policy = "error",
  strict = TRUE
)
```

`data`, canonical `pair_data`, named table bundle veya convenience flat long data frame olabilir. `format = "auto"` dispatch'i yalnız class/shape'a bakar: `pair_data` → `bundle`; data frame → `flat`; zorunlu canonical table adlarını taşıyan named list → `bundle`; diğer/ambiguous object → contract error. Sütun içeriğine bakarak format tahmini yapılmaz. `mapping` external sütun adından canonical alana giden isimli character vector/list'tir; tidyselect kabul edilmez. `scale`, yalnız `context = NULL` fallback'ında zorunlu bir `pair_scale`dır; context verilmişse `NULL` kalır veya context scale'iyle bire bir aynı olmalıdır. PAIR puan kodlarına bakarak binary/ordinal/continuous veya equal-spacing varsaymaz. `derive_person_item`, yalnız `person_id + item_id` kombinasyonu gerçekten özgünse `response_id` üretir ve bunu normalization log'una yazar. `derive_from_keys`, duplicate denetiminden sonra kararlı rating-cell anahtarından deterministik `rating_id` üretir; input satır numarasını kimlik yapmaz. v0.1'de tek duplicate policy `error`dır; argümanın bulunması future contract'ı açık eder, otomatik ortalamaya izin vermez.

`context = NULL`, yalnız CLI için dondurulmuş metodolojik fallback'tir. Fonksiyon explicit `scale` ve canonical data bilgisinden `status = "incomplete"` bir minimal `pair_context` üretir ve `context_incomplete` warning'ini design ile bütün sonuçlarda kalıcı tutar. Eksik context'i tahmin ederek tamamlamaz; reference/gold-standard dili, acceptance evaluation, decision policy, robustness expectation, group iddiası ve facet universe gibi bağlama bağımlı yollar ilgili bilgi yoksa bloklanır. Shiny workflow tam `pair_context` olmadan evidence çalıştırmaz.

`strict = TRUE`, yalnız §7'deki versioned strict allowlist'te bulunan input-normalization warnings'ini design-construction error'ına yükseltebilir. `context_incomplete` ve yorum/provenance warnings'i bu allowlist'te değildir. Structural/relational errors hiçbir strict ayarında geçilemez veya düşürülemez.

### 5.4 `score_agreement()` → `pair_agreement`

```r
score_agreement(
  design,
  target,
  comparator,
  metrics = "auto",
  unit = c("response", "person"),
  aggregation = NULL,
  human_benchmark = c("auto", "none"),
  icc = NULL,
  stratify_by = NULL,
  inference = pair_inference()
)
```

- `unit = "person"` için `aggregation` zorunlu veya context'te tekil olmalıdır.
- `icc` ancak `pair_icc()` ile üretilmiş ve model, definition, unit, target ve operational aggregation kararlarının tümünü taşıyan `pair_icc_spec` olabilir. Constructor mantıksal tasarım kombinasyonunu; analysis-plan gate scale'i; backend registry ise production-support kombinasyonunu ayrı ayrı doğrular.
- `human_benchmark = "auto"`, yalnız context'te explicit benchmark selector/reference-construction atanmış ve design'da eşleşmişse aynı resample içinde üretir; veriye bakıp human config seçmez veya benchmark uydurmaz.
- Ordinal `equal_spacing = FALSE` gate'i metric seçildikten sonra değil plan oluşturulurken uygulanır.

### 5.5 `score_differences()` → `pair_differences`

```r
score_differences(
  design,
  target,
  comparator,
  metrics = "auto",
  unit = c("response", "person"),
  aggregation = NULL,
  diagnostics = "auto",
  standardize = c("none", "comparator_sd", "pooled_sd"),
  by = NULL,
  inference = pair_inference()
)
```

`category_step_distance`, ordered ordinal scale'de yalnız `metrics` üzerinden explicit seçilir; category sıra indekslerinin mutlak basamak uzaklığıdır, score-unit difference/MAE değildir ve equal-spacing iddiası taşımaz. `diagnostics = "auto"` scale'e göre ayrı `conditional_transition_pattern`, `spread_compression_pattern` ve `extreme_category_inward_movement` tablolarını üretir. Continuous/equal-spacing durumda ayrıca conditional mean difference açılır. Bu diagnostic'ler bir sayaca veya “central tendency detected” verdict'ine birleştirilmez; `category_step_distance` diagnostics listesine gizlenmez.

### 5.6 `score_stability()` → `pair_stability`

```r
score_stability(
  design,
  target,
  mode,
  vary,
  hold_constant = NULL,
  comparison = c("pairwise", "reference"),
  reference_level = NULL,
  metrics = "auto",
  unit = c("response", "person"),
  aggregation = NULL,
  pooling = c("none", "predeclared"),
  inference = pair_inference()
)
```

`mode`, explicit `repeatability` veya `reproducibility` olmalıdır; fonksiyon sessiz varsayım yapmaz. `vary` bir veya daha çok named facet'tir. `hold_constant`, iddianın parçası olarak sonuçta yazılır; design'dan tekil çıkarılamıyorsa zorunludur. `pooling = "predeclared"` yalnız context'te tanımlı pool'u kullanır. Model/prompt/run yüzdeleri otomatik tek “instability” oranında toplanmaz.

`score_stability()` observed named-condition evidence üretir. ICC, variance components ve `lme4` stability backend'i bu API'de yoktur; random-facet decomposition experimental `score_gstudy()` ownership'inde kalır ve M5 kapsamı genişlemez. `within_response_range`, `within_response_sd` ve `within_response_mad` yalnız numeric-distance eligible scale'de ayrı auto diagnostic'lerdir.

Versioned method registry exact tanımları şöyledir:

```text
within_response_range_i = max_j(y_ij) - min_j(y_ij)
within_response_sd_i    = sqrt(sum_j (y_ij - mean(y_i))^2 / (n_i - 1)), n_i >= 2
within_response_mad_i   = median_j |y_ij - median(y_i)|
```

MAD raw median absolute deviation'dır; normal-consistency multiplier yoktur. Üç diagnostic response-level distribution olarak kalır ve composite stability score üretmez.

`repeatability_coefficient` yalnız explicit metric, yalnız `mode = "repeatability"` ve continuous/ordinal-equal scale'de eligible'dır. Registry tanımı:

```text
s_w^2 = sum_i sum_j (y_ij - mean(y_i))^2 / sum_i (n_i - 1)
RC95  = stats::qnorm(.975) * sqrt(2) * sqrt(s_w^2)
```

RC95 tek stability score, generic reliability coefficient veya universal acceptance threshold değildir. M2 design-aware bootstrap CI kullanılır; insufficient repeats/degenerate within variance `partial/not_estimable` yoludur. Reproducibility mode metric'i reddeder.

### 5.7 `score_robustness()` → `pair_robustness`

```r
score_robustness(
  design,
  target,
  condition_ids = NULL,
  expectation = "context",
  weighting = c("per_original", "per_pair"),
  by = "perturbation_type",
  metrics = "auto",
  inference = pair_inference()
)
```

`expectation = "context"` için authoritative kaynak `context$robustness`dır; canonical `conditions` alanları denormalized analysis manifest'tir ve varsa bire bir eşleşir. Uyuşmazlık `robustness_expectation_conflict` ile bloklanır. Değişim beklenen koşullarda metrikler `expected_change_detection_rate` ve yalnız higher/lower expectation için `direction_compliance` adlarını kullanır; `either` yapay başarı üretmez. `sensitivity` yalnız uygun gold-standard classification sözleşmesinde kullanılabilir ve robustness çıktısının adı olamaz.

### 5.8 `score_relations()` → `pair_relations`

```r
score_relations(
  design,
  target,
  criteria,
  comparator = NULL,
  aggregation = NULL,
  method = c("auto", "pearson", "spearman", "point_biserial"),
  contrast = !is.null(comparator),
  by = NULL,
  inference = pair_inference()
)
```

`criteria` canonical `criterion_id` değerleridir ve context'teki validated `pair_criterion_spec` koleksiyonuna bağlanır. Bir çağrıdaki bütün criterion'lar aynı unit ve target aggregation contract'ını paylaşır; mixed unit `criterion_unit_mismatch` error'ıdır. Criterion person düzeyindeyse response puanlarının nasıl aggregat edildiği spec'te explicit olmalıdır. `auto` criterion scale'dan binary→point-biserial, ordinal→Spearman, continuous→Pearson çözülür. Polychoric/polyserial v0.1 method değildir, future/v0.2 adapter candidate'dır. `contrast = TRUE`, bağımlı ilişkilerin farkını aynı bootstrap örneğinde hesaplar; association validity/gold verdict'i değildir.

### 5.9 `group_diagnostics()` → `pair_group_diagnostics`

```r
group_diagnostics(
  design,
  target,
  comparator,
  groups,
  evidence = "auto",
  conditional = TRUE,
  decision_policy = NULL,
  by = NULL,
  privacy = NULL,
  inference = pair_inference()
)
```

`groups` context'te validated `pair_group_spec` ile önceden ilan edilmiş person-level sütun adlarıdır; reference level ve user authorization attestation gözlenen design'a karşı doğrulanır. `evidence` yalnız `auto`, `agreement`, `differences`, `failures`, `decisions` kabul eder. `auto`, versioned preference/eligibility tablosuyla tek evidence family'ye çözülür; category-step evidence argümanına gizlenmez ve v0.1 group API'sinden defer edilmiştir. `privacy = NULL`, context'teki zorunlu disclosure policy'yi kullanır; politika yoksa `privacy_policy_required` error'ı verir, sabit `min_cell` uydurmaz. Bu işlev formal DIF veya fairness verdict'i değildir. Suppression tek centralized ledger ile bütün public result/artifact yüzeyine uygulanır.

### 5.10 `decision_concordance()` → `pair_decision_concordance`

```r
decision_concordance(
  design,
  target,
  comparator,
  policy = NULL,
  cut_sweep = NULL,
  groups = NULL,
  inference = pair_inference()
)
```

`policy = NULL`, context'teki tek operational policy'yi kullanır; policy yoksa analiz bloklanır. `cut_sweep` yalnız policy'deki predeclared `pair_cut_sweep_spec$values` subset'i olabilir; kayıt yoksa `cut_sweep_not_registered` typed error'ı verir. PAIR cut optimize/seçmez; bütün sweep sonuçları sensitivity analysis'tir. `false`, `sensitivity`, `specificity`, `accuracy`, `PPV` veya `NPV` adları fonksiyon argümanıyla açılamaz; validated criterion evidence + positive class + classification-design gate gerekir.

### 5.11 `score_gstudy()` → `pair_gstudy` (experimental)

```r
score_gstudy(
  design,
  target,
  object,
  random_facets,
  fixed_facets = NULL,
  replicate = NULL,
  template = c("auto", "one_facet", "two_facet", "person_item_condition"),
  decision = c("relative", "absolute", "both"),
  composite = NULL,
  inference = pair_inference(method = "auto"),
  control = NULL
)
```

- `object` yalnız `person_id` olabilir; `random_facets` bir veya iki all-random facet içerir. v0.1'de `replicate` yalnız `NULL` olabilir.
- `template = "auto"` şu öncelikli registry'yi kullanır: object `person_id` ve random facets `item_id` + `rating_conditions.condition_id` ile eksiksiz eşlenmiş scoring condition içeriyorsa `person_item_condition`; aksi halde complete fully crossed iki random facet varsa `two_facet`; aksi halde complete fully crossed tek random facet varsa `one_facet`; diğer/ambiguous/nested/fixed/mixed/sparse/incomplete design `analysis_contract_violation` typed error'ıdır. Dispatch formül aramaz ve observed fit'e bakmaz.
- Named model/prompt fixed iken random facet gibi sessizce yeniden sınıflanmaz; bütün destekli template'lerde fixed facet unsupported'dur.
- `control = NULL`, deterministik olarak `pair_g_control()` defaults'una çözülür; non-`NULL` control yalnız belgelenmiş `pair_g_control` nesnesi olabilir. Backend'e serbest `...` aktarılmaz.
- Sonuç her zaman experimental lifecycle bilgisini, variance-boundary/singularity diagnostics'i ve estimand universe'ünü taşır.
- D-study, generalized ordinal/binary G, PRMSE veya latent-reference bu API üzerinden gizlice açılmaz.

Pre-M5 final contract:

- `composite = NULL` v0.1'de tek desteklenen değerdir: eligible mevcut tasarımdaki unique random-facet düzeylerinin eşit ağırlıklı aritmetik ortalaması için current-design coefficient. Non-`NULL`, `gstudy_composite_unsupported` error'ıdır. Custom weights, alternative facet counts ve optimum-design araması yoktur.
- `replicate` v0.1'de yalnız `NULL` olabilir. Explicit replicate/run facet `gstudy_replicate_unsupported` error'ıdır. Aynı object × random-facet hücresinde birden çok rating kalması `gstudy_duplicate_run_unaggregated` error'ıdır; yalnız önceden kayıtlı aggregation provenance ile analizden önce tek gözleme indirilmiş veri kabul edilir.
- Bütün destekli template'ler complete, tam çapraz ve all-randomdır: `one_facet` için `person × facet`, `two_facet` için `person × facet_A × facet_B`, `person_item_condition` için `person × item × condition`. Template C'nin `condition_id` facet'i yalnız `rating_conditions.condition_id`den gelir; prompt/model/response/source proxy'si, extension column, default condition veya robustness `conditions` join'i yoktur. Her eligible rating'in mapping'i, `scoring_conditions` dictionary karşılığı ve context'te predeclared random `item_id`/`condition_id` facets gerekir. Nested veya mixed-role iki-facet tasarım v0.1 experimental scope dışındadır; non-`NULL` `fixed_facets` `gstudy_fixed_facet_unsupported` error'ıdır; named düzeyler ayrı analiz edilir.

`pair_g_control()` final public contract'ı:

```r
pair_g_control(
  optimizer = "nloptwrap",
  maxeval = 100000L,
  xtol_abs = 1e-8,
  ftol_abs = 1e-8,
  singular_tol = 1e-4
)
```

Tek v0.1 whitelist optimizer'ı `nloptwrap`tır. Mapping:

```r
lme4::lmerControl(
  optimizer = "nloptwrap",
  calc.derivs = TRUE,
  optCtrl = list(
    algorithm = "NLOPT_LN_BOBYQA",
    maxeval = maxeval,
    xtol_abs = xtol_abs,
    ftol_abs = ftol_abs
  )
)
```

Model `REML = TRUE` ile fit edilir. Optimizer fallback, `bobyqa`, `Nelder_Mead`, `nlminbwrap` ve arbitrary `optCtrl` passthrough yoktur. Convergence failure başka optimizer ile yeniden denenmez. Singularity `lme4::isSingular(fit, tol = singular_tol)` ile değerlendirilir. `lme4` sürümü, optimizer, algorithm, bütün control değerleri ve fallback'in kapalı oluşu result provenance'da saklanır.

Machine-readable method/component contract'ı:

| Template | Method ID | `lme4` random terms; residual mapping | Current-design divisors |
|---|---|---|---|
| `one_facet` | `pair_gstudy_one_facet_reml_v1` | `P`, `F`; residual = `PF,e` | `n_f`: eligible unique observed facet count |
| `two_facet` | `pair_gstudy_two_facet_reml_v1` | `P`, `A`, `B`, `P:A`, `P:B`, `A:B`; residual = `PAB,e` | `n_a` / `n_b`: eligible unique observed facet_A / facet_B count |
| `person_item_condition` | `pair_gstudy_person_item_condition_reml_v1` | `P`, `I`, `C`, `P:I`, `P:C`, `I:C`; residual = `PIC,e` | `n_i` / `n_c`: eligible unique observed item / condition count |

Template A/B coefficients:

| Template | relative error `delta²` | absolute error `Delta²` | G / Φ |
|---|---|---|---|
| `one_facet` | `sigma²_PF,e/n_f` | `(sigma²_F + sigma²_PF,e)/n_f` | `sigma²_P/(sigma²_P + delta²)` / `sigma²_P/(sigma²_P + Delta²)` |
| `two_facet` | `sigma²_PA/n_a + sigma²_PB/n_b + sigma²_PAB,e/(n_a*n_b)` | `sigma²_A/n_a + sigma²_B/n_b + sigma²_AB/(n_a*n_b) + sigma²_PA/n_a + sigma²_PB/n_b + sigma²_PAB,e/(n_a*n_b)` | `sigma²_P/(sigma²_P + delta²)` / `sigma²_P/(sigma²_P + Delta²)` |

Template C coefficients:

| Alan | Frozen değer |
|---|---|
| method ID | `pair_gstudy_person_item_condition_reml_v1` |
| model | `Y_pic = mu + P + I + C + PI + PC + IC + PIC,e` |
| `lme4` random terms | `P`, `I`, `C`, `P:I`, `P:C`, `I:C`; residual = `PIC,e` |
| `n_i` / `n_c` | eligible unique observed item / condition count |
| relative error `delta²` | `sigma²_PI/n_i + sigma²_PC/n_c + sigma²_PIC,e/(n_i*n_c)` |
| absolute error `Delta²` | `sigma²_I/n_i + sigma²_C/n_c + sigma²_IC/(n_i*n_c) + sigma²_PI/n_i + sigma²_PC/n_c + sigma²_PIC,e/(n_i*n_c)` |
| G | `sigma²_P/(sigma²_P+delta²)` |
| Φ | `sigma²_P/(sigma²_P+Delta²)` |

Zero/undefined denominator `not_estimable + zero_denominator`; negative component `not_estimable + nonidentifiable_variance_component` olur. Component'ler truncate/drop/reclassify edilmez. Boundary zero korunur ve singularity diagnostics'te görünür. G relative, Φ absolute decision estimand'ıdır; overall reliability verdict yoktur.

## 6. Canonical veri şeması

### 6.1 Tek flat tablo değil, ilişkisel bundle

Engine'in canonical girişi `pair_data` adlı ilişkisel bundle'dır. Kullanıcı kolaylığı için flat long tablo kabul edilir; fakat `audit_design()` onu aşağıdaki tablolara normalize eder. Böylece person-level group/criterion alanları her rating satırında tekrar edilmez ve scoring provenance tek bir config üzerinden yönetilir.

```r
pair_data(
  responses,
  ratings,
  scoring_configs,
  persons = NULL,
  items = NULL,
  criteria = NULL,
  conditions = NULL,
  scoring_conditions = NULL,
  rating_conditions = NULL
)
```

v0.1'de bir `pair_design` **tek bir scale contract** taşır. Bir dosyada uyumsuz birden çok scale varsa kullanıcı ayrı design'lar kurar veya context'te savunulmuş aggregation yapar; paket bunları otomatik standardize etmez.

### 6.2 `responses` — zorunlu

| Sütun | Tür | Kural |
|---|---|---|
| `response_id` | character | unique, non-missing |
| `person_id` | character | non-missing |
| `item_id` | character | non-missing |
| `form_id` | character | optional |
| `task_id` | character | optional |

Raw response metni canonical core için gerekli değildir ve varsayılan olarak alınmaz. Kullanıcı ek metadata tutarsa sonuç/provenance çıktısına taşınmaz.

### 6.3 `ratings` — zorunlu

| Sütun | Tür | Kural |
|---|---|---|
| `rating_id` | character | unique, non-missing |
| `response_id` | character | `responses` foreign key |
| `scoring_config_id` | character | `scoring_configs` foreign key |
| `score` | numeric/ordered input | context scale'e normalize edilir |
| `rating_status` | character | `scored`, `unscored`, `parse_failure`, `provider_failure`, `excluded` |
| `run_id` | character | optional replicate/occasion kimliği |
| `batch_id` | character | optional |
| `time_id` | character/date-time | optional, timezone korunur |
| `exclusion_reason` | character | status `excluded` ise zorunlu |

`score` yalnız `rating_status = "scored"` iken non-missing olmalıdır. Missing score ile operational scoring failure aynı şey sayılmaz.

### 6.4 `scoring_configs` — zorunlu

| Alan grubu | Çekirdek alanlar |
|---|---|
| Kimlik | `scoring_config_id`, `source`, `rater_id` |
| AI modeli | `provider`, `model_id`, `model_version`, `interface` |
| Prompt/rubric | `prompt_id`, `prompt_version`, `rubric_id`, `rubric_version` |
| Decoding | `temperature`, `top_p`, `seed` |
| İşlem politikası | `retry_policy`, `parsing_policy`, `fallback_policy`, `aggregation_policy` |
| Süreç | `scored_at`, `batch_id`, `preprocessing_version` |
| Score origin | `score_origin`, optional `construction_process_id`, `construction_protocol_version` |

`source` minimum `human` ve `ai` değerlerini destekler. `score_origin`, `individual_rating`, `pair_computed_aggregation`, `external_consensus` veya `external_adjudication` değerlerinden biridir. Son iki origin için construction provenance zorunludur ve PAIR bu score'u raw rater satırlarından hesaplamaz. Human satırlarında AI alanları not-applicable olabilir; bunun anlamı boş alan değil schema düzeyinde `not_applicable` durumudur. Aynı `scoring_config_id` farklı manifest değerlerine bağlanamaz.

### 6.5 Optional tablolar

| Tablo | Anahtar ve amaç |
|---|---|
| `persons` | unique `person_id`; context'te ilan edilmiş group sütunları |
| `items` | unique `item_id`; form/domain/task metadata |
| `criteria` | `criterion_id`, `unit` (`person`/`response`), `unit_id`, `value`, optional `time_id` |
| `conditions` | perturbation family ve original–perturbed eşleştirmesi |
| `scoring_conditions` | unique scoring-protocol `condition_id` ve non-empty presentation `condition_label` |
| `rating_conditions` | zero-or-one `rating_id → scoring_conditions.condition_id` mapping; primary key `rating_id` |

`conditions` minimum olarak `condition_id`, `original_response_id`, `perturbed_response_id`, `perturbation_type`, `expected_behavior` (`invariant`/`change`), `expected_direction`, `construct_review_status` ve `family_id` taşır. `expected_direction`, invariance için `not_applicable`; change için `higher`, `lower` veya gerekçeli `either` olabilir.

`scoring_conditions` ve `rating_conditions`, robustness `conditions` tablosundan ayrıdır. `scoring_conditions.condition_id` scoring protocol/setting düzeyini, `rating_conditions` ise bu düzey ile tekil rating arasındaki explicit ilişkiyi temsil eder. Bir `rating_id` en fazla bir scoring condition'a bağlanır; Template C'de seçilen her scored rating için mapping zorunludur. Condition label yalnız presentation/provenance içindir; facet identity ve crossing `condition_id` ile kurulur.

### 6.6 Flat import normalizasyonu

Bir flat data frame en az methodolojik şartnamedeki `person_id`, `item_id`/`response_id`, `score`, `source` ve `rater_id` alanlarını sağlar. Model/prompt/rubric/provenance sütunlarının unique kombinasyonlarından `scoring_configs` üretilir; response alanları `responses` tablosuna ayrılır.

Normalizasyon:

1. Sütun adlarını yalnız explicit `mapping` ile eşler.
2. Character kimlikleri kayıpsız korur; örneğin `"001"` aynı kalır. Numeric kimlikler yalnız §6.7 sözleşmesiyle character'a çevrilir; numeric `1`den daha önce kaybolmuş leading zero geri üretilemez.
3. Ordinal label'ları `pair_scale(categories = ...)` sırasına göre normalize eder; alfabetik sıralama yapmaz.
4. Eksik `rating_id`yi yalnız doğrulanmış rating-cell key'den deterministik türetir; input satır numarası hiçbir policy'de kimlik olmaz.
5. Üretilen her alanı `normalization_log` içinde source column, rule ve affected count ile kaydeder.
6. Canonical tabloları anahtarlara göre deterministik sıralar; input row order estimand'ı veya auto seed'i değiştirmez.
7. Veri düzeltmez, değer winsorize etmez, score standardize etmez ve duplicate rating'leri aggregate etmez.

### 6.7 Canonicalization ve fingerprint sözleşmesi

Fingerprint R'ın genel `serialize()` çıktısından doğrudan alınmaz. PAIR, `canonicalization_version` ile sürümlenen kendi typed byte payload'ını üretir ve SHA-256 hash hesaplar.

| Alan | v0.1 canonical kuralı |
|---|---|
| ID | canonical tür character'dır; exact UTF-8 code point ve whitespace korunur, trim/case-fold yapılmaz |
| Numeric ID input | yalnız finite integer-like değer character'a çevrilebilir; dönüşüm loglanır |
| Factor ID | label kullanılır, internal integer code kullanılmaz |
| Ordered score | label'lar context `categories` ile exact eşlenir; context sırası canonical sıradır |
| Missing | R `NA` typed missing tag'idir; `""` ve literal `"NA"` gerçek character değer olarak kalır |
| `not_applicable` | value `NA` + ayrı field-status tag'i `not_applicable`; ordinary missing ile aynı hash olmaz |
| Numeric score/metadata | finite IEEE-754 value big-endian bytes; `-0` canonical `0`; `NaN`/`Inf` core analiz alanlarında invalid |
| Timestamp | explicit offset/timezone varsa UTC integer microseconds + original timezone metadata |
| Table order | sabit registry: `responses`, `ratings`, `scoring_configs`, `persons`, `items`, `criteria`, `conditions`, `scoring_conditions`, `rating_conditions` |
| Column order | önce versioned canonical schema sırası; extension columns UTF-8 byte adına göre sıralı |
| Row order | declared primary/foreign keys üzerinde deterministic lexicographic sort |
| String encoding | UTF-8 ve length-prefixed; v0.1 Unicode normalization veya whitespace normalization yapmaz |

Character `"001"` kayıpsız korunur. Numeric `1`den daha önce kaybolmuş leading zero geri üretilemez ve PAIR bunun `"001"` olması gerektiğini keşfedemez. Numeric ID geldiğinde `id_numeric_coercion_unacknowledged` warning'i ve normalization log'u üretilir; `strict = TRUE` bunu error yapar. Kullanıcı mapping'de ID semantiğinin gerçekten numeric olduğunu explicit onaylarsa canonical `"1"` kabul edilir. Dönüşüm collision'ı veya non-integer/non-finite numeric ID her durumda error'dır.

Ordered factor label seti context categories ile uyuşmazsa `scale_value_mismatch` error'ıdır. Label seti aynı, yalnız factor order farklıysa context sırası kullanılır ve `ordered_factor_order_mismatch` oluşur; strict allowlist davranışı uygulanır. Visually identical fakat farklı Unicode code point dizileri v0.1'de farklı ID'dir; bu cross-platform belirsizlik değil farklı input olarak kaydedilir.

Timezone/offset içermeyen timestamp parse edilerek yerel saate varsayılmaz. Raw değer ve `timestamp_timezone_unspecified` warning'i korunur; bu eksik provenance diğer analizleri otomatik bloklamaz. Ancak timestamp bir time/occasion facet'i veya ordering için gerekliyse analysis contract tamamlanana kadar ilgili plan error verir. Ambiguous/nonexistent daylight-saving zamanı sessizce düzeltilmez.

Hash kimlikleri:

```text
data_fingerprint = SHA256("PAIR-data" || canonicalization_version || canonical table bytes)
context_id       = SHA256("PAIR-context" || canonicalization_version || context schema bytes)
design_id        = SHA256("PAIR-design" || design_schema_version || design_contract_version ||
                          data_fingerprint || context_id)
analysis_id      = SHA256("PAIR-analysis" || design_id || normalized plan bytes ||
                          auto_dispatch_version || estimand_contract_version ||
                          inference_contract_version || backend_id || backend_version)
```

`provenance` full PAIR/R/package versionsini ayrıca taşır; ilgisiz bir print-only patch release analysis ID'yi değiştirmez. Aynı canonicalization/schema/estimand-contract/backend sürümlerinde aynı semantic input için **PAIR'ın desteklediği R sürümleri ve üç OS arasında** aynı ID vaat edilir ve golden fixture ile test edilir. Canonicalization, schema, estimand contract veya backend sürümü değişirse cross-version ID equality vaat edilmez; eski ve yeni kimlik birlikte migration log'una yazılır. Fingerprint cache/provenance kimliğidir, anonimleştirme veya cryptographic privacy garantisi değildir.

## 7. Validation sistemi

Validation tek bir büyük fonksiyon değil, aynı issue registry'yi kullanan beş aşamadır:

| Aşama | Denetim |
|---|---|
| Structural | tablo/sütun varlığı, tip, izinli enum, unique key |
| Relational | foreign key, response–person–item tutarlılığı, config kimliği |
| Semantic | scale/category, source, facet, provenance ve expectation anlamı |
| Design | pairing, crossing/nesting, confounding, coverage, dependency |
| Analysis-specific | seçilen target/comparator/metric/inference planının estimability'si |

Her check saf bir fonksiyon gibi `pair_issue` satırları döndürür. Public boundary bunları birleştirir; aynı code/entity tekrar tekrar console'a basılmaz.

Standart issue tablosu:

| Sütun | İçerik |
|---|---|
| `severity` | `error`, `warning`, `info` |
| `code` | kararlı machine-readable kod |
| `stage` | validation aşaması |
| `module` | ilgili modül veya `core` |
| `table` / `column` | hata konumu |
| `entity_ids` | sınırlı örnek; tüm öğrenci kimliklerini dökmez |
| `n_affected` | etkilenen satır/birim sayısı |
| `message` | kullanıcı mesajı |
| `hint` | düzeltme önerisi |
| `details` | developer/debug metadata; inert ve sınırlı |

### Error ile `not_estimable` sınırı

| Durum | Davranış |
|---|---|
| Malformed object/schema, foreign-key ihlali, duplicate cell, çelişkili argüman, bilinmeyen selector, yasak metric–scale birleşimi, gerekli operational/reference/privacy policy'nin verilmemesi | typed `pair_error_<code>`; analysis result oluşmaz |
| Specification geçerli ve selector'lar biliniyor; fakat overlap/varyasyon/cluster/hücre sayısı estimand'ı hesaplamaya yetmiyor | normal result; estimand `not_estimable` + `reason_code` |
| Point estimate üretildi; istenen CI veya başka zorunlu estimand degeneracy/non-convergence nedeniyle üretilemedi | result `partial`; ilgili satır `estimate_only` veya `not_estimable` |
| Explicit optional backend kurulu değil | typed `pair_error_backend_not_available`; başka backend'e geçilmez |
| Backend geçerli veride beklenmeyen internal exception/bozuk output üretti | typed `pair_error_backend_failure`; software/dependency fault olarak durur |
| Backend fit'i veri nedeniyle singular, nonidentifiable veya bütün bootstrap draw'larında degenerate | error değil; `partial/not_estimable` ve estimability reason code |

Dolayısıyla `no_matched_pairs`, `single_observed_category`, `zero_variance`, `insufficient_clusters`, `bootstrap_failure_limit` ve destekli G-template içindeki singularity call'ı abort etmez. Bunlar metodolojik olarak geçerli planın veriyle hesaplanamama yollarıdır. Result döndüğünde warning, tahmin üretilebiliyor ama yorum/inference sınırlıysa sonuç nesnesinde kalır ve public boundary'de bir kez signal edilir. Info varsayılan console gürültüsü yaratmaz.

### `strict` allowlist sözleşmesi

`strict` genel bir “bütün warning'leri error yap” anahtarı değildir. v0.1 allowlist yalnız:

- `id_numeric_coercion_unacknowledged`: numeric ID'nin character'a çevrilmesi ve olası kayıp biçim bilgisinin kullanıcı tarafından onaylanmamış olması;
- `ordered_factor_order_mismatch`: label seti scale ile aynı olduğu halde input ordered-factor sırasının context sırasından farklı olması

kodlarını içerir. Registry/version değişmeden yeni code bu listeye kendiliğinden girmez. `strict = FALSE` bu iki normalization yolunu görünür warning + log ile kabul eder; hiçbir structural/relational/contract error'ı warning'e düşürmez.

`context_incomplete`, `incomplete_provenance`, `source_specific_missingness`, `sparse_category`, `bootstrap_failures`, `post_hoc_criterion`, `gstudy_singular` ve `privacy_suppression` strict allowlist'in açıkça dışındadır. Runtime estimability sorunları da `strict`ten etkilenmez. Böylece `audit_design(context = NULL, strict = TRUE)` incomplete context warning'iyle geçerli bir CLI fallback üretmeye devam eder.

Eligibility iki düzeydedir:

- `audit_design()` coarse module eligibility üretir;
- her evidence çağrısı tam analysis-plan eligibility'yi yeniden denetler.

`blocked_modules`/`blocked_criteria` satırları `block_type = "contract"` veya `"estimability"` taşır. Örneğin karar policy'sinin yokluğu contract error; bilinen iki config arasında paired overlap olmaması `not_estimable` sonucudur. Bloklanan plan için `force = TRUE` yoktur; kullanıcı contract'ı düzeltir veya normal `not_estimable` sonucu alır.

## 8. Backend ve dependency stratejisi

### 8.1 Dependency katmanları

Önerilen `DESCRIPTION` stratejisi:

| Katman | Paketler | Karar |
|---|---|---|
| Base/recommended | `stats`, `utils`, `graphics` | explicit namespace kullanımı |
| Hafif core Imports | `rlang`, `vctrs`, `tibble`, `cli`, `digest` | typed conditions, kararlı tablo prototype'ları, mesaj ve fingerprint |
| Agreement adapters | `irrCAC (>= 1.4)`, `irr (>= 0.85)`; golden validation için `psych (>= 2.6.5)` | `Suggests`; adapter bazında koşullu, psych production dispatch değildir |
| Experimental G | `lme4` | `Suggests`; `score_gstudy()` çalıştırırken açık dependency check |
| Shiny | `shiny`, `bslib`, `DT` | `Suggests`; engine kurulumu bunlara bağlı değil |
| Plot/report/import | `ggplot2`, `rmarkdown`, `knitr`, `readxl` | `Suggests`; yalnız ilgili özellikte check |
| Test/dev | `testthat`, `withr`, `shinytest2`, `covr` | `Suggests`/development config |

`dplyr`, `tidyr`, `purrr`, `R6`, `igraph` veya compiled-code dependency ancak implementation spike somut gereksinim gösterirse eklenir. `aiDIF`, `mfrmr`, `TAM`, `mirt` ve `glmmTMB` kullanılmayan v0.1 DESCRIPTION'a sırf gelecek planı için konmaz. `gtheory` hiçbir koşulda dependency olmaz.

`SimplyAgree`, specialized replicate/nested continuous agreement için bir v0.2/future adapter candidate'dır. Exact estimand, public activation yolu, desteklenen design matrix ve backend mapping ayrı bir versioned contract ile dondurulmadan v0.1 `Suggests` veya production registry'ye girmez.

Başlangıç R tabanı `R (>= 4.2.0)` olarak hedeflenir; ilk CI matrisi ve kullanıcı kitlesi doğrulamasından sonra artırılabilir, keyfî biçimde düşürülmez. Core code UTF-8 kaynak kullanır, dosya adları portable ASCII olur.

### 8.2 Native estimand ile adapter sınırı

PAIR “yeni kappa motoru” iddiasında bulunmaz. Bununla birlikte package'ın temel kurulumu, external Suggested package yokken ana stable modüllerin elementary estimand'larını üretebilmelidir. Sınır:

- **PAIR core:** exact/adjacent counts, confusion/transition tabloları, directional proportions, paired raw differences, MAE/RMSE gate'leri, basit correlation, decision tables, switch rates, robustness proportions ve bootstrap orchestration.
- **Küçük doğrulanmış formüller:** yalnız tanımı tamamen kilitli ve hand/cross-package golden test'leri olan seçili weighted κ, CCC/LoA gibi v0.1 core estimand'lar.
- **Adapter:** AC1/AC2 secondary agreement diagnostic'leri, karmaşık replicate agreement, ICC veya uzman backend davranışı.
- **Model engine:** G-study variance components için `lme4`; PAIR template/formül mapping, estimand construction, diagnostics ve reporting'i sahiplenir.

`auto` bundle yalnız kurulumu garanti edilen core estimand'ları içerir. Açıkça istenmiş borrowed backend unavailable ise call `pair_error_backend_not_available` ile durur; partial result veya başka metric üretilmez. Başka bir paket veya yakın isimli metric'e sessiz geçiş yapılmaz. Core ile adapter aynı metric'i üretiyorsa weights, missingness, denominator ve CI semantics eşdeğerliği golden test ile kanıtlanmadan backend değiştirilemez.

### 8.3 Internal backend registry

Registry public plugin sistemi değildir. Her kayıt şunları taşır:

- `backend_id`, package ve minimum test edilmiş sürüm;
- desteklenen estimand/scale/design kombinasyonları;
- required columns ve parameter mapping;
- output normalizer;
- diagnostics/condition translator;
- equivalence/golden-test fixture kimlikleri.

v0.1 production dispatch tablosu:

| Estimand ailesi | Tek production backend | Dispatch |
|---|---|---|
| Bütün `metrics = "auto"` stable bundles | `pair_native` + namespaced base `stats` | her zaman; optional package'a bağlı değil |
| Explicit binary `gwet_ac1` | `irrCAC` 1.4 adapter | `gwet.ac1.raw(weights="unweighted")`; ratings/category labels canonical `1:q`, tam `categ.labels=1:q`; output `coeff.name="AC1"` zorunlu |
| Explicit ordinal `gwet_ac2_linear` / `gwet_ac2_quadratic` | `irrCAC` 1.4 adapter | `gwet.ac1.raw(weights="linear"/"quadratic")`; tam canonical `categ.labels=1:q`; output `coeff.name="AC2"` ve weight adı doğrulanır |
| Explicit, destekli `pair_icc_spec` ICC | `irr` 0.85 adapter | aşağıdaki support matrix; package/minimum tested version yoksa error; `psych` 2.6.5 ve bağımsız formüller yalnız golden reference |
| Experimental `person_item_condition` G-study contract | `lme4::lmer`, REML; `nloptwrap`/`NLOPT_LN_BOBYQA`; fallback yok | `lme4` yoksa `backend_not_available`; unsupported control `gstudy_control_unsupported`; fit degeneracy `not_estimable` |
| Experimental `one_facet` / `two_facet` | `lme4::lmer`, REML; `nloptwrap`/`NLOPT_LN_BOBYQA`; fallback yok | exact template registry; fixed/nested/mixed/sparse/incomplete design `analysis_contract_violation` |

ICC support/mapping:

| PAIR spec | `irr::icc()` mapping | Golden/reference | Production durumu |
|---|---|---|---|
| `one_way_random + absolute_agreement + rater_universe` | `model="oneway", type="consistency"`, requested unit | corrected ICC(1) formula; `psych` ICC1/ICC1k | Destekli; backend type label'ı PAIR definition değildir ve translation provenance'da zorunlu |
| `two_way_random + absolute_agreement + rater_universe` | `model="twoway", type="agreement"` | ICC(A) formula; `psych` ICC2/ICC2k | Destekli |
| `two_way_random + consistency + rater_universe` | `model="twoway", type="consistency"` | bağımsız ICC(C) formula | Destekli |
| `two_way_mixed + consistency + named_raters` | `model="twoway", type="consistency"` | ICC(3) formula; `psych` ICC3/ICC3k | Destekli, formula-equivalent fixed-rater yorumu provenance'da |
| `two_way_mixed + absolute_agreement + named_raters` | faithful fixed-rater target/CI mapping yok | tanım teorik olarak mevcut | v0.1 `irr` production'da unsupported typed contract error |

`irr` point estimator bootstrap draw'larında da aynı mapping ile çağrılır; production default CI M2 cluster bootstrap'tır. `irr` analytic F CI ayrı inference-validation kaydı olmadan production interval'e çevrilmez. Adapter, returned ICC name ailesini (`ICC(1/k)`, `ICC(A,1/k)`, `ICC(C,1/k)`) doğrular. Backend implementation detail'i `pair_icc_spec$icc_id`ye girmez; seçili backend/version analysis provenance ve `analysis_id`ye girer.

Seçim deterministiktir ve fallback priority listesi yoktur. Seçilen backend ve sürüm sonuç provenance'ına yazılır. Public core fonksiyonlara serbest `engine =` veya backend `...` argümanı v0.1'de açılmaz; bu, istatistik sözleşmesini third-party API'ye bağlamayı önler. Pre-M3 baseline `irr` 0.85, `irrCAC` 1.4 ve validation-only `psych` 2.6.5 mapping'lerini 8 Ağustos 2026 CRAN metadata/documentation'ına göre kilitler. Specialized replicate/nested agreement için `SimplyAgree` production dispatch'i v0.1'den defer edilmiştir; future adapter ancak ayrı bir versioned contract ile açılabilir.

## 9. Ortak analysis pipeline

On fonksiyonun hesaplama yolu aynı state machine'i izler:

1. Argümanları type-check et ve canonical `pair_analysis_plan` üret.
2. Planı context terminolojisi ve scale gate'lerine karşı validate et.
3. Design'dan estimand-specific pair/cluster map çıkar.
4. Eligibility ve minimum coverage kontrolü yap.
5. Deterministik backend seç ve point estimate üret.
6. Ortak resample planıyla CI/contrast hesapla.
7. Diagnostic, missingness ve failure tablolarını oluştur.
8. Eşleşen predeclared acceptance criteria'yı aynı joint draws üzerinden değerlendir.
9. Evidence claim ve interpretation limits ekle.
10. Standart `pair_result` subclass'ı üret ve conditions'i bir kez signal et.

Her module internal olarak aynı dört role ayrılır: `prepare_*()`, `estimate_*()`, `diagnose_*()` ve `assemble_*()`. Bootstrap yalnız `estimate_*()` fonksiyonunu resample index'leriyle tekrar çağırır. Bu sayede bootstrap içinde public fonksiyon recursion'ı, Shiny progress kodu veya tekrar validation yapılmaz.

## 10. Ortak bootstrap ve CI altyapısı

### 10.1 Resample planı

`pair_inference(method = "auto")`, aşağıdaki versioned karar tablosunu kullanır:

| Sampling/generalization design | v0.1 `auto` kararı | Üretilemezse davranış |
|---|---|---|
| Bağımsız response; person başına tek response, daha üst sampling cluster yok | `cluster_bootstrap`, cluster = `response_id` | <2 distinct response: CI `not_estimable` |
| Person tek sampling universe; person içinde birden çok response/item | `cluster_bootstrap`, cluster = `person_id` | <2 person: CI `not_estimable` |
| Item tek sampling universe; persons/context fixed | `cluster_bootstrap`, cluster = `item_id` | <2 item: CI `not_estimable` |
| Açık school/class gibi tek üst sampling universe; alt birimler nested | `cluster_bootstrap`, cluster = ilan edilmiş en üst bağımsız unit | <2 üst cluster: CI `not_estimable` |
| Person **ve** item iki ayrı sampled/generalized universe | stable modüllerde v0.1 joint CI yok; point estimate observed design için hesaplanabilir | result `partial`, CI reason `multiway_inference_not_supported_v0_1`; person-only CI diye yeniden etiketlenmez |
| Desteklenen continuous/equal-interval G-study template'i | `parametric_bootstrap`, aynı `lme4` template'ini simulate + refit | fit/replicate degeneracy reason code ile `partial/not_estimable` |
| Registry'de analytic CI açıkça tanımlı estimand ve bağımsız basit design | yalnız kullanıcı `method = "analytic"` isterse analytic | destek kaydı yoksa contract error |
| Kullanıcı inference istemiyor | `none` | point estimate `descriptive estimate only` |

v0.1'de stable modüller için doğrulanmış multiway-bootstrap algoritması **yoktur**; bu nedenle `multiway_bootstrap` public method seçeneğinden çıkarılmıştır. Explicit `cluster_bootstrap` çağrısında birden fazla crossed cluster verilmesi contract error'dır. Bu açık refusal, ordinary person bootstrap'ı person+item generalization CI'sı gibi göstermeyi önler. Gelecekte böyle bir algoritma eklemek ayrı, versioned architecture/methodology kararı gerektirir; bu belgede gizli placeholder değildir.

G-study parametric bootstrap yalnız exact component/divisor contract'ı dondurulmuş Gaussian observed-score template'inde; aynı all-random mapping ve `pair_g_control` whitelist'iyle uygulanır. Destekli template'ler `one_facet`, `two_facet` ve `person_item_condition`dur; explicit replicate yoktur. Binary/ordinal generalized model bu dispatch'e girmez.

Human–AI, original–perturbed ve dependent relation farkları aynı resample draw içinde; group ve score-stratum tahminleri de aynı draw'dan hesaplanır. `clusters = "auto"` kararı `plan$inference`, `estimates$cluster_definition` ve `n_clusters` içinde açıkça yazılır. Kullanıcının explicit cluster'ı design ile çelişirse uyarıyla satır bootstrap'a düşülmez; contract error verilir.

### 10.2 CI kararı

- v0.1 nonparametric varsayılanı percentile interval'dır.
- Analytic CI yalnız estimand/backend contract'ında açıkça desteklenirse kullanılır.
- BCa veya studentized interval, cluster/joint-contrast coverage simülasyonu olmadan seçenek yapılmaz.
- `level` bütün aynı analysis plan'da ortaktır; metric satırında ayrıca kaydedilir.
- `reps = 2000L` production default'tur; examples/tests daha küçük internal fixture kullanabilir ve bunu production sonucu gibi göstermemelidir.

### 10.3 RNG ve reproducibility

- `seed = "auto"`, canonical `design_id + analysis plan` hash'inden local deterministik integer seed üretir.
- Explicit integer seed desteklenir.
- Engine çağrı öncesi global RNG state'ini saklar ve çağrı sonunda geri yükler; kullanıcının `.Random.seed` durumunu kalıcı değiştirmez.
- Sonuç `seed`, `RNGkind`, requested/valid/failed replicate count ve PAIR/backend sürümünü taşır.
- Input row order değiştirilmesi design ID veya auto seed'i değiştirmez.
- v0.1 public bootstrap tek süreçlidir. Paralel plan, Windows/macOS/Linux'ta deterministik stream ve condition aggregation testleri tamamlandıktan sonra ayrı mimari kararla açılır.

### 10.4 Bootstrap failure sözleşmesi

Her başarısız draw code ile kaydedilir: zero variance, empty category, singular fit, non-convergence, absent stratum vb. Başarısız draw sessizce atılmaz.

- `failure_rate <= max_failure_rate`: geçerli draw'larla CI, görünür warning ve sayılar;
- eşik aşılırsa: ilgili CI `not_estimable` + `bootstrap_failure_limit`, point estimate varsa satır `estimate_only` ve overall result `partial`;
- geçerli draw sayısı estimand minimumunun altındaysa: CI `not_estimable`;
- acceptance uncertainty rule CI gerektiriyorsa: sonuç otomatik `indeterminate`.

Eşik package-level audit pass/fail eşiği değildir; numerical inference contract'ıdır ve provenance'da yer alır.

### 10.5 Teknik default ile metodolojik eşik ayrımı

| Değer | Statü | Anlamadığı şey |
|---|---|---|
| `level = 0.95` | dondurulmuş nominal reporting default'u; kullanıcı/predeclared plan değiştirebilir | kanıt yeterliliği veya audit pass eşiği değil |
| `reps = 2000L` | başlangıç implementation default'u; estimand bazında Monte Carlo stability testine tabi | her veri/design için yeterli bootstrap garantisi değil |
| percentile CI | başlangıç v0.1 bootstrap interval default'u; coverage simulation ve pathological fixtures'a tabi | bütün estimandlarda otomatik doğru coverage iddiası değil |
| `max_failure_rate = 0.05` | numerical reliability/CI-production default'u; simulation ile doğrulanıp contract-version altında lock edilir | psikometrik kalite, sample size veya acceptance eşiği değil |
| disclosure `min_cell` | yalnız context/user policy; package default'u yok | inferential power veya psychometric adequacy eşiği değil |

`reps`, CI type veya failure policy release öncesi simulation gate'ini geçmezse ilgili estimand için `auto` inference açılmaz; descriptive/point result `partial` ve CI `not_estimable` kalır. Doğrulama sonucunda default değiştirilirse `inference_contract_version` ve provenance değişir. Bu sayılar literatürden türetilmiş evrensel karar eşikleri, acceptance criteria veya otomatik kalite kuralları olarak sunulamaz.

## 11. Warning/error/condition sistemi

Conditions `rlang::abort()`, `warn()` ve gerektiğinde `inform()` ile typed olarak signal edilir. Mesaj metni API değildir; testler ve Shiny class/code üzerinde davranır.

### 11.1 Class yapısı

```text
pair_condition
├── pair_error
│   └── pair_error_<code>
├── pair_warning
│   └── pair_warning_<code>
└── pair_message
    └── pair_message_<code>
```

Condition metadata minimum `code`, `module`, `stage`, `field`, `n_affected`, sınırlı `entity_ids`, `hint`, `details` ve `call` alanlarını taşır. Öğrenci response text'i veya tam hassas ID listesi condition'a konmaz.

### 11.2 Başlangıç code registry'si

| Code | Severity | Anlam |
|---|---|---|
| `schema_missing_table` | error | canonical zorunlu tablo yok |
| `schema_missing_column` | error | zorunlu sütun yok |
| `duplicate_rating` | error | çözümsüz duplicate rating cell |
| `foreign_key_violation` | error | tablolar arası kimlik tutarsız |
| `scale_value_mismatch` | error | score, scale/categories ile çelişiyor |
| `scale_metric_mismatch` | error | metric, scale/equal-spacing gate'ini ihlal ediyor |
| `analysis_contract_violation` | error | argüman/policy/selector geçerli analysis contract oluşturmuyor |
| `gold_standard_evidence_required` | error | yasak terminoloji/estimand için criterion kanıtı yok |
| `privacy_policy_required` | error | group disclosure policy tanımlı değil |
| `backend_not_available` | error | açıkça istenen metric için gerekli Suggested backend yok |
| `backend_failure` | error | backend beklenmeyen exception veya geçersiz output üretti |
| `estimand_not_estimable` | warning/status | geçerli point estimand veri degeneracy nedeniyle üretilemedi |
| `inference_not_estimable` | warning/status | point estimate var, istenen CI üretilemedi |
| `context_incomplete` | warning | CLI fallback'ı; iddia ve modül kapsamı sınırlı |
| `id_numeric_coercion_unacknowledged` | warning/strict-error | ID biçim bilgisi numeric inputta kaybolmuş olabilir |
| `ordered_factor_order_mismatch` | warning/strict-error | input sıra bilgisi context category sırasıyla farklı |
| `timestamp_timezone_unspecified` | warning | timestamp ordering/facet için çözülmeli; diğer analizleri otomatik bloklamaz |
| `sparse_category` | warning | marginal/category hücresi zayıf |
| `incomplete_provenance` | warning | reproducibility iddiası sınırlı |
| `source_specific_missingness` | warning | missingness source'a göre farklı |
| `bootstrap_failures` | warning | bazı draw'lar başarısız |
| `post_hoc_criterion` | warning | formal acceptance üretilmez |
| `gstudy_singular` | warning/status | üretilebilen bileşene göre `partial` veya `not_estimable` |
| `privacy_suppression` | info | küçük hücreler bastırıldı |
| `robustness_expectation_conflict` | error | context expectation ile denormalized conditions manifest çelişiyor |
| `criterion_unit_mismatch` | error | tek relations selection'ında unit/aggregation contract'ları farklı |
| `cut_sweep_not_registered` | error | sweep kayıtlı değil veya requested cut registered setin subset'i değil |
| `criterion_target_leakage` | warning/error | criterion target skorun cebirsel türevi; relations evidence bloklanır |
| `gstudy_control_unsupported` | error | optimizer/control whitelist veya `pair_g_control` contract'ı ihlal edildi |
| `gstudy_composite_unsupported` | error | v0.1'de `composite = NULL` dışı current/D-study tasarımı istendi |
| `gstudy_fixed_facet_unsupported` | error | herhangi bir v0.1 G template'inde fixed measurement facet istendi |
| `gstudy_replicate_unsupported` | error | v0.1 G template'inde explicit replicate facet istendi |
| `gstudy_duplicate_run_unaggregated` | error | object × facet hücresinde provenance ile önceden indirgenmemiş birden çok rating kaldı |
| `duplicate_rating_condition_mapping` | error | bir `rating_id` birden çok scoring condition mapping'inde görünüyor |

Registry büyüyebilir; yayınlanmış code'un anlamı patch release'de değiştirilmez. Mesajların Türkçe/İngilizce sunumu ileride değişebilir; code sabit kalır.

Shiny condition handler kullanıcıya `message + hint` gösterir, developer detail'i session-local log'a koyar ve aynı issue'yu sonuç panelinde korur. `tryCatch(error = function(e) NULL)` tipi hata yutma yasaktır.

## 12. Acceptance-criteria engine

Acceptance evaluation ayrı bir analiz modülü değil, bütün result assembly sürecinin ortak son adımıdır.

1. Criterion `module`, `metric`, scale ve scope ile analysis plan'a eşlenir.
2. Predeclared beyanı, rationale, owner/version ve uncertainty rule doğrulanır.
3. Coverage ve missing-policy şartı kontrol edilir.
4. Point estimate veya aynı joint bootstrap'tan gerekli bound/contrast alınır.
5. Yalnız criterion satırı için `met`, `not_met` veya `indeterminate` döner.

Post-hoc criterion `not_evaluated` + `post_hoc_criterion` issue'su alır; keşifsel karşılaştırma tabloda gösterilebilir ama formal `met/not_met` üretilmez. Birden çok criterion sonucu hiçbir yerde overall pass/fail, quality score veya trafik ışığına çevrilmez.

## 13. Test altyapısı

`testthat` edition 3 kullanılır. Test klasörleri kaynak dosyaları bire bir taklit etmek yerine risk türlerine göre düzenlenir.

### 13.1 Zorunlu test katmanları

| Katman | Örnek |
|---|---|
| Constructor/schema | geçerli/geçersiz `pair_context`, keys, foreign keys |
| Contract | metodolojik alan mapping'i, result status/error sınırı, class vector, stable codes |
| Hand-calculable | küçük exact agreement, difference, transition, decision table |
| Cross-backend golden | PAIR ile `irrCAC`/`irr`/`psych` veya bağımsız reference sonuç eşitliği; yalnız production/validation registry'de kayıtlı yollar zorunludur |
| Metamorphic | row-order invariance, ID relabeling, source swap/sign reversal |
| Simulation recovery | bilinen agreement/difference/variance koşulunda estimate behavior |
| CI coverage | cluster ve joint-contrast coverage; failure yolları |
| Pathological | tek kategori, perfect agreement, sparse extreme, zero variance |
| Gatekeeping | ordinal spacing, gold-standard dili, acceptance timing |
| Dependency | Suggested backend var/yok, hiçbir sessiz fallback olmaması |
| Dispatch | `auto` registry snapshot'ı; optional package kurulumu planı değiştirmiyor |
| Canonicalization | ID/factor/NA/timezone/not-applicable bytes ve cross-OS/minimum-R fingerprint golden fixtures |
| Strictness | yalnız iki allowlist code'unun yükselmesi; context/provenance/estimability warnings'inin yükselmemesi |
| Reference construction | consensus/adjudication'ın aggregation olarak reddi ve precomputed provenance zorunluluğu |
| Snapshot | print/summary, issue mesajı ve provenance yapısı |
| Shiny parity | aynı planla UI ve direct R çağrısının aynı `analysis_id`/sonucu |

Numerik testler yalnız geniş `tolerance` ile “yaklaşık görünme”ye dayanmaz. Beklenen sonuç, estimand tanımı ve backend sürümü fixture metadata'sında tutulur. Snapshot testleri büyük sayı tablolarının ana doğrulaması değil, kullanıcı yüzeyinin regresyon kontrolüdür.

### 13.2 Property/metamorphic invariants

- Satır sırası sonuçları değiştirmez.
- Kimlik etiketlerini bire bir değiştirmek estimate'i değiştirmez.
- Target/comparator takası yönlü farkın işaretini çevirir; simetrik agreement değişmez.
- Perfect equality exact agreement'ı 1 ve differences'ı 0 yapar; tanımsız chance-corrected metric açık status taşır.
- Duplicate satır eklemek sonucu sessizce ağırlıklandıramaz; validation error verir.
- Character `"001"` korunur; numeric `1` bunu geri üretemez ve unacknowledged coercion strict contract'ını izler.
- Ordinal `equal_spacing = FALSE` iken MAE/RMSE/mean difference/CCC/ICC estimate satırı oluşmaz.
- Gold-standard gerekçesi yokken sensitivity/specificity/false terminolojisi hiçbir presentation katmanına sızmaz.
- Aynı seed ve plan aynı bootstrap summary'sini verir; global RNG state korunur.
- Optional adapter kurulup kaldırılması `metrics = "auto"` planını değiştirmez.
- Person+item joint generalization stable modülde person-only CI'ya düşmez; CI `multiway_inference_not_supported_v0_1` olur.
- Geçerli planın zero variance/tek kategori/bootstrap degeneracy yolu error değil `partial/not_estimable` result döndürür.

## 14. Simulation altyapısı

Simulation kodu production metric fonksiyonlarını veri üretmek için kullanmaz; aksi halde implementation kendi kendini doğrular. Generator'lar `tests/testthat/helper-generators.R` ve uzun çalışmalar `data-raw/simulation/` altında ayrılır.

Scenario registry en az şu boyutları kapsar:

- binary, ordinal eşit-aralıksız, ordinal equal-spacing ve continuous scale;
- kişi/item sayısı ve kişi içi bağımlılık;
- perfect/near/poor agreement ve prevalence imbalance;
- additive difference, score-dependent compression ve heteroscedasticity;
- sparse extremes ve source-specific missing/unscored;
- run repeatability ile prompt/model reproducibility ayrımı;
- invariant ve construct-relevant perturbation family'leri;
- group prevalence/conditional difference ve küçük hücre suppression;
- near-cut decision switches;
- desteklenen one/two-facet G templates, zero variance ve singularity.

Her scenario'nun `scenario_id`, seed, data-generating parameters, expected invariants ve hedef test katmanı bulunur. CI coverage çalışmaları yavaş testtir; normal `R CMD check` içinde küçük smoke scenario, scheduled CI'da yeterli Monte Carlo tekrar kullanılır.

## 15. CI ve kalite kapıları

Minimum CI matrisi:

- Ubuntu: R **4.2.0 minimum-support job**, release, oldrel, devel;
- Windows: R release;
- macOS: R release.

`DESCRIPTION: Depends: R (>= 4.2.0)` yalnız Ubuntu minimum-support job'ı full core install/check, schema/fingerprint golden fixtures ve no-Suggests tests ile yeşil kaldığı sürece doğrudur. Dependency veya code nedeniyle bu job sürdürülemiyorsa CI job'ı kaldırılmaz; `Depends` gerçek test edilen en eski R sürümüne yükseltilir ve support policy/NEWS birlikte güncellenir. Böylece ilan edilen minimum ile fiilen test edilen taban ayrışmaz.

Zorunlu işler:

1. `R CMD check --as-cran`;
2. unit/contract/metamorphic tests;
3. optional dependency olmadan core testleri;
4. adapter dependency'leriyle golden tests;
5. lint/style ve documentation drift check;
6. package build/install smoke;
7. Shiny `testServer()` module tests;
8. scheduled extended simulation/coverage job.

CRAN path kısa, offline ve iki core sınırına uygun kalır. Long-running simulation `PAIR_RUN_EXTENDED_TESTS=true` gibi explicit environment gate ile yalnız scheduled CI'da açılır. Testler global state, ortak temp filename veya network paylaşmaz. Coverage yüzdesi tek kalite ölçütü değildir; gatekeeping, conditions ve failure branch'leri için hedefli branch coverage zorunludur.

Bir merge için minimum kapılar: minimum R job'ı dâhil tüm platform check'leri, core no-Suggests testi, API snapshot, schema/fingerprint migration testi ve numerical golden tests. Experimental G-study hatası stable modüllerden daha düşük kaliteyle kabul edilmez; yalnız lifecycle/estimand kapsamı deneysel olabilir.

## 16. Shiny modüler mimarisi

### 16.1 Modül haritası

| Modül | Sorumluluk | Engine çağrısı |
|---|---|---|
| `mod_data` | upload, mapping, canonical preview | `pair_data()`/`audit_design()` ön kontrolü |
| `mod_context` | study charter ve spec editor'ları | `audit_context()` |
| `mod_design` | coverage, eligibility, blocked reasons | `audit_design()` |
| `mod_evidence_agreement` | yalnız plan formu + result presenter | `score_agreement()` |
| `mod_evidence_differences` | aynı | `score_differences()` |
| `mod_evidence_stability` | aynı | `score_stability()` |
| `mod_evidence_robustness` | aynı | `score_robustness()` |
| `mod_evidence_relations` | aynı | `score_relations()` |
| `mod_evidence_groups` | aynı | `group_diagnostics()` |
| `mod_evidence_decisions` | aynı | `decision_concordance()` |
| `mod_gstudy` | experimental wizard + result presenter | `score_gstudy()` |
| `mod_ledger` | sonuçları verdict üretmeden birleştirir | `pair_result` accessor'ları |
| `mod_report` | explicit export | result nesneleri; yeni analiz yok |

Her modül `moduleServer()` kullanır; UI ID'leri namespace edilir. Server fonksiyonu explicit reactive inputs alır ve result/reactive event döndürür. Başka modülün `input$...` alanına doğrudan erişmez.

### 16.2 Session state

Session-local `reactiveValues` yalnız orchestration state'i taşır:

```text
empty
  → data_loaded
  → context_valid
  → design_valid
  → module_plan_valid
  → result_available
  → report_ready
```

Context veri yüklemeden önce de hazırlanabilir; state machine bu iki upstream bileşeni ayrı revision ile izler. Data veya context revision değişince design ve bütün downstream results invalidate edilir. Bir module argümanı değişince yalnız o module result'ı ve ledger/report invalidate edilir.

Cache key: canonical data fingerprint + context ID + normalized analysis plan + PAIR/backend versions. Cache session-local ve memory-bound'dur; v0.1 cross-session disk cache yapmaz. Böylece öğrenci verisi kalıcı olarak yazılmaz ve stale result riski azalır.

### 16.3 Engine–UI ayrımının uygulanması

Shiny module üç iş yapabilir:

1. UI girdisini spec constructor'larına çevirmek;
2. public engine fonksiyonunu çağırmak ve typed condition yakalamak;
3. `pair_result` tablolarını/plot-data'sını sunmak.

Şunları yapamaz:

- score, kappa, CI, cut switch veya criterion status hesaplamak;
- design issue'yu UI tarafında farklı severity ile yeniden sınıflamak;
- scale/reference gate'ini bypass etmek;
- backend'i doğrudan çağırmak;
- result table'ı gösterim sırasında yeniden aggregat etmek;
- kullanıcıdan habersiz network/API/model çağrısı yapmak.

`run_app(host = "127.0.0.1", port = NULL, launch.browser = interactive())` optional Shiny bağımlılığını kontrol eder ve app object'ini başlatır. Testler internal `pair_app_ui()`/`pair_app_server()` ve modülleri `testServer()` ile doğrudan çağırır.

Upload'lar yalnız session temp directory'sinde tutulur; session sonunda temizlenir. Raw response text render edilmez. Download'larda spreadsheet formula injection'a karşı character cell sanitization yapılır. Hata log'ları raw student data, tam ID veya prompt secret taşımaz.

## 17. R engine ↔ Shiny parity sözleşmesi

Aynı canonical data, context ve analysis spec için:

- R script ile Shiny aynı `analysis_id` üretir;
- estimate/CI/denominator/issue code/acceptance satırları aynıdır;
- UI locale, seçili tab veya plot tercihi sonucu değiştirmez;
- Shiny yalnız presentation order ve formatı değiştirebilir;
- UI'da görünür bir seçenek, karşılık gelen public spec/API alanına sahip olmalıdır;
- public API'de olmayan gizli “advanced” calculation UI'ya eklenemez.

Parity testi HTML pixel eşitliği değil, normalize edilmiş analysis plan ve `pair_result` equality'sidir.

## 18. Public/private API ve sürümleme

### Public v0.1 surface

- 10 dondurulmuş ana fonksiyon;
- configuration constructor'ları;
- `pair_data()`;
- result accessor'ları ve S3 methods;
- `run_app()`;
- gerekirse explicit import/export helper'ları.

Internal surface:

- `new_pair_*`, validators, analysis-plan builders;
- pair-map, estimand ve backend registry;
- resample executors ve acceptance matcher;
- Shiny server implementation helpers.

Public API SemVer ile yönetilir. Function argüman yeniden adlandırması veya varsayılan estimand değişikliği minor değil breaking change'dir. Yeni result sütunu additive olabilir; mevcut sütun anlamı değişemez. Condition code ve schema version ayrıca sürümlenir. Experimental `score_gstudy()` imzası değişebilir, fakat değişiklik NEWS ve lifecycle mesajında açık olmalıdır.

Kaydedilmiş result nesnesi analiz tekrarı yerine geçmez. Provenance, hangi package/backend sürümüyle üretildiğini gösterir; yeni sürümde yeniden hesaplama önerilebilir.

## 19. Implementation sırası

| Milestone | Çıktı | Sonraki aşamaya geçiş kapısı |
|---|---|---|
| M0 — package skeleton | DESCRIPTION, namespace, conditions, schema prototype, CI | clean check on 3 OS |
| M1 — contracts | spec constructors, `pair_context`, `pair_data`, `pair_design` | schema/eligibility/pathology tests |
| M2 — common engine | `pair_result`, analysis plan, bootstrap, acceptance | RNG, joint contrast, condition tests |
| Pre-M3 contract repair | ICC/metric selector/backend ownership sözleşmesi | contract/golden mapping + full M0–M2 regression |
| M3 — stable modules A | agreement, differences, stability | hand/golden/simulation checks |
| M4 — stable modules B | robustness, relations, groups, decisions | terminology/privacy/decision tests |
| M5 — experimental | G-study templates + `lme4` adapter | template recovery/singularity tests |
| M6 — presentation | methods, plots, modular Shiny, ledger/report | R–Shiny parity and app smoke tests |
| M7 — release hardening | docs, vignettes, reverse checks, CRAN checks | v0.1 release checklist |

Shiny M6'ya kadar bekletilir; ancak M0–M2'de result ve condition contract'ları UI tüketimine uygun tasarlanır. Böylece UI engine'i yönlendirmez, hazır bir engine contract'ını tüketir.

## 20. Architecture definition of done

Kodlama başladıktan sonra bu mimariye uyum için aşağıdaki maddelerin tümü karşılanmalıdır:

- 10 ana fonksiyonun imzası ve return class'ı belgelenmiş;
- bütün evidence fonksiyonları yalnız `pair_design` üzerinden çalışıyor;
- canonical bundle keys, foreign keys ve normalization log testli;
- aynı ordinal/reference/criteria gate'i bütün modüllerde ortak validator'dan geliyor;
- duplicate/missing/unscored ayrımı sessiz aggregation olmadan korunuyor;
- standard result schema her subclass'ta contract testinden geçiyor;
- backend unavailable veya değişimi sessiz sonuç farkı üretmiyor;
- bootstrap paired/cluster yapıyı koruyor, RNG state'i bozmuyor ve failure'ı raporluyor;
- typed condition code'ları Shiny ve testlerde message parsing olmadan kullanılıyor;
- predeclared criteria joint uncertainty ile, post-hoc criteria formal verdict olmadan işleniyor;
- `score_gstudy()` yalnız desteklenen template'lerde ve görünür experimental status ile çalışıyor;
- Shiny hesaplama içermiyor ve direct R call ile parity testini geçiyor;
- core paket Shiny ve ağır Suggested packages olmadan kurulup stable elementary estimand'ları çalıştırıyor;
- CRAN check offline, portable ve kısa test yolunda temiz;
- hiçbir presentation overall audit pass/fail, quality score, central-tendency verdict veya otomatik valid/fair/reliable hükmü üretmiyor.

## 21. Şimdi dondurulabilecek karar ve bilinçli olarak ertelenenler

Bu belgede package sınırı, S3 modeli, canonical data, on public API, validation, conditions, inference, dependency ve Shiny ayrımı implementation baseline olarak dondurulabilir.

Şunlar metodoloji açığı değil, implementation spike sonucunda seçilecek düşük düzey ayrıntılardır:

- v0.2/future `SimplyAgree` adapter candidate için exact estimand, public activation, supported design matrix, mapping ve minimum sürüm;
- print theme ve grafik görsel tasarımı;
- report template'in HTML/Word ilk release sırası;
- performance profiling sonrasında internal vectorization.

Bu ayrıntılar estimand, scale gate, terminology, acceptance veya v0.1 feature kapsamını değiştiremez. Böyle bir değişiklik gerekiyorsa sıradan kod refactor'ı değil, versioned architecture/methodology change request olarak ele alınır.

## 22. Teknik dayanaklar

- R Core Team, [Writing R Extensions](https://cran.r-project.org/doc/manuals/r-release/R-exts.html): package structure, namespaces, dependencies, S3 registration ve portability.
- CRAN, [Repository Policy](https://cran.r-project.org/web/packages/policies.html): portability, offline davranış, Suggested packages, check süresi ve core kullanımı.
- Posit, [Modularizing Shiny app code](https://shiny.posit.co/r/articles/improve/modules/): namespaced modules ve `moduleServer()` modeli.
- Posit, [Testing Shiny server functions and modules](https://shiny.posit.co/r/articles/improve/server-function-testing/): server/module test sınırı.
- testthat, [Test fixtures](https://testthat.r-lib.org/articles/test-fixtures.html) ve [Parallel tests](https://testthat.r-lib.org/articles/parallel.html): isolated fixtures, global-state riskleri ve test process sınırları.
- rlang, [Structured conditions](https://rlang.r-lib.org/reference/abort.html): classed errors/warnings ve metadata taşıyan conditions.
- CRAN `irr` 0.85, [`icc` reference manual](https://cran.r-project.org/web/packages/irr/irr.pdf): one-way/two-way model, backend `type` ve single/average mapping'i; 17 Haziran 2026 yayını.
- CRAN `irrCAC` 1.4, [`gwet.ac1.raw` reference manual](https://cran.r-project.org/web/packages/irrCAC/irrCAC.pdf): AC1/AC2 weights, full `categ.labels` ve output normalization; 27 Nisan 2026 yayını.
- [Koo & Li (2016) ICC selection/reporting guidance](https://pubmed.ncbi.nlm.nih.gov/27330520/) ve [2017 erratum](https://pmc.ncbi.nlm.nih.gov/articles/PMC5731844/): model/definition/unit ayrımı ve düzeltilmiş ICC(1) formülü.
- [Bland & Altman measurement-error/repeatability resource](https://www-users.york.ac.uk/~mb55/meas/accept.htm): `1.96 × sqrt(2) × s_w` repeatability coefficient ve bağlama bağlı kabul edilebilirlik.

## 23. Pre-M3 contract-repair freeze kararı

Bu repair'de metodolojik feature kapsamı değişmemiştir: 9 stable işlev ve 1 experimental `score_gstudy()` korunmuş; yeni evidence modülü, D-study veya v0.2 özelliği eklenmemiştir. `score_stability()` observed condition evidence ile sınırlandırılmış, zaten experimental generalizability ownership'inde olan ICC/variance-component decomposition `score_gstudy()` altında kesinleştirilmiştir.

M3 preflight'teki dört blocker kapatılmıştır: `pair_icc()` ve production support matrix tanımlı; differences `metrics` yolu açık; stability repeatability coefficient/scope/backend ownership'i kesin; Gwet AC1/AC2 scale/weight/mapping sözleşmesi sürümlüdür. Evidence estimator'ları bu repair'in parçası değildir.

Version registry değişiklikleri minimaldir:

| Contract | Önce → sonra | Gerekçe |
|---|---:|---|
| `spec_schema` | 1 → 2 | yeni canonical `pair_icc_spec` |
| `analysis_plan_schema` | 1 → 2 | `metric_selection` plan alanı |
| `analysis_plan_contract` | 1 → 2 | auto/additive/explicit-only normalization semantiği |
| `estimand_contract` | 1 → 2 | AC scope, category-step access ve stability/RC ownership'i |
| `backend_registry` | 1 → 2 | kilitli `irr`/`irrCAC` mapping ve unsupported ICC satırı |
| `method_registry` | 1 → 2 | canonical metric ID/order ve auto-dispatch satırları |

Canonical data, canonicalization, fingerprint, result schema, inference, resample, RNG, acceptance ve condition registry anlamları değişmediği için sürümleri bump edilmemiştir.

Bu belge, gate'ler geçip main'e alındığında yeni **pre-M3 implementation baseline** olur. Sonraki olası adım M3 — stable modules A'dır; bu repair kendiliğinden M3 evidence implementation'ını başlatmaz.

## 24. M3 residual backend-contract clarification

M3 targeted consistency review, `SimplyAgree` için v0.1 public metric ID, activation/API yolu, exact estimand, supported design matrix, backend mapping ve golden validation sözleşmesinin bulunmadığını doğrulamıştır. Bunları M3 sırasında eklemek yeni metodolojik/API kapsamı yaratacağından specialized replicate/nested agreement adapter'ı v0.1'den defer edilmiştir. `SimplyAgree` yalnız v0.2/future adapter candidate'dır; DESCRIPTION `Suggests` ve v0.1 production backend registry'sinde yer almaz.

Bu değişiklik bir **scope reduction / contract clarification**'dır. Dokuz stable işlev ve bir experimental `score_gstudy()` feature freeze'i, mevcut `score_agreement()` estimand'ları, M3 hesaplama yolları ve sayısal sonuçları değişmemiştir.

Version registry değişikliği yalnız etkilenen contract ile sınırlıdır:

| Contract | Önce → sonra | Gerekçe |
|---|---:|---|
| `backend_registry` | 2 → 3 | Dondurulmamış `SimplyAgree` production vaadinin kaldırılması ve v0.2/future adapter candidate olarak defer edilmesi |

Public metric/method seti değişmediği için `method_registry` 2'de; schema, canonicalization, fingerprint, inference, resample, RNG, acceptance, result ve condition contract sürümleri de değişmeden kalır.

## 25. Pre-M4 contract-repair implementation baseline

Bu bölüm M4 estimator'ları yazılmadan önceki versioned software contract'tır. Önceki bir ifade bu bölümle çelişirse bu bölüm geçerlidir. `score_robustness()`, `score_relations()`, `group_diagnostics()` ve `decision_concordance()` bu repair'de implement edilmez.

### 25.1 Source-of-truth ve validation

- Robustness expectation source-of-truth `context$robustness`tır. `conditions` kopyası aynı ID için exact eşleşmezse `robustness_expectation_conflict` analysis'i bloklar. Yalnız `construct_review_status="approved"` eligible'dır.
- `external_criteria`, yalnız unique-ID `pair_criterion_spec` koleksiyonudur. Canonical `criteria$criterion_id` buna foreign-key benzeri bağlanır. Tek selection'da unit veya aggregation farklıysa `criterion_unit_mismatch` error'ı verilir. `target_relation="algebraic_derivative"` relations'i bloklar; unknown/partial durum result interpretation limit'inde kalır.
- `groups`, `list(specs=<pair_group_spec collection>, privacy=<pair_privacy_spec>)` canonical shape'ine normalize edilir. Character shorthand artık kabul edilmez. Eksik policy, authorization false, absent group column veya absent predeclared reference level coarse eligibility'yi bloklar.
- `pair_reference(role="gold_standard")`, yalnız `pair_criterion_evidence_spec` kabul eder. Arbitrary nonempty list `gold_standard_evidence_required` gate'ini geçemez.

Validation order structural → relational → semantic → design olarak kalır. Yeni checks bu sırada canonical table semantics, context-linked relational checks ve coarse eligibility'ye yerleştirilir; M3 estimator code'u değişmez.

### 25.2 Deterministic M4 registry

Internal `pair_m4_metric_registry()` her satırda `module`, `metric_id`, `method_id`, `formula_version/formula`, eligible scale, required design/metadata, activation, denominator, missing-data semantics, aggregation behavior, inference eligibility, inference-validation family, auto-inference flag, interpretation restriction ve backend tutar. `pair_m4_auto_dispatch_registry()` module × scale × design kararlarını versioned taşır. M4 simulation/inference validation henüz yapılmadığı için bütün M4 registry satırlarında `auto_inference_enabled=FALSE`dır.

Robustness auto bundle:

| Scale | Auto metrics |
|---|---|
| binary | `unchanged_rate`, `higher_rate`, `equal_rate`, `lower_rate`, `invariance_success_rate`, `expected_change_detection_rate`, `direction_compliance`; yön binary `positive_category` orientation'ını kullanır |
| ordinal non-equal | binary bundle; ordered category sırası yön orientation'ıdır |
| ordinal equal | ordinal non-equal bundle + `mean_signed_change`, `median_signed_change`, `mean_absolute_change`, `median_absolute_change` |
| continuous | `unchanged_rate`, `invariance_success_rate`, `expected_change_detection_rate`, directional expectation varsa `direction_compliance` + aynı dört score-unit change metric; category transition-rate metrikleri yoktur |

`category_step_distance` yalnız ordinal scale'de `metrics=c("auto","category_step_distance")` gibi explicit additive activation'dır. Numeric metricler non-equal ordinal scale'de `scale_metric_mismatch` verir. `per_pair` weight 1; `per_original` current stratum'da `1/m_i`dir ve count/denominator provenance zorunludur.

Relations method seti `auto/pearson/spearman/point_biserial` ile sınırlıdır. Auto criterion scale dispatch binary→`point_biserial_correlation`, ordinal→`spearman_correlation`, continuous→`pearson_correlation`dır. Polychoric/polyserial ve latent adapters v0.2/future'dır.

Group auto evidence preference versioned olarak agreement → differences → failures → decisions'dır ve yalnız eligible family seçilir. Numeric/equal-spacing conditional method `D=target-comparator`, `C=comparator-mean(comparator)`, treatment-coded `stats::lm(D ~ C * group)` ve canonical `group_difference_at_center`, `comparator_slope`, `group_comparator_interaction` ID'lerini kullanır. Binary/non-equal ordinal ID'leri `conditional_higher_rate`, `conditional_equal_rate`, `conditional_lower_rate`, `conditional_transition_probability`, `reference_group_contrast`tır. Zero denominator `empty_stratum`; protected nonzero cell privacy suppression'dır. v0.1 group backend native/base `stats`tır; group `lme4` future adapter, experimental G `lme4` ownership'i değişmez.

Decision neutral auto IDs `decision_concordance_rate`, `target_higher_decision_rate`, `target_lower_decision_rate`, `decision_transition_probability`dır. Gold gate arkasındaki exact criterion IDs/formüller 04 §20.5 ile aynıdır. Reference=criterion truth, target=evaluated classifier orientation'ı ve denominator-zero `not_estimable/zero_denominator` davranışı registry'den gelir. Output class yalnız `pair_decision_concordance`dır.

### 25.3 Privacy ledger ve result boundary

`pair_suppression_ledger()` explicit `pair_privacy_spec` ister. Cell input contract'ı unique `cell_id`, nonnegative integer `n_eligible` ve joint/intersectional `group_signature`dır. Nonzero `n_eligible < min_cell` primary suppression; `n=0` `not_estimable/empty_stratum`dır. Published partition'da tam bir suppressed cell varsa partition total/marginal complementary suppression alır. Algorithm deterministic conservative'dir; optimal SDC solver değildir ve “anonymous data” iddiası yapmaz.

Ledger public result assembly'den önce uygulanır. Keyed estimates/contrasts/diagnostics/missingness numeric alanları redacted edilir; status/reason `suppressed/privacy_suppression` olur. Suppressed estimand bootstrap draw column'u ve resample manifests artifact'tan kaldırılır. Acceptance önce suppression status'unu kontrol eder ve `indeterminate/privacy_suppression` verir. Sanitized ledger result artifact'ında policy+algorithm provenance olarak saklanabilir; suppressed original count hiçbir accessor üzerinden tutulmaz. Result schema `estimate_status`a `suppressed` ekler.

### 25.4 Decision ve terminology contracts

Decision rounding stage `before_classification`dır. Allowed rules `none/round/floor/ceiling`; precision rounding açıksa nonnegative integerdir. Missing policy `error/no_score_category/manual_review/complete_case`dır ve complete-case yalnız explicit operational seçim olabilir. Labels unique; positive category labels içinde; aggregation varsa provenance zorunludur.

`pair_cut_sweep_spec` explicit sorted values/range/spacing, rationale, owner/source, registration status/time, version/provenance, `analysis_label="predeclared_sensitivity_analysis"` ve `optimization_permitted=FALSE` taşır. Production policy yalnız predeclared sweep kabul eder; requested values registered setin subset'i olmalıdır.

Gold terminology structural gate; scientific certification değildir. Context snapshot'ında gold terimleri `conditionally_allowed` olarak tutulur ve genel `allowed` listesine henüz girmez. `pair_gold_terminology_available(context, classification_design=TRUE)` ancak validated gold reference evidence ve nonempty positive class ile true olur; analysis-level terminology resolver ancak bundan sonra conditional listeyi açar. Gate yoksa false-positive/negative, sensitivity, specificity, accuracy, PPV/NPV isimleri yasaktır; neutral directional discordance isimleri kullanılır.

### 25.5 Version impact

| Contract/schema | Önce → sonra | Gerekçe |
|---|---:|---|
| `condition_registry` | 2 → 3 | robustness conflict, criterion unit/leakage ve cut-sweep typed codes |
| `spec_schema` | 2 → 3 | criterion, group, cut-sweep ve criterion-evidence spec'leri; lossless decision policy |
| `context_schema` | 1 → 2 | validated criteria/groups, terminology gate ve M4 metadata ownership |
| `canonical_schema` | 1 → 2 | construct-review allowed-values ve context-linked criterion/robustness semantics |
| `design_contract` | 1 → 2 | robustness equality, criterion link, group reference/authorization eligibility |
| `analysis_plan_contract` | 2 → 3 | M4 selector/auto-dispatch contracts |
| `estimand_contract` | 2 → 3 | M4 exact IDs, denominators, weighting ve suppression status |
| `method_registry` | 2 → 3 | complete four-module M4 metric/method/dispatch rows |
| `inference_validation_registry` | 1 → 2 | M4 families için planned/not-validated kayıtlar; auto inference kapalı |
| `result_schema` | 1 → 2 | suppressed estimate status ve centralized privacy artifact behavior |

`design_schema=1`, `analysis_plan_schema=2` ve `backend_registry=3` kalır: object field shape veya production backend mapping değişmemiştir. Canonicalization byte semantics değişmediği için `canonicalization=1`; SHA-256 algoritması ve fingerprint envelope değişmediği için `fingerprint=1` ve `fingerprint_algorithm="sha256"` kalır. Context/data/design/analysis ID'leri etkilenen embedded contract versions nedeniyle kontrollü değişebilir; bu fingerprint algoritması değişikliği değildir.

Bu repair M4 estimator implementation'ı, group `lme4`, polychoric/polyserial, optimized cut selection, overall audit verdict veya quality score eklemez. Review ve history-preserving main merge + main CI sonrasında oluşturulacak `pre-m4-contract-baseline` tag'inden önce M4 başlamaz.

## 26. Pre-M5 one/two-facet contract repair

Bu repair yalnız experimental G-study'nin önceden ilan edilmiş `one_facet` ve `two_facet` template tablolarını tamamlar; `score_gstudy()` estimator'ı, bootstrap, D-study, yeni public API veya yeni feature eklemez. Object of measurement bütün v0.1 template'lerinde `person_id`dir. G ve Φ yalnız complete fully crossed, all-random facet tasarımlarında current observed-design divisor'larıyla tanımlıdır; `composite = NULL` dışında composite, fixed/nested/mixed facet, sparse/incomplete crossing ve explicit replicate desteklenmez.

`one_facet` için `pair_gstudy_one_facet_reml_v1`, `two_facet` için `pair_gstudy_two_facet_reml_v1` registry method ID'leri; exact `lme4` formula placeholders, residual mappings, component-divisor tabloları, `relative_g`/`absolute_phi` estimand satırları ve result provenance kayıtları dondurulmuştur. Nested veya incomplete crossing, person olmayan object ve random/fixed role karışımı `analysis_contract_violation`; fixed facet `gstudy_fixed_facet_unsupported`; explicit replicate `gstudy_replicate_unsupported` ile açıkça durur. Silent model simplification veya hidden replicate random effect yoktur.

| Contract/schema | Önce → sonra | Gerekçe |
|---|---:|---|
| `gstudy_template_contract` | 1 → 2 | A/B template status, person/all-random ve design restrictions |
| `method_registry` | 4 → 5 | A/B exact REML formula, method ID ve residual mapping |
| `estimand_contract` | 4 → 5 | A/B component/divisor ve G/Φ error equations |

`condition_registry`, `gstudy_control_contract`, canonical schema, canonicalization, fingerprint ve result schema değişmez. Bu kapsam genişletmesi değil, önceki blocker'ı kapatan contract completion'dır. M5 estimator implementation'ı bu repair ile başlamaz.

## 27. Pre-M5 Template-C condition-mapping repair

Bu repair, `person_item_condition` template'inde zorunlu `condition_id` facet'inin canonical observed data içinde önceki sözleşmede temsil edilmediği preflight blocker'ını kapatır. Robustness `conditions` tablosunun anlamı değişmez: yalnız original-response ↔ perturbed-response manifest'idir ve Template C'ye join edilmez.

Yeni optional canonical tablolar `scoring_conditions(condition_id, condition_label)` ve `rating_conditions(rating_id, condition_id)`dır. `rating_conditions.rating_id` primary key'tir; böylece bir rating en fazla bir scoring-protocol condition'a bağlanabilir. İki foreign key sırasıyla canonical `ratings.rating_id` ve `scoring_conditions.condition_id`ye gider. `condition_label` non-empty presentation/provenance bilgisidir; identity, crossing ve template C model term'i yalnız `condition_id` üzerinden kurulur.

Template C, selected eligible her rating için explicit mapping, dictionary karşılığı, predeclared random `item_id` ve `condition_id` facets ve complete `person × item × condition` observed crossing ister. `prompt_id`, `model_id`, `response_id`, source, extension column, implicit default ya da robustness conditions proxy'si kullanılamaz. Bu repair estimator, `lme4` fit, bootstrap, G/Φ hesaplama, D-study veya Shiny eklemez.

| Contract/schema | Önce → sonra | Gerekçe |
|---|---:|---|
| `canonical_schema` | 2 → 3 | iki yeni optional relational canonical tablo ve key/FK sözleşmesi |
| `canonicalization` | 1 → 2 | canonical table-order ve typed data payload semantics'i genişledi |
| `design_contract` | 2 → 3 | Template-C condition mapping/declaration eligibility gate'i |
| `gstudy_template_contract` | 2 → 3 | Template-C'nin exact condition source ve proxy yasağı |
| `method_registry` | 5 → 6 | Template-C production method row'una canonical condition source eklendi |
| `estimand_contract` | 5 → 6 | Template-C G/Φ estimand universe'i mapping source ile kesinleştirildi |
| `condition_registry` | 4 → 5 | `duplicate_rating_condition_mapping` typed error'ı |

SHA-256 primitive, fingerprint algorithm ve fingerprint envelope değişmez (`fingerprint=1`, `fingerprint_algorithm="sha256"`). Ancak canonical schema/canonicalization version'ları payload'a dahil olduğundan, önceki fixture'larda yeni tablolar `NULL` olsa bile data fingerprint kontrollü olarak değişir. Bu bir observed rating değeri/kolonu/normalization değişikliği değil, versioned canonical envelope değişikliğidir; eski tag'ler değiştirilmez.
