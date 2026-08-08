# PAIR — Literatür Kanıt Matrisi

**Kapsam:** Otomatik/AI puanlarının psikometrik denetimi<br>
**Tarama kesim tarihi:** 8 Ağustos 2026<br>
**Kaynak sayısı:** 26 çekirdek kaynak

## İnceleme yöntemi ve sınırı

Bu çalışma kodlama öncesi karar üretmek için hazırlanmış **hızlı mini scoping review/evidence map** niteliğindedir; ön-kayıtlı, çift değerlendiricili tam sistematik derleme değildir. Bu ayrım, bulgunun gücünü abartmamak için önemlidir.

Arama ve seçim yaklaşımı:

- başlangıç noktaları: AERA/APA/NCME, ITC/ATP, ETS automated-scoring çerçeveleri ve kullanıcının belirttiği 2025–2026 AI-score çalışmaları;
- ileri/geri izleme temaları: agreement, human benchmark, repeated scoring, robustness, external relations, subgroup/conditional bias, decision consequences, G-Theory ve classification consistency;
- güncellik katmanı: 2024–2026 LLM puanlama ve düzenleyici değerlendirmeleri;
- yöntem katmanı: ICC seçimi, Bland–Altman, CCC, G-study/D-study ve karar tutarlılığına ilişkin temel kaynaklar;
- dahil etme: standard/rehber, temel yöntem kaynağı, hakemli çerçeve/ampirik çalışma veya doğrudan PAIR sözleşmesini etkileyen güncel araştırma;
- dışlama: model eğitimi, prompt mühendisliği performans yarışmaları, otomatik feedback, API kullanım kılavuzları ve yalnızca model accuracy leaderboard'ları.

Kaynakların farklı rolleri vardır. “Standard/rehber” satırları normatif kapsamı; “yöntem” satırları estimand ve varsayımları; “ampirik” satırlar güncel riskin gerçekten gözlendiğini; “araç/framework” satırları uygulanabilirliği destekler. Tek bir ampirik çalışma evrensel eşik üretmek için kullanılmamıştır.

## Kanıt alanlarının üst düzey haritası

| Kanıt alanı | Hedef iddia | Minimum tasarım | PAIR karşılığı |
|---|---|---|---|
| Kullanım ve construct uyumu | Puanın amaçlanan yorum/kullanımla ilişkisi açık mı? | amaç, rol, stakes, construct ve puanlama politikası | `audit_context()` + evidence ledger |
| Önceden tanımlı program kriteri | Kurumun bağlama dayalı metric/tolerance kuralı karşılandı mı? | predeclared metric, scope, comparator, uncertainty rule, coverage ve rationale | `audit_context(acceptance_criteria = ...)` + criterion-level evaluation |
| Tasarım yeterliliği | İstenen estimand veriyle tanımlanabilir mi? | eşleştirme, ölçek, facet ve hücre yapısı | `audit_design()` |
| Human–AI agreement | Kaynaklar aynı yanıta benzer puan veriyor mu? | aynı yanıtların iki kaynakça puanlanması | `score_agreement()` |
| Sistematik farklar | Fark yönlü, düzeye/maddeye/model koşuluna bağlı mı? | eşleştirilmiş kaynak puanları | `score_differences()` |
| Repeatability/reproducibility | Puan aynı ve değişen koşullarda ne kadar kararlı? | tekrarlar veya karşılaştırılabilir koşullar | `score_stability()` |
| Robustness | Yapı-dışı/önemli değişime beklenen tepki veriliyor mu? | gerekçeli ve eşlenmiş original–perturbed veri | `score_robustness()` |
| Dış ilişkiler | Dış değişken ilişkileri beklenen örüntüde mi? | uygun düzeyde ve bağımsız dış ölçüt | `score_relations()` |
| Grup/bias kanıtı | Hata ve karar farkı grup üyeliğine göre koşullu değişiyor mu? | yeterli grup hücreleri ve referans düzeyi | `group_diagnostics()`; ileri entegrasyon |
| Karar/sonuç | Kaynak değişimi gerçek kararı ne kadar değiştiriyor? | gerçek toplulaştırma ve cut politikası | `decision_concordance()` |
| Genellenebilirlik | Hedef evrende hangi facet'ler hata yaratıyor? | tanımlanabilir crossed/nested çok-facet tasarım | experimental `score_gstudy()` |
| Operasyonel izleme | Performans sürüm/zaman/popülasyonla kayıyor mu? | ardışık batch/sürüm ve anchor yapı | v0.1 stability facet; v0.2 `score_drift()` |

## Çekirdek evidence matrix

| # | Kaynak ve tür | Literatürdeki gereksinim | Psikometrik soru / uygun yöntem | PAIR'a bağlanan karar | Kanıt ağırlığı |
|---:|---|---|---|---|---|
| 1 | [AERA, APA, NCME (2014), *Standards for Educational and Psychological Testing*](https://www.testingstandards.net/uploads/7/6/6/4/76643089/9780935302356.pdf) — standard | Validity, testin içsel etiketi değil; belirli yorum ve kullanımlar için kanıt/kuram bütünüdür. Reliability/precision, fairness ve consequences ayrı ama ilişkili kanıt alanlarıdır. Otomatik puanlama yönteminin uygunluğu ve puan eşdeğerliği belgelenmelidir. | “Bu puan bu amaçla nasıl yorumlanacak?”; içerik, response process, internal structure, external relations ve consequences kaynaklarını ayrı kanıtla. | `audit_context()` zorunlu; `score_relations()` validity olarak adlandırılmaz; PAIR tek valid/fair verdict üretmez; score-only kapsam boşlukları raporlanır. | En yüksek: alan standardı |
| 2 | [ITC/ATP (2025), *Guidelines for Technology-Based Assessment*, v1.1](https://www.intestcom.org/upload/media-library/tba-guidelines-ver-11-july-2025-1754044782Z3vV9.pdf) — uluslararası rehber | AI puanlamada amaç/construct uyumu, bağımsız ve temsili validation, human–human ile human–AI kıyas, grup sonuçları, açıklık, unusual response kontrolü ve operasyonel monitoring gerekir. Program performans ölçüt ve kriterlerini kullanım bağlamına göre belirleyebilir; fairness tüm hedef gruplar için yorumların geçerli kullanımıyla ilgilidir. | Exact/QWK/RMSE/mean difference gibi scale-uygun birden çok uyum/fark ölçüsü; subgroup ve ongoing QC; validation sample bağımsızlığı; önceden tanımlı bağlamsal kriterler. | Human benchmark, provenance, grup diagnostics ve monitoring PAIR çekirdeğine girer. Evrensel threshold yoktur; `audit_context()` gerekçeli, predeclared `acceptance_criteria` kaydedebilir. Agreement tek başına yeterli sayılmaz. | En yüksek: güncel uluslararası rehber |
| 3 | [Williamson, Xi ve Breyer (2012), *A Framework for Evaluation and Use of Automated Scoring*](https://www.ets.org/research/policy_research_reports/publications/article/2012/jely.html) — çerçeve | Scoring capability, assessment purpose ile uyumlu olmalı; human agreement, dış ölçüt, task/population genellemesi, subgroup ve consequences birlikte değerlendirilmelidir. | Puan motorunun amaçlanan rolü nedir; görev/form/popülasyon değişince performans korunuyor mu; operasyonel ikame ne yapıyor? | PAIR modüllerinin çok-kanıtlı iskeletini destekler; `audit_context()` içinde AI rolü; relations, group, decision ve generalizability ayrı tutulur. | Yüksek: temel automated-scoring çerçevesi |
| 4 | [ETS (2021), *Best Practices for Constructed-Response Scoring*](https://www.ets.org/pdfs/about/cr_best_practices.pdf) — ETS iyi uygulama; 2022 ETS Research Report sürümü McCaffrey ve ark. | Bağımsız/temsili validation, criterion puan kalitesi, rating/section/total düzeyi, subgroup/conditional farklar, dış ilişkiler ve operasyonel etki birlikte incelenmelidir. Evrensel kabul eşiği yoktur; rol, stakes ve zarar belirleyicidir. Human rating kalitesi otomatik puan değerlendirmesinin tavanını sınırlar. | QWK, raw ve standardized mean difference ve diğer dağılım/fark ölçüleri; human benchmark; PRMSE/disattenuated association uygun çok-rater tasarımında; impact simulation. | Human referans otomatik truth değildir; benchmark gösterilir. Evrensel threshold/verdict yok; predeclared program kriteri ayrı olarak değerlendirilebilir. PRMSE güçlü aday fakat v0.2'ye, uygun reference modeliyle ertelenir. | Yüksek: uygulamalı ölçme rehberi |
| 5 | [Ramineni, Trapani, Williamson, Davey ve Bridgeman (2012), GRE automated essay scoring evaluation](https://www.ets.org/research/policy_research_reports/publications/report/2012/jdyu.html) — ampirik evaluation | Bir operational evaluation tek korelasyonla sınırlanmaz; QWK/correlation, standardized mean difference, dış ilişkiler, subgroup, unusual responses ve karar/puan etkisi birlikte incelenir. | Kaynak uyumu kadar dağılım, yönlü fark, subgroup ve operational impact nedir? | `score_agreement()`, `score_differences()`, `score_relations()`, `group_diagnostics()` ve `decision_concordance()` birleşimi için örnek. | Orta-yüksek: büyük ölçekli uygulama |
| 6 | [Johnson, Liu ve McCaffrey (2022), *Psychometric Methods to Evaluate Measurement and Algorithmic Bias in Automated Scoring*](https://www.ets.org/research/policy_research_reports/publications/article/2022/keph.html) — yöntem çerçevesi | Measurement bias ile algorithmic bias aynı değildir. Grup ortalaması/MAE farkı tek başına yeterli olmaz; referans proficiency/puan düzeyine koşullu farklar incelenmelidir. | `AI − reference` farkı grup ve referans düzeyi etkileşiminde değişiyor mu? | Temel `group_diagnostics()` hem ham hem koşullu farkı raporlar; ileri D-AI scoring bias/DIF motorunu tekrar yazmaz. “Fair/unfair” sonucu vermez. | Yüksek: doğrudan psychometric bias yöntemi |
| 7 | [Tay, Woo, Hickman ve Saef (2022), ML tabanlı assessment'ta measurement bias](https://journals.sagepub.com/doi/10.1177/25152459211061337) — yöntem | ML puanında grup farkı, ground-truth/criterion düzeyine koşullu intercept, slope ve prediction accuracy ayrımlarıyla değerlendirilmelidir. | Gruplar için conditional mean difference, slope ve error değişiyor mu? | v0.1'de koşullu regression/interaction ve bootstrap CI; örneklem yetersizse yalnız betimsel çıktı ve açık uyarı. | Orta-yüksek: uygulanabilir bias ayrımı |
| 8 | [Loukina, Madnani ve Zechner (2019), *The Many Dimensions of Algorithmic Fairness in Educational Applications*](https://aclanthology.org/W19-4401/) — fairness çerçevesi | Fairness tanımları birbiriyle çatışabilir; tek bir metriğin optimize edilmesi bütün fairness kavramlarını karşılamaz. Uygulamaya özgü zarar ve hedef tanımlanmalıdır. | Hangi fairness tanımı, hangi stakeholder ve hangi hata maliyeti? | Fonksiyon adı `fairness()` olmaz; `group_diagnostics()` kanıt sunar. Context nesnesi fairness hedefini ve protected-group gerekçesini kaydeder. | Yüksek kavramsal uyarı |
| 9 | [Speer, Oswald ve Putka (2025), *Reliability Evidence for AI-Based Scores*](https://journals.sagepub.com/doi/10.1177/10944281251346404) — güncel yöntem | AI puanının yerleşik bir ölçüyle korelasyonu, yalnız paralel-test varsayımı altında reliability kanıtı olabilir; bu varsayım çoğu durumda karşılanmaz. Reliability katsayısı amaçlanan genelleme ve tekrar koşuluyla eşleşmelidir. | Aynı girdinin aynı koşuldaki tekrarında mı, yoksa model/prompt değişiminde mi genelleme hedefleniyor? | Agreement ile stability ayrılır; `score_stability()` repeatability/reproducibility etiketlerini zorunlu kılar; dış korelasyon reliability diye raporlanmaz. | Yüksek: doğrudan PAIR çekirdek ayrımı |
| 10 | [Debelak ve Ziegler (2026), *Testing standards for AI-based scores in automated essay scoring*](https://journals.plos.org/plosone/article?id=10.1371%2Fjournal.pone.0354680) — güncel çerçeve | Reliability, validity ve fairness ayrı kanıt alanlarıdır; aynı girdinin tekrar puanlanması ve yapı-dışı input/prompt değişikliklerine robustness, üretken AI puanları için özel önem taşır. | Aynı koşulda tekrar puan ne kadar değişiyor; construct-irrelevant değişime duyarlı mı? | `score_stability()` ve `score_robustness()` MUST. Robustness verisini üretmez; eşlenmiş, önceden sınıflandırılmış perturbation ister. | Yüksek güncellik; paket kapsamına doğrudan uygun |
| 11 | [Ofqual (2026), *Principles of AI use in marking*](https://www.gov.uk/government/publications/principles-of-ai-use-in-marking/principles-of-ai-use-in-marking) — düzenleyici çalışma | Human agreement tek başına validity güvencesi değildir. Gerekli kanıt stakes ve AI'nın role göre artar; transparency, fairness, accountability, human oversight, monitoring ve consequences gerekir. Güncel LLM'lerde aynı yanıtın aynı çıktıyı vermesi garanti değildir. | AI QA aracı mı, ikinci puanlayıcı mı, primary/sole marker mı; sürüm/popülasyon değişiminde izleme nasıl yapılacak? | `audit_context()` rol/stakes kaydeder; v0.1 time/version stability, v0.2 drift; rapor, PAIR dışındaki governance boşluklarını listeler. | En yüksek bağlamsal/düzenleyici önem |
| 12 | [Pack, Barrett ve Escalante (2024), LLM'lerin tekrarlı essay scoring değerlendirmesi](https://doaj.org/article/7b38bf3f0de448dc8f48ab09a9243db5) — ampirik | Aynı modelin tekrarlı puanları değişebilir; model bazında uyum ve güvenirlik farklılaşır. Tek çalıştırmalı model karşılaştırması kararlılığı gizler. | Yanıt içi run varyansı, exact/switch ve model bazlı tekrar kararlılığı nedir? | `run_id` ve yeterli tekrar, stability için tasarım koşuludur; model özetleri run belirsizliğiyle raporlanır. | Orta: güncel risk gösterimi |
| 13 | [Wang ve ark. (2025), LLM rater'ları için G-Theory ve MFRM analizi](https://www.sciencedirect.com/science/article/pii/S2666920X25001213) — ampirik/yöntem | İnsan ve LLM rater grubu, scoring occasion ve tasarım değişiklikleri çok-facet ölçme modelleriyle incelenebilir; G-study/D-study uygulanabilir fakat tasarım-özel yorum gerekir. | Person/response, rater group ve occasion bileşenleri nedir; facet sayısı değişince hedef katsayı nasıl değişir? | AI scoring'e G-Theory uygulamasının savunulabilirliğini destekler. PAIR yine de full MFRM yapmaz; v0.1 G-study tasarımlarını sınırlar. | Orta-yüksek: güncel doğrudan örnek |
| 14 | [Shyr ve ark. (2025), AI model output repeatability/reproducibility framework](https://pmc.ncbi.nlm.nih.gov/articles/PMC12637745/) — güncel çerçeve | Repeatability aynı model, prompt ve ayarlarda tekrarı; reproducibility önceden tanımlı değişen koşulları ifade eder. Bunlar tek stability yüzdesine birleştirilmemelidir. | Hangi koşullar sabit, hangileri değişti; değişimin hedef evreni nedir? | `score_stability()` modu `repeatability` veya `reproducibility` olur; model/prompt/interface/time facet'leri ayrı sonuçlar. | Orta-yüksek: terminolojik netlik |
| 15 | [Kumar ve ark. (2023), AES robustness değerlendirmesi](https://journals.uic.edu/ojs/index.php/dad/article/view/12448) — ampirik | AES sistemleri küçük yapı-dışı değişikliklere aşırı duyarlı (oversensitive) ve büyük/anlamlı değişikliklere gereğinden duyarsız (overstable) olabilir. Robustness yalnız “puan değişmedi” değildir. | Değişmemesi gereken durumda invariance; değişmesi gereken durumda beklenen değişim fark ediliyor ve doğru yönde mi? | `score_robustness()` perturbation için `expected` değerini invariant, increase, decrease veya change olarak ister; `expected_change_detection_rate` ve `direction_compliance` raporlar. | Orta-yüksek: iki yönlü robustness gerekçesi |
| 16 | [Bejar, Flor, Futagi ve Ramineni (2014), *On the Vulnerability of Automated Scoring to Construct-Irrelevant Response Strategies (CIRS): An Illustration*](https://www.ets.org/research/policy_research_reports/publications/article/2014/jtfs.html) — yöntem/ampirik | Construct-irrelevant lexical substitutions ile orijinal yanıtı eşleyerek otomatik puanlayıcının istenmeyen özelliklere duyarlılığı test edilebilir. | Eşlenmiş değişiklik sonrası transition, yön ve scale uygunsa signed/absolute score difference nedir? | Robustness'ın paired `pair_id`, change taxonomy ve önceden construct değerlendirmesi gereksinimini destekler. | Orta: klasik stress-test yaklaşımı |
| 17 | [Ding ve ark. (2020), *Checklist for Behavioral Testing of NLP Models*](https://arxiv.org/abs/2007.06796) — davranışsal test çerçevesi | Minimum-functionality, invariance ve directional-expectation testleri model davranışını farklı beklentiler altında sınar. | Belirli input dönüşümünde beklenen davranış neydi ve model bunu ne oranda sağladı? | PAIR metin perturbation üretmez; dışarıda oluşturulan çiftlere invariance/directional contract uygular. | Orta: NLP test tasarımı; psikometrik hüküm değil |
| 18 | [Brennan (1992), *Generalizability Theory*](https://onlinelibrary.wiley.com/doi/10.1111/j.1745-3992.1992.tb00260.x) — temel yöntem | Ölçme koşullarının birden çok hata kaynağı olduğunda varyans bileşenleri, hedef evren ve relative/absolute karar ayrımı gerekir. | Object of measurement nedir; facet'ler random/fixed, crossed/nested mi; relative G ve absolute Φ için hata terimleri hangileri? | `score_gstudy()` formülü kullanıcıya gizlemez; universe-of-admissible-observations ve karar türü zorunlu parametrelerdir. | En yüksek: G-Theory temeli |
| 19 | [Brennan (2001), *Generalizability Theory*](https://link.springer.com/book/10.1007/978-1-4757-3456-0) — temel monografi | G-study ile D-study ayrıdır; D-study'de facet örneklem büyüklüğü değişimi ancak tanımlı genelleme evreni altında yorumlanır. Fixed facet ve random facet farklı biçimde ele alınır. | Tahmin edilen bileşen hangi evrene genelleniyor; D-study'de hangi facet sayısı gerçekten değiştirilebilir? | Named model/prompt çoğu kez fixed; bu durumda “model sayısı slider'ı” yasaklanır. `score_dstudy()` doğrulama sonrası v0.2'ye ertelenir. | En yüksek: D-study sınırları |
| 20 | [NCME, G-Theory instructional module](https://higherlogicdownload.s3.amazonaws.com/NCME/4b7590fc-3903-444d-b89d-c45b7fa3da3f/UploadedImages/ITEMS_content/DM39/DM39.pdf) — yöntem özeti | Tasarımın crossed/nested yapısı, object/facet ayrımı ve variance-component decomposition doğru kurulmadan katsayı anlamlı değildir. | Veri hücreleri bağlı mı; etkileşimler tanımlanabilir mi; ölçme koşulları örneklenmiş mi? | `audit_design()` G-study eligibility, cell coverage ve estimability raporu verir; all-interactions modeli otomatik kurmaz. | Yüksek: uygulama rehberi |
| 21 | [Koo ve Li (2016; düzeltilmiş ICC tablosu), ICC seçimi ve raporlama rehberi](https://pubmed.ncbi.nlm.nih.gov/27330520/) — yöntem | “ICC” tek katsayı değildir: one/two-way, random/mixed, single/average ve consistency/absolute-agreement seçimi tasarıma ve kullanıma bağlıdır; form açık raporlanmalıdır. One-way ICC(1) absolute-agreement formudur; backend terminolojisi bu estimand adının yerine geçmez. | Rater'lar hedef evrenden mi; aynı set mi; tek rater mı ortalama mı kullanılacak; sistematik fark hata mı? | `pair_icc()` beş kararı backend'den bağımsız kaydeder; `score_agreement()` generic `ICC=.x` vermez ve yalnız doğrulanmış support matrix'i açar. | Yüksek: ICC sözleşmesi için doğrudan |
| 22 | [Bland ve Altman (1986/1996 author resources), method agreement ve measurement error](https://www-users.york.ac.uk/~mb55/meas/accept.htm) — temel yöntem | Korelasyon agreement ölçmez; iki yöntemin farkları ve limits of agreement incelenmelidir. Aynı koşuldaki tekrarlar için within-subject SD ve `1.96 × sqrt(2) × s_w` repeatability coefficient score biriminde bir sınırdır; evrensel “iyi” eşiği değildir. | Ortalama fark/LoA ve heteroscedasticity nedir; aynı koşuldaki iki tekrarın mutlak farkı için yaklaşık %95 sınır nedir? | Continuous puanda agreement LoA ile; stability ise ayrı within-response range/SD/MAD ve explicit RC95 ile raporlanır. Random-facet variance decomposition `score_gstudy()` kapsamındadır. | En yüksek: method-comparison ve repeatability temeli |
| 23 | [Lin (1989), Concordance Correlation Coefficient](https://doi.org/10.2307/2532051) — temel yöntem | Pearson korelasyonu precision'ı ölçerken CCC accuracy ile precision'ı birlikte değerlendirir; sürekli iki yöntem uyumunda daha uygun bir tamamlayıcıdır. | İki sürekli puan kaynağı 45° concordance çizgisine ne kadar yakındır? | Continuous agreement setine CCC eklenir; yine de fark/LoA ve tasarım-özel ICC'nin yerine tek başına geçmez. | Yüksek: estimand temeli |
| 24 | [Livingston ve Lewis (1995), *Estimating the Consistency and Accuracy of Classifications Based on Test Scores*](https://onlinelibrary.wiley.com/doi/abs/10.1111/j.1745-3984.1995.tb00462.x) — karar yöntemi | İki kaynağın mevcut karar concordance'ı, tekrarlı uygulamalardaki classification consistency ve true/mastery durumuna göre classification accuracy aynı değildir. | Kaynak değişimi aynı öğrenciyi aynı kategoriye mi koydu; karar tekrarında kararlı mı; gold-standard/true-status kanıtı var mı? | `decision_concordance()` adı korunur. Operational/normative reference yalnız yönlü discordance üretir; false pass/fail ve accuracy dili savunulabilir gold standard gerektirir. | Yüksek: terminolojik ayrım |
| 25 | [Yandi (2026), agreement metric operating characteristics simulation](https://www.frontiersin.org/journals/psychology/articles/10.3389/fpsyg.2026.1705653/full) — güncel simülasyon | Agreement göstergeleri ölçek, dağılım, sistematik fark, rastgele hata ve örneklem koşullarına farklı duyarlılık gösterir; tek metrik farklı bozulma türlerini ayıramaz. | Hangi metric hangi veri üretim koşulunda neye duyarlı; point estimate belirsizliği ne? | Scale-specific metric bundles ve simülasyonla doğrulama gerekir; v0.1 hiçbir metriği evrensel lider ilan etmez. PAIR test verileri/simülasyonları kapsam sonrası geliştirilmeli. | Orta-yüksek: güncel operating-characteristics kanıtı |
| 26 | [Zhou (2026), *Evaluating AI-Based Automated Essay Scoring Through Signal Detection Theory: Beyond Aggregate Agreement Metrics*](https://journals.sagepub.com/doi/10.1177/01466216261471171) — güncel yöntem/ampirik | Aggregate QWK, discrimination ile rater response criteria/threshold davranışlarını gizleyebilir. SDT bu bileşenleri ayırır; çalışma ayrıca LLM'lerde centrality ve score compression örüntüleri göstermiştir. | Düşük agreement, zayıf discrimination'dan mı yoksa response-criterion kaymasından mı geliyor; extreme kategori eşikleri nasıl kullanılıyor? | v0.1'e yeni fonksiyon eklenmez. `score_differences()` transition/compression sinyallerini betimler; formal ordinal SDT için v0.2 `threshold_diagnostics()`/rater-model adayı ve simulation validation gerekir. | Yüksek güncellik ve doğrudan problem uyumu |

## Kanıt sentezi: zorunlu ayrımlar

### 1. Agreement, reliability değildir

Agreement, iki kaynak arasındaki aynı-yanıt benzerliğidir. Reliability ise amaçlanan tekrar/genelleme işleminde skor farklılıklarının ne ölçüde korunacağını sorar. İnsan–AI QWK yüksekken aynı AI modelinin aynı yanıtı farklı run'larda değiştirmesi mümkündür. Dış ölçüt korelasyonu da paralel-form varsayımı karşılanmadıkça reliability değildir.

PAIR sonucu:

- `score_agreement()` kaynaklar arası;
- `score_stability(mode = "repeatability")` aynı koşul tekrarları;
- `score_stability(mode = "reproducibility")` tanımlı koşul değişimleri;
- `score_gstudy()` çok-facet genelleme

olarak ayrılır.

### 2. Sistematik difference, otomatik “bias” değildir

`AI − human` gözlenen bir fark estimand'ıdır. Buna “error” veya “bias” denebilmesi için human/reference politikasının amaçlanan score interpretation için savunulmuş olması gerekir. Tek insan puanlayıcı, adjudicated consensus, rater ortalaması ve latent true-score estimate aynı referans değildir.

PAIR sonucu: birincil fonksiyon `score_differences()` olur. Rapor `reference = ...` bilgisini başlıkta taşır. `score_bias()` adı v0.1'de kullanılmaz; ileride uyumluluk alias'ı olsa bile hüküm üretmez.

Central-tendency/compression örüntüsü için PAIR üç ayrı diagnostic üretir: `conditional_transition_pattern`, `spread_compression_pattern` ve `extreme_category_inward_movement`. Continuous veya `equal_spacing = TRUE` puanlarda ayrıca conditional mean difference verilebilir. Bu diagnostic'ler sayılarak “3/3 → central tendency detected” gibi literatür dışı bir karar kuralı oluşturulmaz.

### 3. Validity katsayı değildir

Dış ölçüt korelasyonu, “evidence based on relations to other variables” sağlar. Construct coverage, response process, internal structure, consequences ve kullanım mantığı yoksa tek korelasyon “validity = .72” değildir.

PAIR sonucu: `score_relations()` Human–criterion ve AI–criterion ilişkilerini ve bağımlı farklarının CI'sini gösterir; başlıkta “relations evidence” yazar.

### 4. Group disparity, otomatik fairness hükmü değildir

Uygun continuous/equal-spacing ölçekte grupların MAE'leri farklı olabilir; bu fark referans score dağılımı, item mix, sample size veya heteroscedasticity ile açıklanabilir. Öte yandan eşit overall MAE koşullu bias'ı gizleyebilir. Eşit aralığı savunulmayan ordinal puanda transition ve category-specific örüntüler kullanılmalıdır. Fairness ayrıca construct, erişilebilirlik, fırsat, zarar ve governance boyutlarını içerir.

PAIR sonucu: betimsel ve koşullu analiz birlikte; minimum hücre/uncertainty uyarısı; ileri DIF/D-AI scoring bias entegrasyonu; verdict yok.

### 5. Robustness iki yönlüdür

Construct-irrelevant küçük değişimde score invariance beklenebilir. Construct-relevant değişimde ise skorun uygun yönde değişmesi gerekir. Her durumda “unchanged is better” yanlış olabilir.

PAIR sonucu: her perturbation türü için uzman tarafından önceden `expected_behavior` tanımlanır; invariance, `expected_change_detection_rate` ve `direction_compliance` ayrı raporlanır. Böylece “sensitivity” terimi classification/gold-standard bağlamına ayrılır.

### 6. Decision concordance, classification accuracy değildir

İnsan kararını referans seçmek operasyonel olarak yararlı olabilir; bu, insan kararının gerçek mastery durumu olduğu anlamına gelmez. Aynı şekilde bir kez gözlenen human–AI concordance, AI'nın tekrar karar reliability'sini göstermez.

PAIR sonucu: gerçek scoring policy uygulanır; referans ilan edilir; “reference-positive/negative discordance” nötr terimleri varsayılandır. Operational veya normatif referans gold standard değildir. False-pass/fail, sensitivity, specificity ve accuracy yalnız bağımsız olarak savunulmuş criterion/gold-standard statüsü varsa gösterilir; kullanıcının yalnız bir etiket seçmesi yeterli değildir.

### 7. Evrensel threshold yoktur; predeclared program kriteri olabilir

ITC/ATP ve ETS iyi uygulamaları, performans kriterinin AI'nın rolü, stakes, puanın operasyondaki katkısı ve hata maliyetleriyle bağlantılı olmasını gerektirir. Bu, PAIR'ın eşik üretmesi anlamına gelmez. `audit_context()` sonuçlar görülmeden önce metric, scope, comparator, tolerance, uncertainty rule, minimum coverage ve rationale içeren `acceptance_criteria` kaydedebilir. Sonuç ilgili kriter için `met`, `not_met` veya `indeterminate` olur; hiçbir zaman bütünsel “audit passed” hükmüne dönüştürülmez. Post-hoc eklenen kriter yalnız keşifsel olarak işaretlenir.

### 8. Aggregate agreement, threshold davranışını gizleyebilir

Zhou (2026), SDT yaklaşımıyla discrimination ile response criteria/threshold etkilerinin ayrıştırılabileceğini göstermektedir. PAIR v0.1 transition, centrality ve score-compression örüntülerini `score_differences()` ve `decision_concordance()` içinde görünür kılar; bunları formal SDT parametreleri olarak adlandırmaz. Ayrı `threshold_diagnostics()` işlevi v0.2'de identifiability ve simulation çalışmasından sonra değerlendirilmelidir.

## Scale-specific yöntem haritası

| Ölçek | Birincil agreement | Fark/dağılım | Stability | Kaçınılacak otomatik seçim |
|---|---|---|---|---|
| Binary | exact agreement, Cohen κ; isteğe bağlı AC1; 2×2 tablo | signed difference, source-positive oranı | exact/switch, κ/AC1 | sensitivity/specificity için truth ilanı; QWK/ICC |
| Ordinal | exact, adjacent, linear ve quadratic weighted κ | transition matrix ve higher/equal/lower movement; isteğe bağlı `category_step_distance` | exact/adjacent, weighted κ, switch | `equal_spacing = FALSE` iken puan-birimli MAE/RMSE/mean difference/Δ; category-step sonucunu MAE diye adlandırma |
| Continuous | mean difference + LoA, CCC; explicit tasarım-özel ICC | MAE, RMSE, calibration intercept/slope, compression | within-response range/SD/MAD; repeatability'de explicit RC95 | Pearson r'yi agreement; observed stability'yi random-facet generalizability diye yorumlama |

Kappa prevalans/marjinal dağılımlara duyarlı olduğundan exact agreement ve confusion/transition table ile birlikte gösterilmelidir. Gwet AC1 binary/unweighted; AC2 ordinal ve explicit linear/quadratic kategori-sırası weights ile isteğe bağlı secondary agreement metric olabilir. İkisi de auto bundle'a girmez ve “prevalans sorununu çözen doğru cevap” gibi sunulmaz.

Ordinal puan için `equal_spacing = TRUE` açıkça gerekçelendirilirse MAE/RMSE ve mean difference açılabilir. Aksi halde kategori kodları yalnız sıralamayı temsil eder. `category_step_distance`, iki kategori arasında kaç sıralı basamak hareket edildiğini gösterir; puan birimindeki uzaklık değildir.

## Belirsizlik ve bağımlılık için literatürden çıkan sözleşme

1. Point estimate tek başına verilmez; mümkün olduğunda güven aralığı gerekir.
2. Varsayılan resampling birimi, en üst bağımsız örnekleme birimi olmalıdır. Aynı kişinin çok maddesi varsa satır bootstrap'ı yasaktır; en az person-cluster bootstrap gerekir.
3. Hem kişi hem madde evrenine genelleme isteniyorsa çok-yönlü/design-aware bootstrap veya uygun model tabanlı yöntem gerekir; yalnız person bootstrap sonucu bu kapsamla etiketlenemez.
4. Paired karşılaştırmalarda çift bozulmamalıdır: human–AI, original–perturbed ve source–criterion farkları aynı bootstrap örneğinde birlikte tutulmalıdır.
5. Küçük grup ve seyrek kategori koşullarında percentile CI yanıltıcı olabilir; tahmin “not stable” uyarısıyla verilmeli veya bastırılmalıdır. Evrensel tek minimum `n` yerine effective cells ve interval genişliği gösterilir.
6. G-study variance-component ve katsayı belirsizliği parametric veya tasarım-uygun cluster bootstrap ile değerlendirilmelidir; sınırdaki bileşenlerde Wald CI varsayılan olmamalıdır.

## Missing-data ilkeleri

- Varsayılan, her estimand için gerekli eşleştirilmiş hücrelerde available-case analizidir; blanket listwise deletion yapılmaz.
- Paket imputasyon yapmaz.
- Her sonuç kendi paydasını, dışlanan çift sayısını ve eksiklik nedenini raporlar.
- Kaynaklar arasında differential missingness ayrıca tabloya alınır; eksik AI puanı sessizce disagreement sayılmaz.
- G-study için cell coverage, disconnected component ve facet-level missingness tasarım uyarısıdır; REML'nin unbalanced veri kabul etmesi tasarımın genellenebilir olduğu anlamına gelmez.
- Group analysis'te missing group değeri ayrı “unknown” olarak otomatik sınıflanmaz; kullanıcı politikası gerekir.

## Eksik ama önemli kanıt alanları

Tarama, başlangıç planına iki ek gereksinim getirmiştir:

### Zorunlu kullanım/provenance sözleşmesi

Model adı, prompt ID, run ve score yetmez. API/GUI, model snapshot, tarih, decoding, rubric, parsing, retry ve human reference üretimi kaydedilmelidir. Bu nedenle `audit_context()` v0.1'e eklenmiştir.

### Operasyonel drift/monitoring

Standartlar, bağımsız validation sonrasında da population, item, model version ve zaman boyunca monitoring ister. v0.1'de `score_stability()` içinde time, version veya batch facet'iyle temel comparison sağlanmalı; kontrol limitleri, anchor design ve alarm governance içeren ayrı `score_drift()` v0.2'de geliştirilmelidir.

## Kaynakların v0.1'e toplu etkisi

| v0.1 kararı | Kaynak desteği |
|---|---|
| `audit_context()` ekle | Standards; ITC/ATP; Williamson; ETS Best Practices; Ofqual |
| Predeclared kullanıcı kriterlerini destekle; evrensel threshold üretme | ITC/ATP; ETS Best Practices; Ofqual |
| Agreement + human benchmark | ITC/ATP; Williamson; ETS Best Practices; Ramineni; Koo & Li; Bland–Altman |
| `score_bias()` → `score_differences()` | Standards; ETS Best Practices; Johnson; Tay |
| Stability'yi agreement'dan ayır | Speer; Debelak & Ziegler; Pack; Shyr; Ofqual |
| Robustness'ı iki yönlü yap | Debelak & Ziegler; Kumar; Bejar; Ding |
| `score_relations()`, validity değil | Standards; Williamson; ETS Best Practices |
| Basic group diagnostics; no verdict | ITC/ATP; Johnson; Tay; Loukina |
| Decision concordance MUST | Williamson; ETS Best Practices; Ramineni; Livingston & Lewis; Ofqual |
| Experimental G-study | Brennan; NCME module; Wang ve ark.; Speer |
| D-study'yi ertele | Brennan; tasarım/uncertainty gereksinimleri |
| Drift'i yol haritasına ekle | ITC/ATP; ETS Best Practices; Ofqual |
| Formal SDT/threshold diagnostics'i v0.2 araştırma adayı yap | Zhou 2026; v0.1'de differences/decision descriptive diagnostics |

## Sonuç

Literatür PAIR'ın temel tezini doğrulamaktadır: AI puan değerlendirmesi bir “en iyi katsayıyı seçme” problemi değil, **amaç ve tasarıma bağlı çok kaynaklı kanıt argümanı** problemidir. En kuvvetli v0.1, yeni istatistik icat eden değil; doğru estimand'ı doğru tasarımla eşleyen, uygun olmayan analizi durduran, insan benchmark'ını ve belirsizliği görünür kılan, AI-özel repeatability/robustness/provenance sorunlarını mevcut psikometrik yöntemlerle birleştiren sürümdür.
