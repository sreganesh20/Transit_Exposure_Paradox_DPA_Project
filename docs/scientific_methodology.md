# Scientific methodology

**Project:** The Transit Exposure Paradox â€” Evaluating Mobility-Aware Spatial Query Reliability in Chicago  
**Course:** CSP 571 â€” Data Preparation and Analysis  
**Team:** Sre Ganesh Subramaniam Ramanathan(A20644895); Ananya Tippisetti(A20707957)
**Evidence snapshot:** main at `9bc1eaf19182a1668394abe719e6fda3f29f3143` (post-PR #12, November 28, 2026).

This document describes the implemented study and the subsequent validation analyses. The primary results are the original archived full-scale Step 9Aâ€“9C outputs; Steps 10Bâ€“10D are supplementary diagnostics, not replacement models. Data acquisition and attribution are documented in [data_provenance.md](data_provenance.md). Numerical values below are drawn from the committed result tables at the evidence snapshot. Source inspection and archived execution evidence are distinguished from independent re-execution; this documentation does not certify a fresh run of the entire pipeline.

## 1. Research objective and scope

The study investigates how transit mobility information changes the interpretation and predictive estimation of spatial queries over recorded Chicago crime incidents during calendar year 2024. It addresses three complementary questions:

1. How does normalizing nearby recorded crime counts by CTA station activity change station rankings, including sensitivity to query radius and geographic coverage?
2. Does adding mobility predictors improve estimation of crime counts in ordinary rectangular queries and in a distinct, transit-centered query workload?
3. How do predictive errors and the value of mobility predictors change as the number of training queries increases?

The term **Transit Exposure Paradox** describes the empirical contrast observed in these analyses: mobility adjustment can substantially alter descriptive rankings, and mobility predictors can improve a transit-centered evaluation workload while worsening the query-weighted log error on the ordinary UCI holdout. These are related but distinct findings. Neither demonstrates a universal paradox, a causal transit effect or a measure of individual passenger safety.

The prediction task is same-city, same-year spatial query estimation using precomputed geographic and annual mobility information. The models do not forecast future crime or establish external generalization. The target is an aggregate count of geocoded recorded incidents in a query polygon, not an individual incident classification or a direct measure of crime risk.

## 2. Spatial data construction and eligibility

The pipeline combines UCI rectangular query definitions, Chicago's recorded 2024 crime incidents, CTA 2024 station entries, station geography and a municipal boundary snapshot. The 200,000 UCI rectangular rows are query definitions; their historical crime aggregates are not reused as the 2024 outcomes. The full study uses 256,583 cleaned geocoded incident records and 142 active CTA stations. Other UCI radius datasets are inventoried but not included in the primary modeling workload.

The source UCI rectangle coordinates are interpreted as EPSG:3435 (Illinois East State Plane, US survey feet), an inferred rather than authoritatively confirmed CRS. Rectangles are reconstructed in the native coordinate system from their centers and horizontal/vertical half-widths, then their complete polygons are transformed to EPSG:26916 (NAD83 / UTM zone 16N, metres). This preserves their projected orientation; substituting an axis-aligned UTM bounding box would change the query. CTA transfer squares are constructed in the metric projection with half-widths of 250, 500 and 750 metres (side lengths 500, 1,000 and 1,500 metres). The descriptive station-ranking analysis instead uses circles of radii 250, 500 and 750 metres. These two geometries must not be conflated.

Spatial point-in-polygon intersections count recorded crime incidents and active stations within each query and sum annual entries at the intersecting stations. A point can belong to several queries; query-level counts cannot be summed to obtain a unique citywide total. The 800-query pilot and full-scale augmentation were checked for consistency on 16 fields, with zero archived mismatches. Step 10B subsequently reconstructed all 200,000 UCI and 426 CTA geometries and reported negligible area and center differences from the processed data. These checks support implementation consistency, not independent confirmation of the inferred source CRS.

The committed 2026 Chicago municipal boundary serves as an observation-jurisdiction proxy. The fraction of each query polygon inside the boundary is calculated using projected areas. Near-complete coverage (called `fully covered` in the workload) requires at least 99.99% inside; outside-Chicago status is at most 0.0001%; other cases are partial. This numerical tolerance is not an assurance of complete incident reporting or of the exact 2024 boundary. Coverage eligibility is independent of crime count: eligible zero-count observations are retained. Partial and outside queries remain available for descriptive sensitivity analyses, but are excluded from the primary training and evaluation metrics.

| Workload | Near-complete | Partial | Outside | Total |
|---|---:|---:|---:|---:|
| UCI training | 136,637 | 28,304 | 1 | 164,942 |
| UCI center-block holdout | 35,054 | 4 | 0 | 35,058 |
| CTA transfer | 340 | 36 | 50 | 426 |
| Total | 172,031 | 28,344 | 51 | 200,426 |

Sources: [04b_augment_uci_queries.R](../04b_augment_uci_queries.R), [07a_integrate_geographic_coverage.R](../07a_integrate_geographic_coverage.R), [08a_full_workload_augmentation.R](../08a_full_workload_augmentation.R), [full coverage summary](../outputs/08a_full_coverage_summary.csv), [pilot validation](../outputs/08a_pilot_validation.csv), [geometry validation](../outputs/10b_spatial_overlap_full/geometry_validation.csv).

## 3. Descriptive station rankings (Steps 3â€“4 and 10C)

For station `s` and radius `r`, let `C(s,r)` denote nearby recorded incidents and `R(s)` its calendar-year CTA entries. The activity-adjusted measure is `100000 * C(s,r) / R(s)`. The denominator is the **central station's** entries, unlike the predictive mobility feature that sums entries across all stations in a query. Both raw and adjusted rankings are descending, with minimum ranks for ties. Station IDs provide deterministic top-ten tie-breaking. Only active stations with positive entries and valid geography enter the original ranking analysis.

Step 10C directly reconstructs the 426 original circular queries using metric buffers (30 segments per quadrant), validates all total and four category counts against the archived aggregates, and computes circle-specific geographic coverage. It reranks each eligible subset rather than retaining ranks calculated on the original 142 stations. Across-radius comparisons use common eligible station cohorts, including a 110-station cohort with near-complete coverage at all three radii. A 366-reporting-day sensitivity analysis also excludes the one incomplete-reporting station (Damen, 184 recorded days); complete reporting days do not establish continuous operation or equal exposure.

| Radius | Eligible stations | Original raw/adjusted Spearman | Coverage-aware Spearman | Coverage-aware median absolute shift | Eligible stations shifting >=20 places |
|---|---:|---:|---:|---:|---:|
| 250 m | 120 | 0.7143 | 0.5549 | 21.5 | 66 |
| 500 m | 116 | 0.7128 | 0.5495 | 24 | 71 |
| 750 m | 110 | 0.7011 | 0.5628 | 22 | 66 |

Substantial changes in rankings persist after coverage restriction, including the full-year sensitivity. Because the sample sizes differ, absolute rank shifts must be interpreted in context. The original cross-radius results show slightly higher overall Spearman correlations for adjusted rankings than raw rankings in all three radius pairs, but lower adjusted top-ten overlap in two pairs. Overall correlation and top-ranked membership are distinct notions of stability. Do not generalize these observations into a claim that normalization always reduces stability.

The adjusted ratio is a descriptive mobility proxy: its numerator includes nearby recorded crimes regardless of whether a victim was a CTA passenger, and entries do not measure unique persons, pedestrian footfall or person-time at risk. Overlapping circles can include the same incidents. The measure is not a validated crime rate for passengers.

Sources: [03_crime_spatial_join.R](../03_crime_spatial_join.R), [04_rank_stability.R](../04_rank_stability.R), [original cross-radius metrics](../outputs/04_cross_radius_metrics.csv), [10c_coverage_aware_rankings.R](../10c_coverage_aware_rankings.R), [coverage summary](../outputs/10c_coverage_aware_rankings/coverage_summary.csv), [within-radius metrics](../outputs/10c_coverage_aware_rankings/within_radius_metrics.csv), [cross-radius metrics](../outputs/10c_coverage_aware_rankings/cross_radius_metrics.csv).

## 4. Primary predictive design (Step 9A)

### 4.1 Target and predictor whitelist

Let `C` be the number of 2024 recorded crimes inside a query; `A` its area in square kilometres; `lat` and `lon` its geographic center in degrees; `S` the count of active CTA stations inside the query; and `R` their summed annual station entries. Natural logarithms are used.

| Role | Variable | Definition |
|---|---|---|
| Outcome | `log_crimes` | `log1p(C)` |
| Baseline | `log_area` | `log(A)` |
| Baseline | `lat_c` | `lat - 41.88` |
| Baseline | `lon_c` | `lon + 87.63` |
| Mobility addition | `log_stations` | `log1p(S)` |
| Mobility addition | `log_ridership` | `log1p(R)` |

The baseline uses three predictors; the augmented model uses all five. `log1p` permits zero-valued counts. Centering geographic coordinates improves interpretability/numerical scaling without changing their information content. Original UCI aggregate targets, contemporary crime-category counts, crime density and identifiers are excluded from the predictor whitelist. Seven other engineered fields (`width_m`, `height_m`, `aspect_ratio`, `perimeter_m`, `nearest_station_distance_m`, `station_density_per_km2`, `ridership_density_per_km2`) are retained in the processed dataset but not used as final predictors. The whitelist limits direct target leakage; it does not eliminate spatial dependence between responses.

### 4.2 Data splitting and model selection

UCI spatial blocks are defined by query centers using `floor((lat - 41)/0.020)` and `floor((lon + 88)/0.025)`. The original pilot holdout blocks remain held out in the expanded workload, and previously unseen blocks enter training. The eligible UCI training set has 136,637 queries across 29 blocks; the eligible holdout has 35,054 queries across six blocks. CTA queries are not used for model fitting or tuning. Evaluation uses the eligible UCI and CTA workloads. The 34,914 previously unused UCI holdout queries exclude pilot query IDs, but are a subset of the same holdout and not independent replication. Earlier POC evaluation results informed research development; the whole study should be described as exploratory.

Within the training set, five spatial CV folds are constructed by assigning complete blocks, in descending order of query count, to the currently least-populated fold. This balances query counts rather than block counts. One large block forms an entire fold, and fold counts range from 27,288 to 27,426 queries. The seed is `5712026`. GAM and RF hyperparameters are selected using pooled out-of-fold log MAE on the training workload. Models are then fitted on all eligible training queries. The held-out workloads are not used in the recorded fitting/tuning procedure. The same CV estimates also support model selection; they are not independent nested-CV performance estimates.

| Family | Implementation | Candidate settings | Full-scale selected settings |
|---|---|---|---|
| LM | Ordinary least squares on log target | No tuning grid | B and A: linear terms |
| GAM | Univariate additive thin-plate smooths (`mgcv`); large-data `bam`, fREML, discrete fitting | Basis dimensions 5, 10, 15 | B and A: k=10, bam |
| RF | `ranger` regression forest, 300 trees | Node size 5, 15, 30; mtry B: 1,2,3; A: 2,3,5 | B: mtry=2, node=15; A: mtry=3, node=5 |

GAM's helper handles constant and low-cardinality covariates and limits smooth basis size to feasible values. Candidate selection and model fitting are separate for the baseline and augmented configurations. Thus the experiment compares tuned predictive pipelines with a controlled feature-set difference, not an isolated causal effect of adding a predictor at fixed hyperparameters.

### 4.3 Evaluation definitions

Predicted log counts are clipped at zero; count predictions are `expm1(clipped_predicted_log)`. This ensures nonnegative predictions but does not generally estimate the conditional arithmetic mean count, due to nonlinear retransformation. Predictions are not rounded to integers for error computation.

Primary metric: mean absolute error on `log1p` counts (log MAE). Secondary metrics: log RMSE, log R-squared, count MAE, count RMSE and count R-squared. R-squared uses the evaluation-set observed mean as reference and may be negative. Relative model improvement is `100 * (MAE_B - MAE_A) / MAE_B`, calculated on common observations; positive values favor augmentation. Log MAE is the primary metric throughout; count-scale measures answer different questions.

| Family | UCI B log MAE | UCI A log MAE | UCI improvement | CTA B log MAE | CTA A log MAE | CTA improvement |
|---|---:|---:|---:|---:|---:|---:|
| LM | 0.169005 | 0.182344 | -7.89% | 0.753107 | 0.696782 | +7.48% |
| GAM | 0.149559 | 0.159151 | -6.41% | 1.083485 | 0.998946 | +7.80% |
| RF | 0.118644 | 0.121093 | -2.06% | 0.716316 | 0.502120 | +29.90% |

RF-B has the smallest UCI holdout log MAE, while RF-A has the smallest CTA transfer log MAE. These are observations on the fixed evaluation workloads, not proof of general optimality. Both CTA GAM models have negative log R-squared despite the relative benefit of augmentation. Internal CV log MAE improves with augmentation for all families, so the direction of the UCI final holdout result is not uniform across all evaluations.

Sources: [09a_model_helpers.R](../09a_model_helpers.R), [09a_model_training.R](../09a_model_training.R), [selected hyperparameters](../outputs/09a_ml_framework_full/selected_hyperparameters.csv), [spatial folds](../outputs/09a_ml_framework_full/spatial_folds.csv), [CV metrics](../outputs/09a_ml_framework_full/cv_metrics.csv), [final metrics](../outputs/09a_ml_framework_full/final_metrics.csv), [mobility comparisons](../outputs/09a_ml_framework_full/final_mobility_comparison.csv).

## 5. Exploratory statistical evaluation (Step 9B)

Step 9B uses archived predictions rather than fitting new models. It checks dataset identity, manifest dimensions, prediction keys, observed targets, back-transformation and independently reconstructed metrics. Within each family, predictions are paired by query ID on the same evaluation sample. For query `i`, define the absolute log error gain as `|y_i - yhat_B_i| - |y_i - yhat_A_i|`; the count-scale gain is analogous. A positive gain favors augmentation. Mean gain, relative gain and proportion improved/tied characterize different aspects of the effect.

For uncertainty sensitivity, 5,000 bootstrap replicates resample whole clusters with replacement. The geographic scheme uses six UCI holdout center blocks and 50 CTA center blocks; an alternative CTA scheme uses 119 station clusters. Within each scheme, two estimands are retained: query-weighted mean gain and equal-cluster-weighted mean gain. The archived 95% percentile intervals are conditional on the fitted models. They do not account for full model-fitting uncertainty, possible dependence between clusters, or the small number of UCI clusters. Alternative CTA cluster schemes use the same underlying observations, not independent replicates. No confirmatory significance or causal claims are warranted. For example, UCI GAM query-weighted gain is -0.009592, whereas equal-geographic-block gain is +0.002405; both corresponding intervals include zero. Aggregate deterioration does not imply deterioration in every region.

Sensitivity strata include coverage status, CTA half-width, UCI area bands, previously unused holdout IDs and augmented-predictor support flags. Support is defined by marginal firstâ€“99th percentile training bounds; it is not a multivariate support or definitive out-of-distribution test. In the eligible sample, 6.63% of UCI and 53.82% of CTA queries lie outside at least one augmented marginal bound. Coverage strata outside near-complete coverage are descriptive because their observed counts may reflect incomplete jurisdictional coverage.

The preliminary KS and Wilcoxon tests in Step 6 are historical exploratory analyses. Their nominal p-values do not account for the dependence of overlapping query observations and are not confirmatory evidence. Step 9B improves upon ordinary row-level resampling but does not establish spatial independence.

Sources: [09b_statistical_evaluation.R](../09b_statistical_evaluation.R), [cluster intervals](../outputs/09b_statistical_evaluation_full/cluster_intervals.csv), [paired comparisons](../outputs/09b_statistical_evaluation_full/paired_comparisons.csv), [stratified metrics](../outputs/09b_statistical_evaluation_full/stratified_metrics.csv), [support summary](../outputs/09a_ml_framework_full/support_summary.csv), [06_workload_validation.R](../06_workload_validation.R).

## 6. Training-size sensitivity (Step 9C)

The experiment uses six smaller training sizes (565, 1,000, 5,000, 20,000, 50,000 and 100,000) and three repeated nested samples per size. Each repetition starts with one randomly selected anchor per training block, then randomly permutes the remaining training queries. A prefix of that ordering defines each training size; all six model configurations share the same subset. This preserves all 29 blocks but overrepresents rare blocks at smaller sizes. The full-training-selected hyperparameters are held fixed across sizes, the GAM engine is fixed to `bam`, and the RF fitting seed is fixed. This is a fixed-strategy learning-curve experiment rather than optimally retuned models at every size.

The 108 new fits produce 324 evaluation records across the UCI holdout, CTA transfer and previously unused UCI subset. The archived full-size 136,637-query 9A fit is reused as a single reference for each configuration and workload (18 additional records, 342 total). The previously unused subset is not a third independent dataset. Means and sample standard deviations describe variability across the three nested samples, not confidence intervals. The single full-size endpoint has no replicate SD or new fit runtime and was generated in a different recorded software environment. Checkpoint signatures prevent incompatible runs from being reused.

CTA RF's mean relative log MAE gain remains positive at every tested training size (approximately 22â€“31%). UCI RF performance improves substantially with training volume for both configurations. CTA GAM performance deteriorates at larger source training sizes, demonstrating that additional training queries do not guarantee better workload transfer. Differences between the 100,000-query mean and single full-size reference do not justify selecting an optimal training size on the evaluation workload. Smaller-size per-query predictions were not archived; their aggregate metrics cannot be fully recomputed from prediction-level artifacts.

Sources: [09c_learning_curves.R](../09c_learning_curves.R), [methodology](../outputs/09c_learning_curves_full/methodology.txt), [learning-curve runs](../outputs/09c_learning_curves_full/learning_curve_runs.csv), [summary](../outputs/09c_learning_curves_full/learning_curve_summary.csv), [mobility gain summary](../outputs/09c_learning_curves_full/mobility_gain_summary.csv).

## 7. Spatial-dependence investigation (Step 10B)

Step 10B reconstructs original polygons, validates their areas and centers, and unions the 136,637 eligible training footprints. Evaluation area overlap is the intersection area with that union divided by total evaluation polygon area, avoiding double-counting overlapping training polygons. Near-complete overlap is at least 99.99%; no overlap means zero intersecting geographic area (boundary contact may remain). Incident sharing separately identifies cleaned crime points within the training footprint union and compares their membership with each evaluation query. Pooled membership fractions count repeated memberships across queries, not unique individuals or distinct crimes. Sharing proportions are undefined for zero-incident queries. Analogous area-overlap diagnostics are computed for CV validation polygons against their corresponding fold-training unions; CV incident sharing is not directly quantified.

| Diagnostic | UCI holdout | CTA transfer |
|---|---:|---:|
| Eligible queries | 35,054 | 340 |
| Mean overlapping area | 99.99754% | 85.03719% |
| Zero area overlap | 0 | 36 |
| Partial overlap | 135 | 45 |
| Near-complete overlap | 34,919 | 259 |
| Pooled shared incident memberships | 99.99155% | 89.55224% |

Mean CV area overlap is 99.96784%. These findings show that a center-block split is **not** a disjoint-footprint or independent-geography split. No eligible UCI holdout query has zero training area overlap. The primary UCI results measure estimation of held-out query definitions in a substantially overlapping observed city, not predictive performance in unseen geography. Spatial overlap is distinct from feeding target-derived features into the model, but materially limits generalization and the effective independent information in the evaluation.

Among the 36 eligible zero-area-overlap CTA queries across 18 stations, RF augmentation reduces log MAE by 14.68% (baseline 0.82020, augmented 0.69977); LM gains 7.22%, while GAM deteriorates by 0.82%. Equal-station weighting gives RF a 17.07% relative gain, with 14 of 18 stations improving. This provides descriptive evidence of an RF mobility benefit beyond positive-area overlap, without establishing independent replication, causal effects or external geographic generalization. The strata differ in geography, size and target distributions; the small no-overlap subset contains repeated station queries. The overlap investigation uses archived predictions and does not retrain models or alter the original split.

Sources: [10b_spatial_overlap_analysis.R](../10b_spatial_overlap_analysis.R), [overlap summary](../outputs/10b_spatial_overlap_full/overlap_summary.csv), [incident summary](../outputs/10b_spatial_overlap_full/incident_summary.csv), [CV overlap summary](../outputs/10b_spatial_overlap_full/cv_overall_summary.csv), [overlap improvement](../outputs/10b_spatial_overlap_full/overlap_improvement.csv), [station summary](../outputs/10b_spatial_overlap_full/station_summary.csv), [interpretation](../outputs/10b_spatial_overlap_full/interpretation.txt).

## 8. Count bias and retransformation sensitivity (Step 10D)

Step 10D uses the archived eligible final predictions and training OOF predictions. It checks query/model uniqueness, finite nonnegative values and consistency with archived log/count metrics. Signed count error is predicted minus actual; negative values represent underprediction. Relative aggregate bias is `100 * sum(prediction - actual) / sum(actual)` when the denominator is positive. The analysis includes descriptive observed-count bands and common fixed predicted-log intervals (cut points 2, 4, 6, 8 and 10 on the `log1p` scale) for calibration summaries; bin occupancies need not be equal.

| Family | CTA B signed bias (counts/query) | CTA A signed bias (counts/query) |
|---|---:|---:|
| LM | -553.27 | -526.51 |
| GAM | -617.14 | -404.29 |
| RF | -644.15 | -391.77 |

All six original CTA configurations underpredict on average. RF-A's aggregate relative count bias is approximately -30.00%, despite its superior primary log MAE. This is a systematic calibration limitation, not a reason to reinterpret the log-scale errors as count-scale accuracy.

A secondary global smearing sensitivity estimates a factor for each configuration from the pooled training OOF log residuals `mean(exp(actual_log - predicted_log))`. It forms `max(0, exp(predicted_log) * factor - 1)` for comparison only. No holdout outcomes are used to estimate the factor. OOF residuals were produced after tuning and may be spatially dependent; the correction assumes residual behavior transfers to the evaluation workload. It is not independent calibration or guaranteed unbiased estimation. It slightly reduces CTA count MAE for all configurations (approximately 0.25â€“2.80%); RF-A's count bias remains approximately -29.50%. It worsens UCI count MAE for five of six configurations. The original archived predictions and primary metrics remain authoritative. The secondary sensitivity must not be used to replace or select models based on holdout outcomes.

Sources: [10d_count_bias_robustness.R](../10d_count_bias_robustness.R), [overall bias](../outputs/10d_count_bias_robustness/overall_bias.csv), [smearing factors](../outputs/10d_count_bias_robustness/smearing_factors.csv), [correction comparison](../outputs/10d_count_bias_robustness/correction_comparison.csv), [calibration bins](../outputs/10d_count_bias_robustness/calibration_bins.csv), [interpretation](../outputs/10d_count_bias_robustness/interpretation.txt).

## 9. Limitations and defensible contribution

- **Scope:** Same-city, same-year recorded crime-count estimation on different spatial query workloads, not causal inference, future forecasting or external validation.
- **Spatial dependence:** Extensive measured footprint and incident overlap limits geographic generalization; center-block folds do not remove this dependence. The 36 non-overlapping CTA queries are a small descriptive sensitivity sample, not a geographically independent new study.
- **Measurement:** CTA entries are a mobility proxy rather than actual exposure or unique individuals; incident locations are approximate; reported crime and coordinate availability may be selective. Annual entry totals may reflect incomplete reporting or partial-year operation.
- **Geography/provenance:** EPSG:3435 remains inferred; the 2026 boundary and station geography may not exactly represent 2024. Near-complete municipal coverage does not prove complete reporting. Historical raw input snapshots and package environments are not all independently recoverable.
- **Statistical uncertainty:** Six UCI holdout blocks, repeated CTA stations and overlapping footprints restrict inference; cluster percentile intervals and learning-curve SDs are exploratory. Multiple comparisons are descriptive rather than confirmatory tests.
- **Model interpretation:** Separate tuning and transformed outcomes make comparisons predictive pipeline comparisons, not causal feature effects. Strong relative performance does not establish calibration. Geometry, land use, density, commercial activity, policing and other unmeasured factors can affect transfer performance; proposed explanations are hypotheses, not established mechanisms.

The project's contribution is the integration of a historical spatial query workload with contemporary heterogeneous Chicago data, coverage-aware query construction, mobility-aware comparisons across workload distributions, and systematic audits of ranking sensitivity, geographic dependence, training volume and calibration. The standard LM, GAM and RF methods are not novel algorithms. The strongest defensible conclusion is that mobility features have workload-dependent predictive utility in the observed setting, including a descriptive RF improvement in the small non-overlapping CTA subset, and that high center-block holdout accuracy should not be confused with independent geographic reliability.

## 10. Result hierarchy and reproduction

The canonical full-scale results are [9A](../outputs/09a_ml_framework_full/), [9B](../outputs/09b_statistical_evaluation_full/) and [9C](../outputs/09c_learning_curves_full/), supplemented by [10B](../outputs/10b_spatial_overlap_full/), [10C](../outputs/10c_coverage_aware_rankings/) and [10D](../outputs/10d_count_bias_robustness/). Historical POC outputs document research development and must be labeled separately. Step 10A's [validation record](validation/STEP_10A_VALIDATION.md) documents portable checksum and prediction-only regression checks, with 9C tested through initialization rather than full retraining. The primary archived results remain unchanged at the evidence snapshot. Reproducing report tables and verifying archived predictions should be the default review pathway; regenerating upstream data and fitting models is a separate, more expensive workflow. No additional training is necessary simply to generate the final report.

