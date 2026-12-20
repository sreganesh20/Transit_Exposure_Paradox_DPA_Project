# The Transit Exposure Paradox

### Evaluating Mobility-Aware Spatial Query Reliability in Chicago

Illinois Institute of Technology · CSP 571 — Data Preparation and Analysis · November–December 2026

**Team:** Sre Ganesh Subramaniam Ramanathan (Project Lead) and Ananya Tippisetti (Research Collaborator).

**Focus:** Geospatial data engineering, statistical learning, workload transfer and model reliability.

## Explore the project

| Deliverable | Link |
|---|---|
| Research report | [PDF](Submission%20Docs/CSP571_FinalProjectReport_Sre_Ganesh_Ananaya_tippisetti.pdf) |
| Presentation | [PowerPoint](Submission%20Docs/CSP571_FinalProjectPresentation_Sre_Ganesh_Ananaya_tippisetti.pptx) |
| Recorded presentation | [MP4](Submission%20Docs/CSP571_FinalProjectRecording_Sre_Ganesh_Ananaya_tippisetti.mp4) |
| Reproducible analysis | [R Markdown](Transit_Exposure_Paradox.Rmd) · [Rendered HTML (download and open locally)](Transit_Exposure_Paradox.html) |

**At a glance:** 200,426 spatial queries · 36 fields · 29.90% lower random forest log MAE on CTA-centered queries after mobility augmentation.

## Team contributions

- **Ganesh — Project Lead:** Research direction and coordination, full-scale spatial workload augmentation, learning-curve experiments, repository documentation and final delivery.
- **Ananya — Research Collaborator:** Model training, statistical evaluation and technical validation.

The findings below are collective research outcomes.

## Overview

Does adding transit mobility information improve spatial crime-count estimation, and does its value depend on the type of query being evaluated? This project integrates a historical UCI spatial query workload with 2024 Chicago crime observations, CTA station entries and municipal geography. It compares geometry-only predictors with mobility-augmented predictors and investigates how query distribution, geographic coverage, spatial overlap and training size influence predictive reliability.

The **Transit Exposure Paradox** is our project-specific description of the observed workload-dependent pattern: mobility augmentation worsens aggregate log-scale prediction error for ordinary UCI holdout queries but improves it for transit-centered queries. A complementary descriptive analysis examines how normalizing nearby recorded crime counts by station entries changes station rankings. These are not causal effects, future crime forecasts or measurements of passenger safety.

## Main findings

| Model family | UCI baseline | UCI augmented | CTA baseline | CTA augmented |
|---|---:|---:|---:|---:|
| Linear regression | 0.169005 | 0.182344 | 0.753107 | 0.696782 |
| Generalized additive model | 0.149559 | 0.159151 | 1.083485 | 0.998946 |
| Random forest | **0.118644** | 0.121093 | 0.716316 | **0.502120** |

Primary metric: mean absolute error of `log1p(crimes_2024)`; lower is better. The ordinary UCI holdout has 35,054 eligible queries; the CTA transfer workload has 340. Source: [final model metrics](outputs/09a_ml_framework_full/final_metrics.csv).

- **Mobility information has workload-dependent predictive value.** Random forest log MAE decreases by 29.90% on CTA transfer, but increases by 2.06% on the UCI holdout. LM and GAM show the same direction of aggregate workload contrast. Equal-block-weighted GAM results on UCI differ in direction from query-weighted results.
- **Center-based spatial splits are not footprint-disjoint.** UCI holdout polygons have mean area overlap of 99.9975% with the training polygon union; 99.9915% of pooled incident memberships are shared. These are unseen query definitions within largely observed geography, not independent-neighborhood validation.
- **Mobility benefit persists in a geographically disjoint subset.** For 36 CTA queries across 18 stations with no positive-area training overlap, RF augmentation reduces log MAE by 14.68% (17.07% with equal-station weighting). This is a small same-city sensitivity subset, not external validation.
- **Ranking changes persist after coverage control.** At 500 m, 116 station circles meet the near-complete coverage criterion; 71 stations move at least 20 positions between raw and activity-adjusted ranks (Spearman correlation 0.5495).
- **More training data do not universally improve transfer.** RF mobility benefit remains positive at each evaluated training size; CTA GAM performance does not improve monotonically. All six primary models underpredict CTA counts on average, including RF-A (approximately 30% aggregate count underprediction).

![Mobility augmentation comparison](outputs/09b_statistical_evaluation_full/mobility_improvement.png)

*Final full-scale log-error comparisons. See the accompanying [paired comparisons](outputs/09b_statistical_evaluation_full/paired_comparisons.csv) and [cluster intervals](outputs/09b_statistical_evaluation_full/cluster_intervals.csv). Intervals are exploratory and conditional on fitted models.*

## Data and methods

The source UCI dataset contains 260,000 synthetic spatial queries across three workloads. We retain its 200,000 rectangular queries and recompute their outcomes and features using the 2024 data. We also construct 426 CTA-centered squares from 142 active stations at three half-widths (250, 500 and 750 m). Separate circular buffers support station ranking analysis. The full integrated workload contains 200,426 rows and 36 columns.

| Evaluation partition | Total queries | Coverage-eligible queries |
|---|---:|---:|
| UCI training | 164,942 | 136,637 |
| UCI center-block holdout | 35,058 | 35,054 |
| CTA transfer | 426 | 340 |

The baseline models use log area and centered latitude/longitude. The augmented models add log1p station count and log1p summed annual entries at stations within the query. All six models estimate log1p of recorded crime counts. Five-fold center-block cross-validation is used for tuning on training queries. The held-out and transit-centered workloads are evaluated separately, with paired error comparisons and exploratory geographic-block and station-cluster bootstrap sensitivity. Model hyperparameters are selected separately by configuration. Learning curves use nested training samples and fixed selected hyperparameters.

See [scientific methodology](docs/scientific_methodology.md) for precise definitions, validation design and limitations.

## Reproduce the research

**Recommended:** inspect the archived results or rerun the prediction-only evaluation. No additional model training or original raw downloads are needed for this pathway.

```sh
git clone https://github.com/sreganesh20/Transit_Exposure_Paradox_DPA_Project.git
cd Transit_Exposure_Paradox_DPA_Project
```

From R/RStudio at the repository root:

```r
if (!requireNamespace("data.table", quietly = TRUE)) install.packages("data.table")
Sys.setenv(ML_INPUT_FILE = "data/processed/08_full_workload_2024.csv",
           EVAL_9A_DIR = "outputs/09a_ml_framework_full",
           EVAL_9B_DIR = tempfile("transit-9b-"),
           EVAL_BOOT_REPS = "5000")
source("09b_statistical_evaluation.R")
```

The script verifies archived predictions and regenerates metrics and statistical summaries in a fresh directory. For the full instructions, package requirements, checksum handling, comparison checks and optional upstream reconstruction, see **[Reproducibility guide](docs/reproducibility.md)**. Do not overwrite canonical outputs or rerun full training just to review the report.

## Repository guide

```text
.
├── 01_inspect_uci.R ... 10d_count_bias_robustness.R
├── 09a_model_helpers.R / checksum_helpers.R
├── data/
│   ├── processed/                     # Committed integrated datasets
│   ├── 06_geographic_validation.R    # Coverage script (run from root)
│   └── Boundaries_-_City_20261121.geojson
├── docs/                             # Provenance, methodology, reproduction
│   └── validation/                   # Technical validation records
├── figs/                             # Standalone exploratory figures
└── outputs/                          # Intermediate and final result archives
```

Original raw data are excluded from Git. Historical scripts and intermediate CSV paths are preserved for reproducibility. Earlier scripts may regenerate standalone figures in their historical output locations.

### Final results and technical evidence

| Stage | Key results |
|---|---|
| 9A — Models | [Final metrics](outputs/09a_ml_framework_full/final_metrics.csv), [tuning settings](outputs/09a_ml_framework_full/selected_hyperparameters.csv), [complete archive](outputs/09a_ml_framework_full/) |
| 9B — Statistical evaluation | [Paired comparisons](outputs/09b_statistical_evaluation_full/paired_comparisons.csv), [cluster intervals](outputs/09b_statistical_evaluation_full/cluster_intervals.csv) |
| 9C — Learning curves | [Summary](outputs/09c_learning_curves_full/learning_curve_summary.csv), [CTA learning curve](outputs/09c_learning_curves_full/learning_curve_CTA_transfer.png) |
| 10A — Reproducibility | [Validation record](docs/validation/STEP_10A_VALIDATION.md) |
| 10B — Spatial overlap | [Area overlap](outputs/10b_spatial_overlap_full/overlap_summary.csv), [incident sharing](outputs/10b_spatial_overlap_full/incident_summary.csv), [station sensitivity](outputs/10b_spatial_overlap_full/station_summary.csv) |
| 10C — Coverage-aware rankings | [Coverage](outputs/10c_coverage_aware_rankings/coverage_summary.csv), [within-radius metrics](outputs/10c_coverage_aware_rankings/within_radius_metrics.csv) |
| 10D — Bias and robustness | [Count bias](outputs/10d_count_bias_robustness/overall_bias.csv), [smearing comparison](outputs/10d_count_bias_robustness/correction_comparison.csv) |

The POC outputs in `outputs/09a_ml_framework/` and `outputs/09b_statistical_evaluation_validation_v3/` are retained for research history and are not the primary reported results. The root-level outputs from earlier steps document development and include inputs required by later stages. See [validation records](docs/validation/) for actual test evidence.

## Limitations

The source UCI projection (EPSG:3435) is inferred rather than authoritatively confirmed. Crime records are approximate reported locations and the municipal boundary is a 2026 snapshot used as a geographic coverage proxy for 2024 data. CTA entries are not unique passengers, neighborhood footfall or person-time at risk. Large footprint overlap and shared crime incidents limit geographic independence; the UCI holdout contains only six center blocks. Both workloads concern Chicago in 2024 and some pilot evaluation observations were inspected during development. Cluster bootstrap intervals are exploratory and do not account for all dependence or fitting uncertainty. The log-to-count retransformation is not guaranteed to recover arithmetic mean counts; the smearing correction is a secondary sensitivity analysis, not a replacement for the primary predictions.

## Data sources and attribution

- Anagnostopoulos, C. (2018). *Query Analytics Workloads Dataset*. UCI Machine Learning Repository. [DOI: 10.24432/C50W4C](https://doi.org/10.24432/C50W4C). CC BY 4.0. The original rectangular queries are adapted with newly aggregated 2024 outcomes and mobility features.
- City of Chicago / Chicago Police Department: [Crimes — 2001 to Present](https://data.cityofchicago.org/d/ijzp-q8t2), filtered to 2024.
- Chicago Transit Authority: [Daily rail station entries](https://data.cityofchicago.org/d/5neh-572f) and [rail station geography](https://data.cityofchicago.org/d/8pix-ypme).
- City of Chicago: [Municipal boundaries](https://data.cityofchicago.org/d/qqq8-j68g).

See [data provenance](docs/data_provenance.md) for detailed source attribution, processing, acquisition instructions and unresolved snapshot limitations.
