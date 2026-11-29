# Step 10B — Spatial Overlap and Incident-Sharing Validation

## 1. Status

- Validation date: November 28, 2026
- Implementation: 10b_spatial_overlap_analysis.R
- Branch: feat/spatial-overlap-analysis
- Output directory: outputs/10b_spatial_overlap_full/
- Computational validation: PASSED
- Numerical reproducibility: PASSED
- Visualization review: PASSED
- Final output integrity: PASSED
- Model retraining: None

## 2. Objective

Step 10B investigates whether spatial block separation
in the existing machine-learning framework guarantees
geographic independence between training and evaluation
query footprints.

It also evaluates whether mobility augmentation remains
beneficial for CTA queries that do not geographically
overlap the training footprint.

This is a post-training diagnostic analysis using
existing Step 9A model predictions. It does not replace
the original models or evaluation results.

## 3. Input Data

The analysis uses:

- Original UCI Range-Queries-Aggregates.csv
- Full augmented 2024 workload
- Cleaned Chicago 2024 crime incidents
- Station-level crime and ridership data
- Archived Step 9A spatial fold assignments
- Archived Step 9A final predictions
- Archived Step 9A final metrics

The full augmented workload contains 200,426 queries.

Eligible analysis populations:

| Population | Queries |
|---|---:|
| UCI training | 136,637 |
| UCI spatial holdout | 35,054 |
| CTA transfer | 340 |
| Total evaluation queries | 35,394 |

Only eligible fully covered queries are included in
the evaluation.

Input paths, file sizes and MD5 checksums are recorded
in input_manifest.csv.

The original UCI dataset was recovered from the
official UCI Machine Learning Repository.

Its historical aggregates were matched against the
processed workload using source_row_number.

The recovered raw CSV MD5 checksum is:

6a2ddc9527389078d230b76705312037

An original historical raw-file checksum was not
available for direct byte-level comparison.

## 4. Geometry Reconstruction

UCI query rectangles were reconstructed using their
original coordinates and query ranges.

The source coordinate reference system is EPSG:3435.
Spatial calculations use EPSG:26916.

CTA query rectangles were reconstructed using station
coordinates and the original 250 m, 500 m and 750 m
query half-widths.

Validation confirmed:

- 200,000 valid UCI query geometries.
- 426 valid CTA query geometries.
- Agreement with archived query areas and centers.
- Agreement with archived UCI query dimensions.
- Exact reconstruction of UCI spatial block assignments.

The union of the 136,637 eligible UCI training
rectangles covers approximately 243.8382 square km.

## 5. Geographic Overlap Method

For each eligible evaluation query, geographic overlap
is calculated as:

100 * intersection area / query area

The intersection is calculated against the union of
eligible training query polygons.

Overlap categories:

- No overlap: zero intersecting area.
- Partial overlap: greater than zero and below 99.99%.
- Near-complete overlap: at least 99.99%.

The near-complete threshold is a descriptive
classification threshold, not a statistical test.

### 5.1 Evaluation Workload Results

| Workload | No overlap | Partial | Near-complete |
|---|---:|---:|---:|
| UCI holdout | 0 | 135 | 34,919 |
| CTA transfer | 36 | 45 | 259 |

Mean geographic overlap:

- UCI holdout: 99.9975%.
- CTA transfer: 85.0372%.

Approximately 99.61% of eligible UCI holdout queries
have near-complete geographic overlap.

Approximately 89.41% of eligible CTA transfer queries
have positive geographic overlap.

The 36 non-overlapping CTA queries represent 18
distinct stations.

### 5.2 CTA Query Size Sensitivity

| Half-width | Eligible | No overlap | Partial | Near-complete |
|---|---:|---:|---:|---:|
| 250 m | 119 | 18 | 10 | 91 |
| 500 m | 113 | 10 | 17 | 86 |
| 750 m | 108 | 8 | 18 | 82 |

The eligible station populations differ across query
sizes. These comparisons should not be interpreted
as controlled effects of changing query size.

## 6. Shared Crime Incident Analysis

The analysis identifies whether individual crime
incidents fall inside the union of eligible training
query polygons.

Of 256,583 unique cleaned crime incidents:

- 140,156 fall inside the training footprint.
- 116,427 fall outside the training footprint.
- Approximately 54.62% fall inside the footprint.

For each evaluation query, the analysis reconstructs:

- Total crime incidents.
- Incidents shared with the training footprint.
- Incidents outside the training footprint.
- Percentage of shared incidents.

Reconstructed crime counts exactly match the archived
crime counts for all 35,394 eligible evaluation queries.

### 6.1 Incident-Sharing Results

| Metric | UCI holdout | CTA transfer |
|---|---:|---:|
| Eligible queries | 35,054 | 340 |
| Zero-crime queries | 58 | 0 |
| Positive-crime queries | 34,996 | 340 |
| Mean shared incident percentage | 99.9969% | 84.2897% |
| Pooled shared incident percentage | 99.9915% | 89.5522% |
| Queries with unseen incidents | 127 | 78 |

All 36 geographically non-overlapping CTA queries
contain zero incidents shared with the training
footprint.

Shared incident percentages are undefined for
zero-crime queries.

Pooled incident percentages are based on incident
memberships across queries. The same incident may
appear in multiple overlapping query rectangles.

## 7. Spatial Cross-Validation Overlap

The original Step 9A five-fold spatial assignments
were reused without modification.

For each fold, the union of the fitting-query polygons
was compared with the validation-query polygons.

The fitting and validation spatial block assignments
were verified to be disjoint.

| Fold | Validation queries | Blocks | Mean overlap |
|---|---:|---:|---:|
| 1 | 27,426 | 1 | 100.0000% |
| 2 | 27,295 | 6 | 99.9992% |
| 3 | 27,288 | 8 | 99.8961% |
| 4 | 27,288 | 9 | 99.9565% |
| 5 | 27,340 | 5 | 99.9872% |

Across all 136,637 validation queries:

- Near-complete overlap: 134,940.
- Partial overlap: 1,697.
- No overlap: 0.

Approximately 98.76% of validation queries have
near-complete overlap with their corresponding
fold-specific training footprints.

This establishes that separating query centers into
spatial blocks does not guarantee geographically
independent query footprints.

Incident sharing within individual cross-validation
folds was not directly quantified.

## 8. Model Performance by Geographic Overlap

Archived Step 9A predictions were reused for all six
baseline and augmented models:

- LM-B and LM-A
- GAM-B and GAM-A
- RF-B and RF-A

The analysis validates 212,364 eligible model
predictions across 35,394 evaluation queries.

Every eligible query has exactly six model predictions.

Archived overall MAE and RMSE metrics were reconciled
against independently recalculated metrics.

Performance metrics include:

- Log MAE.
- Log RMSE.
- Count MAE.
- Count RMSE.
- Mean signed count error.

Paired comparisons use baseline minus augmented
absolute prediction error.

Positive improvement indicates lower error for the
mobility-augmented model.

### 8.1 CTA Mobility Improvement

Percentage reduction in log MAE:

| Overlap category | LM | GAM | RF |
|---|---:|---:|---:|
| Near-complete | 7.77% | 13.28% | 31.57% |
| Partial | 5.66% | 5.74% | 34.03% |
| No overlap | 7.22% | -0.82% | 14.68% |

RF mobility augmentation retains a positive
descriptive improvement in the geographically
non-overlapping CTA subset.

However, the improvement is smaller than in the
overlapping CTA subsets.

GAM does not show a positive query-weighted
improvement in the non-overlapping subset.

### 8.2 UCI Holdout Mobility Improvement

Percentage reduction in log MAE:

| Overlap category | LM | GAM | RF |
|---|---:|---:|---:|
| Near-complete | -7.90% | -6.44% | -1.97% |
| Partial | -4.87% | -0.54% | -68.39% |

Mobility augmentation does not improve UCI holdout
log MAE within either observed overlap category.

The partial-overlap UCI subset contains only 135
queries and should be interpreted cautiously.

## 9. Station-Level Sensitivity

The 36 geographically non-overlapping CTA queries
represent 18 distinct stations.

To reduce unequal weighting caused by different
numbers of eligible queries per station, errors were
first averaged within each station and then averaged
equally across stations.

| Model | Query-weighted improvement | Equal-station improvement |
|---|---:|---:|
| LM | 7.22% | 6.24% |
| GAM | -0.82% | 0.53% |
| RF | 14.68% | 17.07% |

Station-level results:

| Model | Improved | Worsened | Unchanged |
|---|---:|---:|---:|
| LM | 12 | 6 | 0 |
| GAM | 12 | 4 | 2 |
| RF | 14 | 4 | 0 |

RF improvement is not universal across stations.

The station-weighted sensitivity analysis supports
the descriptive persistence of RF mobility gains
outside the training footprint.

These results do not establish statistical
significance or causal effects.

## 10. Executed Validation Tests

### 10.1 Syntax and Runtime

- Complete R script syntax validation: PASSED.
- Full standalone script execution: PASSED.
- Original execution runtime: approximately 5.27 minutes.
- All seven implementation sections completed.
- No model retraining was performed.

### 10.2 Numerical Reproducibility

Exported results were compared against the earlier
exploratory Console calculations.

Numerical comparison tolerance: 1e-10.

| Output | Rows | Status |
|---|---:|---|
| overlap_results | 35,394 | PASS |
| cv_overlap_results | 136,637 | PASS |
| overlap_metrics | 30 | PASS |
| paired_overlap | 106,182 | PASS |
| overlap_improvement | 15 | PASS |
| station_gains | 54 | PASS |
| station_summary | 3 | PASS |

The first comparison identified a missing-value
representation mismatch for 340 CTA spatial blocks.

The exported CSV represented these values as empty
strings, while the Console reference used NA.

This difference was confirmed explicitly.

Only missing CTA spatial-block values were normalized
in temporary comparison objects.

All seven numerical comparisons subsequently passed.

No original reference objects or numerical output
files were modified.

### 10.3 Output Integrity

- Total generated files: 27.
- Output manifest entries: 26.
- Initial MD5 checksum validation: PASSED.
- Initial file size validation: PASSED.
- Initial total output size: approximately 26.81 MB.

The manifest intentionally excludes its own checksum.

### 10.4 Visualization Review

All four generated plots were visually inspected:

1. geographic_overlap_distribution.png
2. cv_geographic_overlap.png
3. cta_mobility_improvement_by_overlap.png
4. rf_nonoverlap_station_gains.png

The original geographic overlap distribution plot
had a legend overlapping the UCI bar.

The legend was repositioned above the bars in the
source script.

Only the affected PNG was regenerated using the
archived overlap category CSV.

The corrected script passed syntax validation and
the regenerated visualization passed visual review.

All four plots are approved.

### 10.5 Final Provenance Validation

The original execution timestamp and script checksum
were preserved.

The revised script checksum and visualization revision
timestamp were recorded separately in run_metadata.csv.

Before updating the manifest, checksums confirmed that
all archived files other than the revised PNG remained
unchanged.

The output manifest was refreshed after updating the
PNG and revision metadata.

Final checksum validation: PASSED.

The revised script was not subjected to another full
analysis execution because the change was limited
to legend placement.

## 11. Reproducibility Instructions

Required R packages:

- data.table
- sf

The analysis uses base R graphics.

Run from the repository root after obtaining all
required input files.

Default input paths:

- data/raw/uci/Datasets/Range-Queries-Aggregates.csv
- data/processed/08_full_workload_2024.csv
- data/processed/chicago_crimes_2024_clean.csv
- data/processed/station_crime_ridership_2024.csv
- outputs/09a_ml_framework_full/spatial_folds.csv
- outputs/09a_ml_framework_full/final_predictions.csv
- outputs/09a_ml_framework_full/final_metrics.csv

The original raw UCI dataset can be recovered from:

https://archive.ics.uci.edu/static/public/493/query%2Banalytics%2Bworkloads%2Bdataset.zip

Extract the original CSV to the expected raw data
directory if it is not already available.

To reproduce the analysis without overwriting the
archived results, use a new output directory:

    Sys.setenv(
      OVERLAP_OUTPUT_DIR =
        "outputs/10b_spatial_overlap_reproduction"
    )

    source("10b_spatial_overlap_analysis.R")

    Sys.unsetenv("OVERLAP_OUTPUT_DIR")

The destination directory must be empty or nonexistent.

Optional input overrides:

- OVERLAP_UCI_FILE
- OVERLAP_WORKLOAD_FILE

Expected runtime: approximately 5–8 minutes on the
validation laptop, depending on system performance.

No model fitting or hyperparameter tuning is required.

Package versions, spatial library versions, input
checksums and execution metadata are archived.

Exact PNG checksums may vary across operating systems
and graphics environments. Numerical reproduction
should be evaluated separately from byte-level file
integrity.

A fresh run will have its own execution metadata and
will not reproduce the historical visualization
revision fields.

## 12. Methodological Limitations

1. Spatial block separation is based on query centers
   and does not guarantee disjoint query polygons.

2. Substantial training-validation geographic overlap
   limits claims of spatial independence.

3. Shared crime incidents create dependence between
   query-level observations and aggregated targets.

4. Geographic overlap does not by itself establish
   direct target leakage.

5. Zero geographic overlap does not necessarily
   exclude boundary contact. In this dataset, the 36
   non-overlapping CTA queries also have zero shared
   crime incidents.

6. The non-overlapping CTA subset is small and contains
   only 18 distinct stations.

7. Station-level observations and query sizes are not
   necessarily statistically independent.

8. Overlap categories may differ in geography, query
   size, crime distribution and feature support.

9. The sensitivity analysis uses fixed, previously
   fitted models and does not quantify model-fitting
   uncertainty.

10. Mobility improvement comparisons are descriptive,
    exploratory and non-causal.

11. Cross-validation incident sharing was not directly
    calculated.

12. The analysis concerns within-Chicago workload
    transfer using same-year data. It does not establish
    external geographic generalization or future
    forecasting performance.

## 13. Implications for the Final Report

The original spatial holdout and cross-validation
results should not be presented as evaluations on
fully independent geographic regions.

The principal transfer finding should be qualified
as within-city transfer between different query
workloads.

The non-overlapping CTA sensitivity analysis provides
additional evidence that RF mobility augmentation
retains descriptive predictive value beyond the
observed training footprint.

The 14.68% query-weighted and 17.07% equal-station
RF improvements should be reported alongside the
small sample size, station-level heterogeneity and
absence of causal or statistical significance claims.

## 14. Final Technical Status

Step 10B computational implementation and local
validation are complete.

All seven numerical reproducibility checks passed.

All four visualizations passed visual review after
one presentation-only correction.

All 27 output files were generated, and the final
manifest checksums were verified.

No archived Step 9A model results were modified.

No models were retrained.

Git commit, push, pull request review and merge
remain pending at the time of writing.