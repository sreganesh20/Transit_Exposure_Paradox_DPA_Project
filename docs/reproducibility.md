# Reproducibility guide

**CSP 571 — The Transit Exposure Paradox: Evaluating Mobility-Aware Spatial Query Reliability in Chicago**

**Team:** Sre Ganesh Subramaniam Ramanathan(A20644895); Ananya Tippisetti(A20707957)

This guide distinguishes verification of the reported results from regeneration of the original experiments. The recommended review workflow uses committed data, predictions and summaries; it does not train models. The implementation and historical execution records are based on main after PR #12 (`9bc1eaf19182a1668394abe719e6fda3f29f3143`), with documentation and standalone figure organization added subsequently.

## 1. Setup

Clone the repository and run R from its root directory, not from `docs/` or `data/`.

```sh
git clone https://github.com/sreganesh20/Transit_Exposure_Paradox_DPA_Project.git
cd Transit_Exposure_Paradox_DPA_Project
```

In R or RStudio, confirm `getwd()` is the repository root and install missing packages once:

```r
packages <- c("data.table", "sf", "mgcv", "ranger", "tidyverse", "ggplot2", "gridExtra")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) install.packages(missing, repos = "https://cloud.r-project.org")
stopifnot(file.exists("09a_model_helpers.R"), file.exists("data/processed/08_full_workload_2024.csv"))
```

Only `data.table` is needed for the prediction-only 9B verification. The spatial steps require `sf` and its GEOS, GDAL, PROJ and units dependencies. CRAN binaries are preferable where available; source installations may require platform-specific system libraries. See the [sf installation instructions](https://r-spatial.github.io/sf/). For R Markdown rendering, install `rmarkdown` and `knitr` and ensure Pandoc is available (bundled with RStudio). PDF rendering may additionally require a TeX distribution depending on the report configuration.

## 2. Recorded execution environments

| Stage | R version in archived evidence | Other recorded settings |
|---|---|---|
| 9A | Not recorded in its run metadata | Seed 5712026, five folds, BAM, two GAM threads, four RF threads |
| 9B (archived independent verification) | 4.5.2, Windows UCRT | data.table 1.18.6.1; 5,000 bootstrap draws; seed 5712026 |
| 9C | 4.5.2, Windows UCRT | data.table 1.18.6.1; mgcv 1.9.5; ranger 0.18.0; BAM; four GAM threads; eight RF threads |
| 10B–10D | 4.6.1, Windows x64 | data.table 1.18.6.1; sf 1.1-3; mgcv 1.9-4 and ranger 0.18.0 present in session |

Sources: [9A metadata](../outputs/09a_ml_framework_full/run_metadata.csv), [9B metadata](../outputs/09b_statistical_evaluation_full/run_metadata.csv), [9C metadata](../outputs/09c_learning_curves_full/run_metadata.csv), session records for [10B](../outputs/10b_spatial_overlap_full/session_info.txt), [10C](../outputs/10c_coverage_aware_rankings/session_info.txt) and [10D](../outputs/10d_count_bias_robustness/session_info.txt).

The historical 9B metadata preserves the original local input directory and an absent script hash. These are provenance records, not required paths for reviewers. Package versions in the later session records do not establish the original 9A environment. No package lockfile or complete upstream environment snapshot is available; exact bitwise reproducibility across versions is not promised. Capture `sessionInfo()` and `sf::sf_extSoftVersion()` for new spatial runs. The 9C reference endpoint reuses 9A predictions rather than a new fit in the 9C environment.

## 3. Canonical inputs and outputs

The principal input is [`data/processed/08_full_workload_2024.csv`](../data/processed/08_full_workload_2024.csv): 200,426 rows, 36 columns, 136,637 eligible training queries, 35,054 eligible UCI holdout queries and 340 eligible CTA transfer queries.

| Directory | Contents |
|---|---|
| [09a_ml_framework_full](../outputs/09a_ml_framework_full/) | Predictions, OOF predictions, tuning, folds and primary metrics |
| [09b_statistical_evaluation_full](../outputs/09b_statistical_evaluation_full/) | Paired effects, stratification and exploratory cluster intervals |
| [09c_learning_curves_full](../outputs/09c_learning_curves_full/) | Learning curves and paired training-size comparisons |
| [10b_spatial_overlap_full](../outputs/10b_spatial_overlap_full/) | Footprint overlap, incident sharing and non-overlap sensitivity |
| [10c_coverage_aware_rankings](../outputs/10c_coverage_aware_rankings/) | Circular coverage, reconstructed counts and rankings |
| [10d_count_bias_robustness](../outputs/10d_count_bias_robustness/) | Count bias and exploratory smearing sensitivity |

Treat these directories and committed processed data as read-only reference artifacts. `outputs/09a_ml_framework/` and `outputs/09b_statistical_evaluation_validation_v3/` are historical pilot/validation results, not the final performance estimates. Root-level files in `outputs/` include earlier summaries and required intermediates (notably the UCI sample and spatial split). Standalone early-stage PNGs are collected in [`figs/`](../figs/); historical scripts still save some regenerated PNGs to `outputs/`. Figures within the final experiment directories remain with their original archives.

## 4. Recommended pathway: verify results without fitting models

No original raw downloads are required for this pathway. Read the final tables directly for the report, or verify the workload and prediction archive using the following R commands.

### 4.1 Integrity and workload checks

```r
library(data.table)
source("checksum_helpers.R")
input <- "data/processed/08_full_workload_2024.csv"
archive <- "outputs/09a_ml_framework_full"
meta <- fread(file.path(archive, "run_metadata.csv"))
validate_text_md5(input, meta$input_md5)
d <- fread(input)
stopifnot(nrow(d) == 200426L, ncol(d) == 36L, !anyDuplicated(d$query_id))
print(d[, .N, by = .(split, eligible_full_coverage)])
```

The original data MD5 is `20ec188798d096f2dcbe5c82ed69e3aa`. Git can normalize CRLF to LF; the independent audit identified `488ac0b9ca65d552609477f6331ddf79` for the LF representation. The helper accepts exact bytes or an LF/CRLF equivalent that hashes to the historical value; it does not accept changed numeric content. MD5 here is an accidental-modification check, not a security guarantee. The historical manifest hash can similarly be checked against the 9C metadata using the helper:

```r
lc_meta <- fread("outputs/09c_learning_curves_full/run_metadata.csv")
validate_text_md5(file.path(archive, "export_manifest.csv"), lc_meta$source_manifest_md5)
```

See [Step 10A validation](validation/STEP_10A_VALIDATION.md) for the executed regression tests and limitations. The helper's fallback reads the text file into memory. It is not intended for binary files. Keep exact historical hashes and do not rewrite metadata to bypass checks.

### 4.2 Recompute statistical evaluation (9B)

From a fresh R session at repository root:

```r
verify_dir <- tempfile("transit-9b-")
Sys.setenv(
  ML_INPUT_FILE = "data/processed/08_full_workload_2024.csv",
  EVAL_9A_DIR = "outputs/09a_ml_framework_full",
  EVAL_9B_DIR = verify_dir,
  EVAL_BOOT_REPS = "5000"
)
source("09b_statistical_evaluation.R")
```

The script validates the archive's manifest dimensions, query identities, targets and predictions, reconstructs performance and paired comparisons, and reruns the cluster bootstrap. It does not fit models. It writes to a fresh temporary directory rather than the final archive. Compare the regenerated numeric tables to the committed ones in that same session:

```r
library(data.table)
reference_dir <- "outputs/09b_statistical_evaluation_full"
keys <- list(
  primary_metrics = c("workload", "model"),
  stratified_metrics = c("workload", "group", "model"),
  paired_comparisons = c("workload", "group", "family"),
  cluster_intervals = c("workload", "family", "scheme")
)
for (nm in names(keys)) {
  a <- fread(file.path(reference_dir, paste0(nm, ".csv")))
  b <- fread(file.path(verify_dir, paste0(nm, ".csv")))
  stopifnot(setequal(names(a), names(b)))
  setcolorder(b, names(a))
  setorderv(a, keys[[nm]])
  setorderv(b, keys[[nm]])
  result <- all.equal(as.data.frame(a), as.data.frame(b), tolerance = 1e-10,
                      check.attributes = FALSE)
  print(list(table = nm, comparison = result))
  stopifnot(isTRUE(result))
}
```

Step 10A records all four comparisons passing at this tolerance in its tested environment. The above commands are a review recipe, not a new execution record. A different software environment may produce bootstrap endpoint differences; investigate them and report them rather than silently relaxing the checks. Metadata timestamps, paths, script hashes and figure bytes need not be identical. Use a persistent, new output directory instead of `tempfile()` if regenerated files need to be retained after the session ends.

## 5. Optional: regenerate post-estimation analyses

These steps do not train models. Run each in a separate fresh R session. The following examples use fresh temporary directories; they do not overwrite archives.

| Analysis | R commands |
|---|---|
| Circle coverage and station rankings | `Sys.setenv(RANK_OUTPUT_DIR = tempfile("rank-")); source("10c_coverage_aware_rankings.R")` |
| Count bias and smearing sensitivity | `Sys.setenv(BIAS_OUTPUT_DIR = tempfile("bias-")); source("10d_count_bias_robustness.R")` |
| Full spatial overlap and incident sharing | `Sys.setenv(OVERLAP_OUTPUT_DIR = tempfile("overlap-")); source("10b_spatial_overlap_analysis.R")` |

10C reconstructs all 426 circles and validates original total and category counts. 10D uses archived final and out-of-fold predictions and recomputes primary metrics before its sensitivity analysis. 10B also requires the original UCI rectangular file (`data/raw/uci/Datasets/Range-Queries-Aggregates.csv` by default; override `OVERLAP_UCI_FILE` if the verified file is elsewhere). It is a more computationally demanding spatial operation, not required simply to read or reproduce report tables. The default 10B and 10D inputs reference the original 9A archive; changing a 9A rerun directory alone does not redirect them. See the [validation reports](validation/) and the corresponding output manifests for execution evidence. These analyses preserve the original predictions.

## 6. Optional: reconstruct data and refit models

Only use this pathway when investigating the upstream pipeline or regenerating models. Work in a **separate disposable clone** because early-stage scripts write to existing processed data and output paths. The original raw source snapshots may be unavailable, and later portal exports may differ. See [data provenance](data_provenance.md) for attribution, source links and acquisition details.

### 6.1 Raw input preparation

| File | Acquisition |
|---|---|
| `data/raw/uci_query_workloads.zip` | Step 01 downloads the official UCI ZIP if missing, then extracts to `data/raw/uci/`. |
| `data/raw/cta_ridership.csv` | Official CTA daily rail station entries CSV. |
| `data/raw/cta_stops.csv` | Official CTA stop and station geography CSV. |
| `data/raw/chicago_crimes_2024.csv` | Full 2024 Chicago crime CSV export, not a portal preview. |
| `data/Boundaries_-_City_20261121.geojson` | Committed municipal boundary snapshot; retain it for comparable coverage classifications. |

Do not claim a newly downloaded CSV is the original snapshot without verification. Keep raw files outside Git under `data/raw/`.

### 6.2 Upstream execution order

Run from repository root, ideally one fresh R session per script (or `Rscript --vanilla <script>` from a shell with Rscript available). The two Step 6 scripts are distinct.

| Order | Script | Purpose |
|---|---|---|
| 1 | `01_inspect_uci.R` | UCI download, extraction and inspection |
| 2 | `02_cta_merge.R` | Annual station entries and geography |
| 3 | `03_crime_spatial_join.R` | Crime cleaning and circular aggregation |
| 4 | `04_rank_stability.R` | Original exploratory station rankings |
| 5 | `04b_augment_uci_queries.R` | Pilot UCI rectangles and CTA square workloads |
| 6 | `05_benchmark_transfer.R` | Pilot spatial split and LM benchmark |
| 7 | `05b_transfer_diagnostics.R` | Exploratory transfer diagnostics |
| 8 | `06_workload_validation.R` | Pilot workload comparisons |
| 9 | `data/06_geographic_validation.R` | Geographic coverage for CTA squares |
| 10 | `07a_integrate_geographic_coverage.R` | Coverage-aware pilot, preserving split |
| 11 | `08a_full_workload_augmentation.R` | Full-scale spatial augmentation |

Step 8A defaults to a benchmark, not full processing. To regenerate all 200,426 queries, use:

```r
Sys.setenv(DPA08_MODE = "full", DPA08_BATCH_SIZE = "1000")
source("08a_full_workload_augmentation.R")
```

This writes the full workload to its canonical path in the disposable clone. Checkpoints live under `data/raw/08a_checkpoints/`. Reuse only compatible checkpoints; if a signature differs, use a fresh checkpoint location by moving the old directory aside, not bypassing the assertion. Compare the regenerated workload's schema, query IDs, split counts and coverage to the original evidence before training. The inferred EPSG:3435 assumption remains a limitation; do not alter the projection silently.

### 6.3 Full-scale 9A (expensive: model training and tuning)

The default 9A dataset is the pilot; explicitly configure the full-scale file. Use a fresh output directory because 9A may overwrite existing files. The following reproduces the recorded configuration, not a guarantee of identical results on different versions.

```r
run9a <- "outputs/09a_ml_framework_rerun"
stopifnot(!dir.exists(run9a))
Sys.setenv(ML_INPUT_FILE = "data/processed/08_full_workload_2024.csv",
           ML_OUTPUT_DIR = run9a,
           GAM_ENGINE = "bam", GAM_BAM_THRESHOLD = "10000",
           GAM_NUM_THREADS = "2", RF_NUM_THREADS = "4")
source("09a_model_training.R")
```

The seed, fold count, tuning grids and predictors are defined in `09a_model_helpers.R`. Do not execute the helper as a training script. In a separate fresh R session, 9B can evaluate this rerun by setting `EVAL_9A_DIR` to `outputs/09a_ml_framework_rerun` and `EVAL_9B_DIR` to a new directory. Its data checksum must match the rerun metadata.

### 6.4 Full-scale 9C (expensive: repeated model fitting)

To regenerate the training-size experiment from the **original** full-scale 9A archive:

```r
run9c <- "outputs/09c_learning_curves_rerun"
stopifnot(!dir.exists(run9c))
Sys.setenv(ML_INPUT_FILE = "data/processed/08_full_workload_2024.csv",
           LC_9A_DIR = "outputs/09a_ml_framework_full",
           LC_OUTPUT_DIR = run9c,
           LC_SIZES = "565,1000,5000,20000,50000,100000",
           LC_REPS = "3", LC_REUSE_FULL = "TRUE",
           GAM_ENGINE = "bam", GAM_NUM_THREADS = "4", RF_NUM_THREADS = "8")
source("09c_learning_curves.R")
```

This fits 108 subsample configurations and reuses six full-size references. The final endpoint is not a new fit. For a new 9A experiment, set `LC_9A_DIR` to its compatible output directory and explicitly document the change. Reduce thread counts if necessary for available hardware; record any deviation from the original settings. Checkpoints are configuration- and environment-specific. Step 10A changed checksum handling and source bytes; old checkpoints must not be forced to match. The historical learning-curve metadata is preserved unchanged. Only initialization was tested following the portability fix; the complete 9C pipeline was not rerun then.

## 7. Verification and known limits

- [Step 10A](validation/STEP_10A_VALIDATION.md): portable text checksums and 9B regression verification.
- [Step 10B](validation/STEP_10B_VALIDATION.md): geometry and footprint/incident overlap validation.
- [Step 10C](validation/STEP_10C_VALIDATION.md): exact reconstruction of original circular counts and ranking sensitivity.
- [Step 10D](validation/STEP_10D_VALIDATION.md): archived metric reconciliation and count-scale diagnostics.

The original results are conditional on the 2024 observation snapshot, inferred source projection, chosen predictor set and measured geographic overlap. Query-center separation does not establish independent geographic footprints. See [scientific methodology](scientific_methodology.md) for interpretation and scope. The final clean-checkout test and report rendering are separate submission checks; the instructions above were prepared from committed script configurations and historical validation evidence, not a newly executed full reproduction.
