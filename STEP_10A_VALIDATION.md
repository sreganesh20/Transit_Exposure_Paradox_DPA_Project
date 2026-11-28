# Step 10A — Checksum Portability and Reproducibility

## 1. Objective

Improve cross-platform reproducibility without retraining models, modifying datasets, or changing archived experimental results.

## 2. Problem Identified

Git line-ending conversion between Windows (CRLF) and Unix-based systems (LF) can produce different MD5 checksums for otherwise equivalent text files.

Strict byte-level checksum comparisons can therefore prevent valid datasets from being accepted by Steps 9B and 9C.

## 3. Implementation

### checksum_helpers.R

Introduced a shared `validate_text_md5()` function that:

- Accepts exact MD5 matches.
- Checks LF and CRLF equivalents when exact matching fails.
- Rejects content modifications that do not match the expected checksum.
- Rejects unexpected carriage returns and null bytes during fallback validation.

### 09b_statistical_evaluation.R

- Integrated the shared checksum validator.
- Configured the full-scale dataset and archived full-scale 9A results as defaults.
- Configured a separate rerun output directory to protect archived results.

### 09c_learning_curves.R

- Integrated the shared checksum validator.
- Preserved the existing model-fitting and learning-curve methodology.

## 4. Validation Results

| Test | Status |
|---|---|
| Exact dataset checksum | PASS |
| LF-to-CRLF compatibility | PASS |
| CRLF-to-LF compatibility | PASS |
| Modified data rejection | PASS |
| Full-scale dataset portability | PASS |
| Full-scale 9B execution | PASS |
| Primary metrics comparison | PASS |
| Stratified metrics comparison | PASS |
| Paired comparisons | PASS |
| Cluster bootstrap intervals comparison | PASS |
| 9C initialization | PASS |

All four numerical regression comparisons returned TRUE using a tolerance of 1e-10.

The 9B regression evaluation used 5,000 bootstrap repetitions and existing full-scale predictions.

## 5. Verified Full-Scale Configuration

- Dataset: data/processed/08_full_workload_2024.csv
- Original MD5: 20ec188798d096f2dcbe5c82ed69e3aa
- Eligible training queries: 136,637
- Random seed: 5712026
- Spatial folds: 5
- GAM engine: BAM
- GAM threshold: 10,000
- GAM threads: 2
- Random forest threads: 4

## 6. Limitations and Outstanding Considerations

- The older proof-of-concept archive lacks the required run_metadata.csv file. Its regression test could not be completed.
- The ranger package produced an R version compatibility warning. The initialization test nevertheless completed successfully.
- Checksum fallback validation reads the entire input file into memory, which may become expensive for substantially larger datasets.
- Step 9C was tested only through initialization. The complete learning-curve pipeline was not rerun.
- The full-scale integration tests used an exact checksum match. Line-ending compatibility was verified separately through the shared helper tests.
- MD5 is used for reproducibility and accidental modification detection, not cryptographic security.
- This work does not resolve methodological concerns involving spatial overlap, coverage, or statistical dependence. These are addressed separately.

## 7. Preservation of Experimental Results

No models were retrained during Step 10A.

No tracked datasets or archived experimental outputs were modified.

Temporary regression outputs were generated separately in:

outputs/10a_regression_9b_full/

These temporary outputs are excluded from the intended commit.

## 8. Conclusion

The checksum portability correction passed all executed helper tests, full-scale 9B regression comparisons, and 9C initialization checks.

The numerical results of the full-scale statistical evaluation remain unchanged within the tested tolerance.