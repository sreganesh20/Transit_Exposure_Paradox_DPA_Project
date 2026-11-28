# Step 10C — Coverage-aware station rankings

## Objective
Evaluate whether raw and activity-adjusted station ranking
disagreement persists after correcting geographic coverage.

## Methodology
- 142 positive-entry stations and 426 circular buffers.
- Radii: 250, 500 and 750 metres.
- Projected CRS: EPSG:26916.
- Buffer resolution: 30 segments per quadrant.
- Geographic eligibility: at least 99.99% coverage.
- Original observed crime counts retained without imputation.
- Activity adjustment: crimes per 100,000 station entries.
- Minimum ranks for ties; station ID breaks top-ten ties.
- Six ranking populations, including full-year sensitivity.
- Full-year reporting requires 366 reported days.

## Geographic coverage results
| Radius | Eligible | Partial | Outside |
|---|---:|---:|---:|
| 250 m | 120 | 4 | 18 |
| 500 m | 116 | 9 | 17 |
| 750 m | 110 | 17 | 15 |

110 stations are eligible at every radius.
109 also satisfy the full-year reporting requirement.

## Within-radius ranking disagreement
| Radius | Original Spearman | Coverage-aware Spearman |
|---|---:|---:|
| 250 m | 0.714302 | 0.554891 |
| 500 m | 0.712833 | 0.549494 |
| 750 m | 0.701097 | 0.562768 |

The corrected populations exhibit greater disagreement
between raw and activity-adjusted rankings.
66, 71 and 66 eligible stations respectively shift
by at least 20 rank positions.

## Cross-radius stability
| Radius pair | Original | Common eligible | Common full-year |
|---|---:|---:|---:|
| 250/500 | 0.949648 | 0.923260 | 0.921555 |
| 250/750 | 0.908940 | 0.864563 | 0.861570 |
| 500/750 | 0.977429 | 0.965395 | 0.964563 |

Activity-adjusted rankings retain strong cross-radius
correlations after geographic and reporting restrictions.

## Ridership sensitivity
Damen (41710) has 184 reported days and 111,200 entries.
Excluding incomplete reporting does not materially alter
the overall descriptive conclusions.
Berwyn and Lawrence retain their original zero-entry exclusions.

## Validation
- Original inputs and rankings reconciled.
- All 426 original total and category counts reconstructed.
- Logical filtering and grouped median type bugs corrected.
- Corrected script executed successfully end-to-end.
- 17 output files generated.
- All 16 manifest checksums independently verified.
- All file sizes and directory contents verified.
- All three visualizations visually reviewed.
- Uploaded PNG checksums matched the archived manifest.
- Total output size: 688729 bytes.
- Recorded analysis runtime: 12.02045 seconds.
- Total reported execution runtime: 12.12 seconds.
- No model retraining performed.

## Limitations
- The 2026 city boundary is a proxy for 2024 coverage.
- Geographic eligibility does not establish reporting completeness.
- Station entries are not individual exposure or person-time.
- Overlapping buffers may count the same incidents repeatedly.
- Population changes affect correlations and absolute rank shifts.
- Full-year reporting does not establish continuous operation.
- Scatterplot panels use different population-specific axis ranges.
- Results are descriptive, not causal or predictive.

## Reproduction
Run from the repository root in R:

```r
Sys.setenv(RANK_OUTPUT_DIR="outputs/10c_reproduction")
source("10c_coverage_aware_rankings.R")
Sys.unsetenv("RANK_OUTPUT_DIR")
```

The reproduction directory must be empty or nonexistent.
Input and output manifests record file checksums.
The original results remain unchanged.

## Archived outputs
See outputs/10c_coverage_aware_rankings/.
Git integration is pending at the time of this validation.
