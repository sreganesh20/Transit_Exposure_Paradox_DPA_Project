# Step 10D - Count bias and statistical robustness

## Objective
Evaluate count-scale prediction bias and sensitivity
to log-scale back-transformation correction.

## Methodology
- Reuse archived Step 9A predictions without retraining.
- Six models: LM-B, LM-A, GAM-B, GAM-A, RF-B, RF-A.
- 136637 training out-of-fold queries per model.
- 35054 eligible UCI holdout queries per model.
- 340 eligible CTA transfer queries per model.
- Signed bias defined as predicted minus observed count.
- Estimate model-specific smearing factors from OOF residuals.
- Corrected count = max(0, smear * exp(predicted_log) - 1).
- No evaluation outcomes used to estimate correction factors.
- Examine count bands, calibration and fold-level sensitivity.

## Smearing factors
| Model | Factor |
|---|---:|
| LM-B | 1.094935 |
| LM-A | 1.095511 |
| GAM-B | 1.012361 |
| GAM-A | 1.012644 |
| RF-B | 1.006092 |
| RF-A | 1.007238 |

## CTA transfer relative count bias (%)
| Model | Archived | Corrected |
|---|---:|---:|
| LM-B | -42.37 | -36.90 |
| LM-A | -40.32 | -34.62 |
| GAM-B | -47.26 | -46.61 |
| GAM-A | -30.96 | -30.09 |
| RF-B | -49.33 | -49.02 |
| RF-A | -30.00 | -29.50 |

All six models exhibit negative mean signed CTA count bias.
Mobility augmentation reduces absolute CTA bias in all families.
Smearing reduces but does not eliminate CTA underprediction.

## Count MAE sensitivity
Positive percentages indicate improvement after correction.

| Model | CTA improvement (%) | UCI improvement (%) |
|---|---:|---:|
| LM-B | 1.91 | -38.10 |
| LM-A | 2.80 | -32.58 |
| GAM-B | 0.53 | -2.56 |
| GAM-A | 0.77 | -3.18 |
| RF-B | 0.25 | -1.14 |
| RF-A | 0.66 | 1.59 |

All six CTA models improve modestly in count MAE.
Five of six UCI models deteriorate.
RF-A remains the best CTA model by count MAE.
Global smearing is insufficient to resolve workload-specific bias.

## Analytical decision
Retain archived predictions as the primary results.
Report smearing correction as exploratory sensitivity only.
Do not select correction factors using holdout performance.

## Validation
- Successful first end-to-end execution.
- Archived prediction integrity and metrics reconciled.
- 13 output files generated.
- All 12 manifest checksums independently verified.
- All file sizes and directory contents verified.
- Both visualizations visually reviewed.
- Both uploaded PNG checksums matched archived values.
- Recorded runtime: 23.25279 seconds.
- Total output size: 88470 bytes.
- Script MD5: 4f7f77a735ad8d4b48e497c97a91b17a.
- No model retraining or original prediction modifications.

## Limitations
- OOF predictions were used during model selection.
- Smearing is not based on an independent calibration sample.
- Global factors assume transferable residual distributions.
- Spatial overlap limits geographic independence.
- Query counts can include repeated incident memberships.
- Count-band analysis is retrospective and descriptive.
- No statistical significance is claimed for correction gains.
- Plot vertical scales differ between workloads.
- Results do not establish individual exposure or causality.

## Reproduction
Run 10d_count_bias_robustness.R from the repository root.
Preserve the archived output directory before reproducing.
Input and output manifests document file checksums.

## Archived outputs
See outputs/10d_count_bias_robustness/.
Git integration is pending at the time of validation.
