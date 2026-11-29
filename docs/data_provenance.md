# Data provenance and preparation

**Project:** The Transit Exposure Paradox â€” Evaluating Mobility-Aware Spatial Query Reliability in Chicago (CSP 571)
**Team:** Sre Ganesh Subramaniam Ramanathan(A20644895); Ananya Tippisetti(A20707957)

## 1. Source register

| Source | Publisher / creator | Identifier | Role | Expected local input |
|---|---|---|---|---|
| [Query Analytics Workloads Dataset](https://doi.org/10.24432/C50W4C) | Christos Anagnostopoulos; UCI Machine Learning Repository | UCI 493 | Synthetic query geometry | `data/raw/uci_query_workloads.zip`, extracted under `data/raw/uci/` |
| [Crimes â€“ 2001 to Present](https://data.cityofchicago.org/d/ijzp-q8t2) | City of Chicago / Chicago Police Department | `ijzp-q8t2` | Reported crime records, 2024 | `data/raw/chicago_crimes_2024.csv` |
| [CTA â€“ Ridership â€“ 'L' Station Entries â€“ Daily Totals](https://data.cityofchicago.org/d/5neh-572f) | Chicago Transit Authority, via City of Chicago Data Portal | `5neh-572f` | Daily station entries, 2024 | `data/raw/cta_ridership.csv` |
| [CTA â€“ System Information â€“ List of 'L' Stops](https://data.cityofchicago.org/d/8pix-ypme) | Chicago Transit Authority, via City of Chicago Data Portal | `8pix-ypme` | Station identification and geography | `data/raw/cta_stops.csv` |
| [Boundaries â€“ City](https://data.cityofchicago.org/d/qqq8-j68g) | City of Chicago | `qqq8-j68g` | Municipal observation-jurisdiction proxy | `data/Boundaries_-_City_20261121.geojson` (committed) |

The source identifiers refer to official public datasets. Exact original raw-file download timestamps and checksums are not established by this document. The city boundary filename indicates 2026-11-21; it is not evidence that the geometry represents the 2024 boundary. The committed processed data and archived results are the reference snapshots for reproducing the reported findings. The sources are live resources and a later export may differ from the original inputs.

### Attribution and use

The UCI record specifies the following citation: Anagnostopoulos, C. (2018). *Query Analytics Workloads Dataset* [Data set]. UCI Machine Learning Repository. https://doi.org/10.24432/C50W4C. The dataset is distributed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). This project adapts its rectangular query definitions, recomputes aggregates using 2024 Chicago observations and adds coverage and mobility attributes. The UCI historical aggregates are not treated as 2024 outcomes.

Chicago and CTA source data are attributed to their respective publishers. Derived tables in this repository have been filtered, aggregated, joined and transformed from data published by the City of Chicago and CTA; they are not official City or CTA analyses. Consult the terms linked on the respective Data Portal records. The full current portal terms could not be retrieved during this documentation review, and no additional blanket license is asserted for those data. Respect the crime dataset's restrictions concerning approximate public locations; do not attempt to recover exact incident addresses.

## 2. Original UCI workload

The [UCI documentation](https://archive.ics.uci.edu/dataset/493/query%2Banalytics%2Bworkloads%2Bdataset) describes synthetic spatial query workloads derived from a real Chicago crime dataset. The repository inventory ([uci_inventory.csv](../outputs/uci_inventory.csv)) records:

| File | Rows | Fields in committed inventory | Use |
|---|---:|---|---|
| `Radius-Queries.csv` | 50,000 | Center X, center Y, radius | Inspected, not used in final ML workload |
| `Radius-Queries-Count.csv` | 10,000 | Center X, center Y, radius, count | Inspected, not used in final ML workload |
| `Range-Queries-Aggregates.csv` | 200,000 | Optional row identifier, x, y, x_range, y_range, count, sum_, avg | Final rectangular source workload |

The rectangular workload was selected to retain a large, consistent geometry family for augmentation. Its geometry uses center `(x, y)` and half-widths `x_range` and `y_range`: opposite extents are `x Â± x_range` and `y Â± y_range`. The source aggregates represent historical crime count, total arrests and average beat; their exact observation period is not established here. All three historical aggregates are retained for provenance but excluded from the final predictor whitelist.

### Coordinate reference system (CRS)

The UCI documentation establishes the rectangle definition but does not explicitly specify the projection or units. The project uses **inferred EPSG:3435**, NAD83 / Illinois East (US survey feet), based on coordinate magnitudes and the geographic plausibility of transformed query centers. Chicago's crime dataset independently documents Illinois East State Plane NAD83 coordinates, which is supporting context rather than proof of the UCI projection. See [EPSG:3435](https://epsg.io/3435).

Steps 4B, 7A, 8A and 10B construct complete rectangles in that inferred native projection and transform the polygons to EPSG:26916 (NAD83 / UTM zone 16N, metres). They do not replace rotated transformed polygons with axis-aligned UTM bounding boxes. Native lengths are converted using 1200/3937 metres per US survey foot. Geographic crime and station coordinates enter as longitude/latitude in EPSG:4326.

Step 10B reconstructs 200,000 UCI geometries and 426 CTA squares and compares them with the stored areas and centers. Maximum reported UCI area discrepancy is approximately 3.85e-12 kmÂ². This establishes consistency with the implemented geometry, not independent confirmation of the source CRS. See [geometry_validation.csv](../outputs/10b_spatial_overlap_full/geometry_validation.csv). The source CRS remains an explicit assumption.

## 3. Chicago crime preparation

The crime source contains public reported crime records; it does not measure all actual crime. The source documentation also distinguishes murder-victim records and warns that mapped locations are approximate. The project's count target is therefore a count of retained public records, not a guaranteed count of distinct underlying criminal events or victims.

[`03_crime_spatial_join.R`](../03_crime_spatial_join.R) reads the crime CSV, parses the observation date, restricts dates to calendar year 2024, checks finite geographic coordinates in a plausible regional extent, removes duplicate nonmissing incident IDs if present, and standardizes crime-category labels. The script retains the first duplicate ID and does not adjudicate conflicting duplicate records. The processed output retains ID where available, date, primary type, latitude and longitude.

| Recorded processing statistic | Count |
|---|---:|
| Downloaded crime records | 258,641 |
| Records dated in 2024 | 258,641 |
| Excluded for missing or invalid geography | 2,058 |
| Cleaned records after geographic validation and ID deduplication | 256,583 |

Source: [crime_spatial_summary_2024.txt](../outputs/crime_spatial_summary_2024.txt). These are recorded historical processing counts; the original raw export was not independently reconciled for this documentation. The geographic plausibility filter is not itself a municipal-boundary point filter.

The committed cleaned table is [`chicago_crimes_2024_clean.csv`](../data/processed/chicago_crimes_2024_clean.csv). Spatial aggregation computes total record counts and separate THEFT, ROBBERY, BATTERY and ASSAULT counts. A record can belong to several overlapping queries; summed query counts are not citywide unique incident totals. Nearby incidents need not occur on CTA premises or involve CTA passengers.

## 4. CTA preparation and integration

[`02_cta_merge.R`](../02_cta_merge.R) normalizes column names, parses dates, validates nonnegative daily entries, restricts observations to 2024 and rejects duplicate station/date records. The station join uses the ridership `station_id` and stops `MAP_ID`, not potentially ambiguous station names. Valid platform/stop coordinates are consolidated to a median parent-station location. Daily entries are summed annually and the number of reporting days is retained.

| Recorded processing statistic | Count |
|---|---:|
| Daily entry records | 52,522 |
| Parent stations matched to geography | 144 |
| Stations with fewer than 366 reporting days | 1 |
| Annual station entries | 108,217,182 |
| Stations retained for spatial analysis | 142 |

Sources: [CTA summary](../outputs/cta_summary_2024.txt) and [crime spatial summary](../outputs/crime_spatial_summary_2024.txt). Step 3 excludes stations with invalid coordinates or nonpositive/invalid annual entries. Outputs include [daily ridership](../data/processed/cta_daily_ridership_2024.csv), [annual station ridership](../data/processed/cta_station_ridership_2024.csv) and [circular station queries](../data/processed/station_crime_ridership_2024.csv).

The Step 10C [incomplete reporting table](../outputs/10c_coverage_aware_rankings/incomplete_reporting.csv) identifies Damen (station ID 41710) with 184 reporting days and 111,200 recorded entries. CTA's [August 6, 2024 announcement](https://www.transitchicago.com/mayor-brandon-johnson-joins-city-leaders-partners-for-grand-reopening-of-cta-green-line-station-at-damen-and-lake/) confirms the reopening of the Damen Green Line station at Lake Street in August 2024. Reporting-day counts do not necessarily equal the number of operating days; the exact pattern of daily records is not inferred from that announcement. Step 10C includes a sensitivity cohort requiring 366 reporting days.

Annual station entries measure boarding activity, not unique people, total pedestrian exposure or person-time. The location file may reflect a later transit network; its exact historical equivalence to the 2024 system is unverified.

## 5. Query construction and coverage

The descriptive ranking analysis uses 250, 500 and 750 m **circles**, centered at the 142 retained stations, for 426 observations. The predictive transfer workload uses **squares** of corresponding half-widths (500, 1,000 and 1,500 m side lengths). These are distinct geometries and must not be conflated. The UCI workload uses its original rectangular definitions.

The municipal boundary is stored at [`data/Boundaries_-_City_20261121.geojson`](../data/Boundaries_-_City_20261121.geojson). Valid boundary geometries are combined and projected to the common metric CRS. Coverage is the percentage of query polygon area inside Chicago. Thresholds used throughout the coverage-aware analyses are:

- Near-complete / fully covered: at least 99.99%.
- Outside Chicago: at most 0.0001%.
- Partial: between those thresholds.

These are numerical classifications rather than guarantees of reporting completeness. The 2026 boundary snapshot is used as a proxy for 2024 observation jurisdiction; no verification of complete historical boundary equivalence has been established. Valid fully covered zero-count queries remain eligible. Incomplete coverage is not corrected through crime-count imputation or area rescaling. Step 10C separately evaluates the circles, rather than assuming square coverage applies to them.

## 6. Full-scale data lineage

| Stage | Key output |
|---|---|
| 01 | `outputs/uci_inventory.csv` |
| 02 | `data/processed/cta_daily_ridership_2024.csv`, `cta_station_ridership_2024.csv` |
| 03â€“04 | `data/processed/chicago_crimes_2024_clean.csv`, `station_crime_ridership_2024.csv`; ranking summaries in `outputs/` |
| 04B | `data/processed/04b_spatial_query_workloads_2024.csv`, `04b_uci_range_queries_enriched_2024.csv` |
| 05 | `data/processed/05_model_predictions_2024.csv`, `outputs/05_uci_spatial_split.csv` |
| 06 | `data/processed/cta_geographic_coverage.csv` |
| 07A | `data/processed/07a_coverage_aware_workloads_2024.csv` |
| 08A | `data/processed/08_full_workload_2024.csv` |
| 09Aâ€“09C | Archived full-scale model, statistical and learning-curve outputs |
| 10Aâ€“10D | Integrity, geographic overlap, circular ranking and count-bias investigations |

Step 08A reconstructs and augments all 200,000 rectangular source rows. The committed pilot validation reports zero mismatches over 16 fields for the original 800 UCI pilot queries. The expanded dataset preserves the original held-out center blocks and adds previously unused queries. No outcome-based zero-count exclusion is applied.

| Workload | Near-complete | Partial | Outside | Total |
|---|---:|---:|---:|---:|
| UCI training | 136,637 | 28,304 | 1 | 164,942 |
| UCI holdout | 35,054 | 4 | 0 | 35,058 |
| CTA transfer | 340 | 36 | 50 | 426 |
| **Total** | **172,031** | **28,344** | **51** | **200,426** |

The final workload has 36 columns. Sources: [processing summary](../outputs/08_processing_summary.txt), [coverage summary](../outputs/08a_full_coverage_summary.csv) and [pilot validation](../outputs/08a_pilot_validation.csv). The 34,914 previously unused eligible UCI holdout queries remain a subset of the holdout; they are not independent replication. Step 10B shows extensive training/evaluation footprint and record-membership overlap. The task is same-year, within-city spatial query estimation, not future crime forecasting or independent geographic validation.

### Feature lineage

- Geometry: area, center latitude and center longitude.
- Mobility: count of retained stations intersecting each query and summed 2024 annual entries at those stations.
- Outcome: count of retained 2024 reported crime records within the query.
- Additional engineered fields: width, height, aspect ratio, perimeter, nearest-station distance, station density and ridership density. These are present in the processed workload but are not used in the six primary model configurations.
- Historical UCI aggregates, contemporary crime-category counts and crime density are excluded from primary model predictors.

## 7. Acquiring raw inputs for optional full regeneration

The standard results-review pathway uses the committed processed datasets and archived prediction tables. Raw downloads and model retraining are not necessary to reproduce the report's numerical summaries.

For optional upstream regeneration, from the repository root:

1. Run `Rscript 01_inspect_uci.R` to obtain/extract the UCI archive. If automatic download fails, use the UCI dataset's official download and save it at `data/raw/uci_query_workloads.zip`; extract it under `data/raw/uci/` if needed. There must be exactly one `Range-Queries-Aggregates.csv` in that tree.
2. Export the official crime dataset filtered to `Year = 2024`, with all matching rows, and save it as `data/raw/chicago_crimes_2024.csv`. Do not use only a preview or limited sample. Retain `ID`, `Date`, `Primary Type`, `Latitude`, and `Longitude` at minimum.
3. Export the CTA daily entries dataset for calendar year 2024 (or the full dataset, which Step 2 filters), preserving station ID, station name, date and rides. Save as `data/raw/cta_ridership.csv`.
4. Export the CTA stop list, retaining `MAP_ID`, `Station Name` and location or latitude/longitude fields. Save as `data/raw/cta_stops.csv`.
5. Use the committed boundary file for historical experiment consistency rather than replacing it with a newly exported geometry.
6. Record retrieval date, source URL, any filters and raw-file checksums in a local manifest. Compare schema and known processing counts against the archived summaries before regenerating. If inputs differ materially, treat the reconstruction as a new data version and do not overwrite the canonical archived results.

The original raw files are intentionally excluded by `.gitignore`. Their availability on the collaborators' current laptops has not been independently established. The upstream pipeline contains snapshot-specific integrity assertions, so a new public export is not guaranteed to pass without investigation. Execute regeneration in a separate working copy.

## 8. Integrity and unresolved provenance

The original training input checksum recorded in [9A metadata](../outputs/09a_ml_framework_full/run_metadata.csv) is `20ec188798d096f2dcbe5c82ed69e3aa` (CRLF representation). The independent audit reported `488ac0b9ca65d552609477f6331ddf79` for the committed LF representation; equivalence was established by line-ending conversion. Step 10A supplies `checksum_helpers.R` to verify permitted equivalent text representations without replacing historical hashes. See [Step 10A validation](validation/STEP_10A_VALIDATION.md).

Remaining qualifications: exact raw acquisition dates and hashes; definitive UCI CRS/units; the historical UCI aggregate observation window; historical boundary and station-location equivalence; complete current City portal terms; availability of original raw inputs. None is represented here as a verified fact. No data or archived results were changed for this documentation.

