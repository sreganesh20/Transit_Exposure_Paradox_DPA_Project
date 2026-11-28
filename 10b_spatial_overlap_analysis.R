# ============================================================
# STEP 10B: SPATIAL OVERLAP AND TRANSFER ROBUSTNESS ANALYSIS
# Transit Exposure Paradox - DPA Project
# ============================================================
#
# Purpose:
#   1. Reconstruct original UCI and CTA query geometries.
#   2. Quantify geographic overlap with training queries.
#   3. Quantify shared crime incidents.
#   4. Examine spatial cross-validation overlap.
#   5. Evaluate model performance by overlap category.
#   6. Conduct station-weighted sensitivity analysis.
#
# This script does not retrain models or modify archived results.
# ============================================================

local({
  
  start_time <- Sys.time()
  
  suppressPackageStartupMessages({
    library(data.table)
    library(sf)
  })
  
  cat("\nSTEP 10B: SPATIAL OVERLAP ANALYSIS\n")
  
  # ----------------------------------------------------------
  # 1. Configuration and input validation
  # ----------------------------------------------------------
  
  input_paths <- c(
    raw_uci = Sys.getenv(
      "OVERLAP_UCI_FILE",
      "data/raw/uci/Datasets/Range-Queries-Aggregates.csv"
    ),
    workload = Sys.getenv(
      "OVERLAP_WORKLOAD_FILE",
      "data/processed/08_full_workload_2024.csv"
    ),
    crimes = "data/processed/chicago_crimes_2024_clean.csv",
    stations = "data/processed/station_crime_ridership_2024.csv",
    folds = "outputs/09a_ml_framework_full/spatial_folds.csv",
    predictions = "outputs/09a_ml_framework_full/final_predictions.csv",
    metrics = "outputs/09a_ml_framework_full/final_metrics.csv"
  )
  
  output_dir <- Sys.getenv(
    "OVERLAP_OUTPUT_DIR",
    "outputs/10b_spatial_overlap_full"
  )
  
  near_complete_threshold <- 99.99
  batch_size <- 250L
  source_crs <- 3435L
  metric_crs <- 26916L
  survey_foot_to_m <- 1200 / 3937
  
  missing_files <- input_paths[!file.exists(input_paths)]
  
  if (length(missing_files)) {
    stop(
      "Missing required input files:\n",
      paste(missing_files, collapse = "\n")
    )
  }
  
  if (dir.exists(output_dir)) {
    if (length(list.files(
      output_dir,
      all.files = TRUE,
      no.. = TRUE
    ))) {
      stop("Output directory is not empty: ", output_dir)
    }
  }
  
  cat("\nLoading input datasets...\n")
  
  raw_uci <- fread(input_paths[["raw_uci"]])
  workload <- fread(input_paths[["workload"]])
  crimes <- fread(input_paths[["crimes"]])
  stations <- fread(input_paths[["stations"]])
  folds <- fread(input_paths[["folds"]])
  predictions <- fread(input_paths[["predictions"]])
  archived_metrics <- fread(input_paths[["metrics"]])
  
  stations <- stations[query_radius_m == 500]
  
  stopifnot(
    nrow(raw_uci) == 200000L,
    nrow(workload) == 200426L,
    nrow(crimes) == 256583L,
    nrow(stations) == 142L,
    nrow(folds) == 29L,
    !anyDuplicated(workload$query_id),
    !anyDuplicated(crimes$id),
    !anyNA(crimes$id),
    !anyDuplicated(stations$station_id),
    !anyDuplicated(folds$spatial_block),
    all(is.finite(crimes$latitude)),
    all(is.finite(crimes$longitude)),
    !anyNA(workload$eligible_full_coverage)
  )
  
  uci <- workload[
    query_source == "UCI_original_rectangle"
  ]
  
  cta <- workload[
    query_source == "CTA_centered_rectangle"
  ]
  
  train_idx <- which(
    uci$split == "UCI_train" &
      uci$eligible_full_coverage
  )
  
  hold_idx <- which(
    uci$split == "UCI_spatial_holdout" &
      uci$eligible_full_coverage
  )
  
  cta_idx <- which(
    cta$eligible_full_coverage
  )
  
  stopifnot(
    nrow(uci) == 200000L,
    nrow(cta) == 426L,
    length(train_idx) == 136637L,
    length(hold_idx) == 35054L,
    length(cta_idx) == 340L,
    length(intersect(train_idx, hold_idx)) == 0L,
    !anyDuplicated(uci$source_row_number),
    !anyNA(uci$source_row_number),
    setequal(
      uci$source_row_number,
      seq_len(nrow(raw_uci))
    )
  )
  
  cat("\nSECTION 1: INPUT VALIDATION PASSED\n")
  
  # ----------------------------------------------------------
  # 2. Reconstruct original query geometries
  # ----------------------------------------------------------
  
  cat("\nReconstructing UCI query geometries...\n")
  
  raw_matched <- raw_uci[uci$source_row_number]
  
  stopifnot(
    isTRUE(all.equal(
      raw_matched$count,
      uci$original_uci_count,
      check.attributes = FALSE
    )),
    isTRUE(all.equal(
      raw_matched$sum_,
      uci$original_uci_sum_arrests,
      check.attributes = FALSE
    )),
    isTRUE(all.equal(
      raw_matched$avg,
      uci$original_uci_avg_beat,
      check.attributes = FALSE
    ))
  )
  
  rectangle <- function(x, y, dx, dy) {
    st_polygon(list(matrix(
      c(
        x-dx, y-dy,
        x+dx, y-dy,
        x+dx, y+dy,
        x-dx, y+dy,
        x-dx, y-dy
      ),
      ncol = 2,
      byrow = TRUE
    )))
  }
  
  uci_geometry <- st_sfc(
    lapply(seq_len(nrow(raw_matched)), function(i) {
      rectangle(
        raw_matched$x[i],
        raw_matched$y[i],
        raw_matched$x_range[i],
        raw_matched$y_range[i]
      )
    }),
    crs = source_crs
  )
  
  uci_geometry <- st_transform(
    uci_geometry,
    metric_crs
  )
  
  uci_centers <- st_as_sf(
    raw_matched,
    coords = c("x", "y"),
    crs = source_crs
  )
  
  uci_ll <- st_coordinates(
    st_transform(uci_centers, 4326)
  )
  
  reconstructed_blocks <- paste(
    floor((uci_ll[, 2] - 41) / 0.020),
    floor((uci_ll[, 1] + 88) / 0.025),
    sep = "_"
  )
  
  uci_area <- as.numeric(
    st_area(uci_geometry)
  ) / 1e6
  
  stopifnot(
    all(st_is_valid(uci_geometry)),
    !any(st_is_empty(uci_geometry)),
    max(abs(uci_area - uci$area_km2)) < 1e-8,
    max(abs(uci_ll[, 1] - uci$center_lon)) < 1e-8,
    max(abs(uci_ll[, 2] - uci$center_lat)) < 1e-8,
    max(abs(
      2 * raw_matched$x_range * survey_foot_to_m -
        uci$width_m
    )) < 1e-6,
    max(abs(
      2 * raw_matched$y_range * survey_foot_to_m -
        uci$height_m
    )) < 1e-6,
    all(reconstructed_blocks == uci$spatial_block)
  )
  
  cat("UCI geometry validation: PASS\n")
  
  cat("\nReconstructing CTA query geometries...\n")
  
  station_match <- match(
    cta$station_id,
    stations$station_id
  )
  
  stopifnot(!anyNA(station_match))
  
  cta_centers <- st_transform(
    st_as_sf(
      stations[station_match],
      coords = c("longitude", "latitude"),
      crs = 4326
    ),
    metric_crs
  )
  
  cta_xy <- st_coordinates(cta_centers)
  
  cta_geometry <- st_sfc(
    lapply(seq_len(nrow(cta)), function(i) {
      rectangle(
        cta_xy[i, 1],
        cta_xy[i, 2],
        cta$query_halfwidth_m[i],
        cta$query_halfwidth_m[i]
      )
    }),
    crs = metric_crs
  )
  
  cta_ll <- st_coordinates(
    st_transform(cta_centers, 4326)
  )
  
  cta_area <- as.numeric(
    st_area(cta_geometry)
  ) / 1e6
  
  stopifnot(
    all(st_is_valid(cta_geometry)),
    !any(st_is_empty(cta_geometry)),
    max(abs(cta_area - cta$area_km2)) < 1e-8,
    max(abs(cta_ll[, 1] - cta$center_lon)) < 1e-8,
    max(abs(cta_ll[, 2] - cta$center_lat)) < 1e-8
  )
  
  cat("CTA geometry validation: PASS\n")
  
  geometry_validation <- data.table(
    workload = c("UCI", "CTA"),
    n_geometries = c(
      length(uci_geometry),
      length(cta_geometry)
    ),
    max_area_difference_km2 = c(
      max(abs(uci_area - uci$area_km2)),
      max(abs(cta_area - cta$area_km2))
    ),
    max_longitude_difference = c(
      max(abs(uci_ll[, 1] - uci$center_lon)),
      max(abs(cta_ll[, 1] - cta$center_lon))
    ),
    max_latitude_difference = c(
      max(abs(uci_ll[, 2] - uci$center_lat)),
      max(abs(cta_ll[, 2] - cta$center_lat))
    )
  )
  
  cat("\nSECTION 2: GEOMETRY VALIDATION PASSED\n")
  
  # ----------------------------------------------------------
  # 3. Training footprint and geographic overlap
  # ----------------------------------------------------------
  
  cat("\nConstructing training footprint...\n")
  
  train_union <- st_union(
    uci_geometry[train_idx]
  )
  
  stopifnot(
    all(st_is_valid(train_union)),
    !any(st_is_empty(train_union))
  )
  
  training_area_km2 <- sum(
    as.numeric(st_area(train_union))
  ) / 1e6
  
  cat(
    "Training footprint area (km2):",
    training_area_km2, "\n"
  )
  
  overlap_pct <- function(geometry, footprint) {
    
    total <- as.numeric(st_area(geometry))
    
    full <- lengths(
      st_covered_by(geometry, footprint)
    ) > 0L
    
    touches <- lengths(
      st_intersects(geometry, footprint)
    ) > 0L
    
    inside <- numeric(length(geometry))
    
    inside[full] <- total[full]
    
    partial <- which(touches & !full)
    
    if (length(partial)) {
      
      intersections <- suppressWarnings(
        st_intersection(
          st_sf(
            i = partial,
            geometry = geometry[partial]
          ),
          footprint
        )
      )
      
      if (nrow(intersections)) {
        
        sums <- tapply(
          as.numeric(st_area(intersections)),
          intersections$i,
          sum
        )
        
        inside[as.integer(names(sums))] <-
          as.numeric(sums)
      }
    }
    
    stopifnot(
      all(is.finite(inside)),
      all(total > 0),
      all(inside >= 0),
      all(
        inside <= total +
          pmax(1e-4, 1e-8 * total)
      )
    )
    
    pmin(100, pmax(0, 100 * inside / total))
  }
  
  cat("\nCalculating UCI holdout overlap...\n")
  
  hold_overlap <- overlap_pct(
    uci_geometry[hold_idx],
    train_union
  )
  
  cat("\nCalculating CTA transfer overlap...\n")
  
  cta_overlap <- overlap_pct(
    cta_geometry[cta_idx],
    train_union
  )
  
  overlap_results <- rbindlist(list(
    uci[hold_idx, .(
      query_id,
      split,
      spatial_block,
      query_halfwidth_m,
      area_km2
    )],
    cta[cta_idx, .(
      query_id,
      split,
      spatial_block,
      query_halfwidth_m,
      area_km2
    )]
  ))
  
  overlap_results[, overlap_pct := c(
    hold_overlap,
    cta_overlap
  )]
  
  overlap_results[, overlap_category := fcase(
    overlap_pct == 0,
    "No overlap",
    
    overlap_pct >= near_complete_threshold,
    "Near-complete overlap",
    
    default = "Partial overlap"
  )]
  
  stopifnot(
    nrow(overlap_results) ==
      length(hold_idx) + length(cta_idx),
    !anyDuplicated(overlap_results$query_id),
    all(is.finite(overlap_results$overlap_pct)),
    all(overlap_results$overlap_pct >= 0),
    all(overlap_results$overlap_pct <= 100)
  )
  
  overlap_summary <- overlap_results[, .(
    n_queries = .N,
    min_overlap_pct = min(overlap_pct),
    mean_overlap_pct = mean(overlap_pct),
    median_overlap_pct = median(overlap_pct),
    max_overlap_pct = max(overlap_pct),
    no_overlap = sum(
      overlap_category == "No overlap"
    ),
    partial_overlap = sum(
      overlap_category == "Partial overlap"
    ),
    near_complete_overlap = sum(
      overlap_category == "Near-complete overlap"
    )
  ), by = split]
  
  overlap_categories <- overlap_results[, .(
    n_queries = .N
  ), by = .(split, overlap_category)]
  
  overlap_categories[, percentage :=
                       100 * n_queries / sum(n_queries),
                     by = split
  ]
  
  cta_size_summary <- overlap_results[
    split == "CTA_transfer",
    .(
      n_queries = .N,
      mean_overlap_pct = mean(overlap_pct),
      no_overlap = sum(
        overlap_category == "No overlap"
      ),
      partial_overlap = sum(
        overlap_category == "Partial overlap"
      ),
      near_complete_overlap = sum(
        overlap_category == "Near-complete overlap"
      )
    ),
    by = query_halfwidth_m
  ]
  
  setorder(cta_size_summary, query_halfwidth_m)
  
  cat("\nGEOGRAPHIC OVERLAP SUMMARY:\n")
  print(overlap_summary)
  
  cat("\nOVERLAP CATEGORY DISTRIBUTION:\n")
  print(overlap_categories)
  
  cat("\nCTA OVERLAP BY QUERY SIZE:\n")
  print(cta_size_summary)
  
  cat("\nSECTION 3: GEOGRAPHIC OVERLAP PASSED\n")
  
  # ----------------------------------------------------------
  # 4. Shared crime incident analysis
  # ----------------------------------------------------------
  
  cat("\nPreparing crime incident geometries...\n")
  
  crime_geometry <- st_transform(
    st_geometry(
      st_as_sf(
        crimes,
        coords = c("longitude", "latitude"),
        crs = 4326
      )
    ),
    metric_crs
  )
  
  crime_in_train <- lengths(
    st_intersects(
      crime_geometry,
      train_union,
      sparse = TRUE
    )
  ) > 0L
  
  stopifnot(
    length(crime_in_train) == nrow(crimes),
    !anyNA(crime_in_train)
  )
  
  crime_footprint_summary <- data.table(
    total_unique_incidents = nrow(crimes),
    incidents_in_training_footprint =
      sum(crime_in_train),
    incidents_outside_training_footprint =
      sum(!crime_in_train),
    percentage_inside =
      100 * mean(crime_in_train)
  )
  
  print(crime_footprint_summary)
  
  shared_crimes <- function(
    geometry,
    batch_size = 250L
  ) {
    
    total <- integer(length(geometry))
    shared <- integer(length(geometry))
    
    for (start in seq(
      1L,
      length(geometry),
      by = batch_size
    )) {
      
      idx <- start:min(
        start + batch_size - 1L,
        length(geometry)
      )
      
      hits <- st_intersects(
        geometry[idx],
        crime_geometry,
        sparse = TRUE
      )
      
      total[idx] <- lengths(hits)
      
      shared[idx] <- vapply(
        hits,
        function(j) {
          sum(crime_in_train[j])
        },
        integer(1)
      )
      
      if (
        start == 1L ||
        start %% 5000L == 1L
      ) {
        cat(
          "Processed",
          max(idx),
          "of",
          length(geometry),
          "queries\n"
        )
      }
    }
    
    stopifnot(
      all(shared >= 0),
      all(shared <= total)
    )
    
    data.table(
      total_crimes = total,
      shared_crimes = shared,
      unseen_crimes = total - shared,
      shared_pct = ifelse(
        total > 0,
        100 * shared / total,
        NA_real_
      )
    )
  }
  
  cat("\nCalculating UCI shared incidents...\n")
  
  hold_crimes <- shared_crimes(
    uci_geometry[hold_idx],
    batch_size
  )
  
  cat("\nCalculating CTA shared incidents...\n")
  
  cta_crimes <- shared_crimes(
    cta_geometry[cta_idx],
    batch_size
  )
  
  stopifnot(
    all(
      hold_crimes$total_crimes ==
        uci$crimes_2024[hold_idx]
    ),
    all(
      cta_crimes$total_crimes ==
        cta$crimes_2024[cta_idx]
    )
  )
  
  cat("\nArchived crime count validation: PASS\n")
  
  overlap_results <- cbind(
    overlap_results,
    rbindlist(list(
      hold_crimes,
      cta_crimes
    ))
  )
  
  stopifnot(
    all(
      overlap_results$shared_crimes +
        overlap_results$unseen_crimes ==
        overlap_results$total_crimes
    ),
    all(
      is.na(overlap_results$shared_pct) ==
        (overlap_results$total_crimes == 0)
    )
  )
  
  incident_summary <- overlap_results[, .(
    n_queries = .N,
    zero_crime_queries = sum(total_crimes == 0),
    positive_crime_queries = sum(total_crimes > 0),
    mean_shared_pct = mean(
      shared_pct,
      na.rm = TRUE
    ),
    min_shared_pct = min(
      shared_pct,
      na.rm = TRUE
    ),
    median_shared_pct = median(
      shared_pct,
      na.rm = TRUE
    ),
    all_incidents_shared = sum(
      total_crimes > 0 &
        shared_crimes == total_crimes
    ),
    no_incidents_shared = sum(
      total_crimes > 0 &
        shared_crimes == 0
    ),
    queries_with_unseen_incidents = sum(
      unseen_crimes > 0
    ),
    total_incident_memberships =
      sum(total_crimes),
    shared_incident_memberships =
      sum(shared_crimes),
    unseen_incident_memberships =
      sum(unseen_crimes),
    pooled_shared_pct =
      100 * sum(shared_crimes) /
      sum(total_crimes)
  ), by = split]
  
  incident_category_summary <- overlap_results[, .(
    n_queries = .N,
    mean_shared_pct = mean(
      shared_pct,
      na.rm = TRUE
    ),
    total_incident_memberships =
      sum(total_crimes),
    shared_incident_memberships =
      sum(shared_crimes),
    unseen_incident_memberships =
      sum(unseen_crimes)
  ), by = .(
    split,
    overlap_category
  )]
  
  cat("\nSHARED INCIDENT SUMMARY:\n")
  
  print(incident_summary)
  
  cat("\nSHARED INCIDENTS BY OVERLAP CATEGORY:\n")
  
  print(incident_category_summary)
  
  cat("\nSECTION 4: SHARED INCIDENT ANALYSIS PASSED\n")
  
  # ----------------------------------------------------------
  # 5. Cross-validation geographic overlap
  # ----------------------------------------------------------
  
  cat("\nValidating archived spatial folds...\n")
  
  fold_match <- match(
    uci$spatial_block[train_idx],
    folds$spatial_block
  )
  
  stopifnot(
    !anyNA(fold_match),
    !anyNA(folds$fold_id),
    setequal(folds$fold_id, 1:5),
    all(
      tabulate(
        fold_match,
        nbins = nrow(folds)
      ) == folds$n_queries
    )
  )
  
  train_fold <- folds$fold_id[fold_match]
  
  cv_overlap_list <- vector("list", 5L)
  
  for (f in 1:5) {
    
    cat("\nProcessing spatial fold", f, "of 5\n")
    
    fit_idx <- train_idx[train_fold != f]
    
    val_idx <- train_idx[train_fold == f]
    
    stopifnot(
      length(fit_idx) > 0L,
      length(val_idx) > 0L,
      length(intersect(fit_idx, val_idx)) == 0L,
      length(fit_idx) + length(val_idx) ==
        length(train_idx),
      length(intersect(
        uci$spatial_block[fit_idx],
        uci$spatial_block[val_idx]
      )) == 0L
    )
    
    fold_footprint <- st_union(
      uci_geometry[fit_idx]
    )
    
    stopifnot(
      all(st_is_valid(fold_footprint)),
      !any(st_is_empty(fold_footprint))
    )
    
    fold_overlap <- overlap_pct(
      uci_geometry[val_idx],
      fold_footprint
    )
    
    cv_overlap_list[[f]] <- data.table(
      query_id = uci$query_id[val_idx],
      spatial_block = uci$spatial_block[val_idx],
      fold_id = f,
      overlap_pct = fold_overlap
    )
    
    cat(
      "Validation queries:", length(val_idx),
      "\nMean geographic overlap:",
      mean(fold_overlap), "%\n"
    )
  }
  
  cv_overlap_results <- rbindlist(
    cv_overlap_list
  )
  
  stopifnot(
    nrow(cv_overlap_results) ==
      length(train_idx),
    !anyDuplicated(
      cv_overlap_results$query_id
    ),
    setequal(
      cv_overlap_results$query_id,
      uci$query_id[train_idx]
    ),
    all(is.finite(
      cv_overlap_results$overlap_pct
    )),
    all(cv_overlap_results$overlap_pct >= 0),
    all(cv_overlap_results$overlap_pct <= 100)
  )
  
  cv_overlap_results[, overlap_category := fcase(
    overlap_pct == 0,
    "No overlap",
    
    overlap_pct >= near_complete_threshold,
    "Near-complete overlap",
    
    default = "Partial overlap"
  )]
  
  cv_overlap_summary <- cv_overlap_results[, .(
    n_queries = .N,
    n_spatial_blocks = uniqueN(spatial_block),
    min_overlap_pct = min(overlap_pct),
    mean_overlap_pct = mean(overlap_pct),
    median_overlap_pct = median(overlap_pct),
    max_overlap_pct = max(overlap_pct),
    no_overlap = sum(
      overlap_category == "No overlap"
    ),
    partial_overlap = sum(
      overlap_category == "Partial overlap"
    ),
    near_complete_overlap = sum(
      overlap_category == "Near-complete overlap"
    )
  ), by = fold_id]
  
  setorder(cv_overlap_summary, fold_id)
  
  cv_overall_summary <- cv_overlap_results[, .(
    n_queries = .N,
    n_spatial_blocks = uniqueN(spatial_block),
    min_overlap_pct = min(overlap_pct),
    mean_overlap_pct = mean(overlap_pct),
    median_overlap_pct = median(overlap_pct),
    max_overlap_pct = max(overlap_pct),
    no_overlap = sum(
      overlap_category == "No overlap"
    ),
    partial_overlap = sum(
      overlap_category == "Partial overlap"
    ),
    near_complete_overlap = sum(
      overlap_category == "Near-complete overlap"
    )
  )]
  
  cat("\nCROSS-VALIDATION OVERLAP BY FOLD:\n")
  
  print(cv_overlap_summary, digits = 8)
  
  cat("\nOVERALL CROSS-VALIDATION OVERLAP:\n")
  
  print(cv_overall_summary, digits = 8)
  
  cat("\nSECTION 5: CV OVERLAP ANALYSIS PASSED\n")
  
  # ----------------------------------------------------------
  # 6. Model performance and station-level sensitivity
  # ----------------------------------------------------------
  
  cat("\nValidating archived model predictions...\n")
  
  eligible_predictions <- predictions[
    eligible_full_coverage == TRUE
  ]
  
  expected_models <- c(
    "LM-B", "LM-A",
    "GAM-B", "GAM-A",
    "RF-B", "RF-A"
  )
  
  stopifnot(
    nrow(eligible_predictions) ==
      nrow(overlap_results) * 6L,
    !anyDuplicated(
      eligible_predictions[, .(query_id, model)]
    ),
    setequal(
      eligible_predictions$model,
      expected_models
    ),
    setequal(
      eligible_predictions$query_id,
      overlap_results$query_id
    )
  )
  
  evaluation <- merge(
    eligible_predictions,
    overlap_results,
    by.x = c("query_id", "workload"),
    by.y = c("query_id", "split"),
    all.x = TRUE,
    suffixes = c("_prediction", "_dataset")
  )
  
  stopifnot(
    nrow(evaluation) ==
      nrow(eligible_predictions),
    !anyDuplicated(
      evaluation[, .(query_id, model)]
    ),
    !anyNA(evaluation$overlap_pct),
    !anyNA(evaluation$total_crimes),
    all(
      evaluation$actual_count ==
        evaluation$total_crimes
    ),
    max(abs(
      evaluation$actual_log -
        log1p(evaluation$actual_count)
    )) < 1e-8,
    all(is.finite(evaluation$predicted_log)),
    all(is.finite(evaluation$predicted_count)),
    all(evaluation[, .N, by = query_id]$N == 6L)
  )
  
  uci_eval <- evaluation[
    workload == "UCI_spatial_holdout"
  ]
  
  stopifnot(
    all(
      uci_eval$spatial_block_prediction ==
        uci_eval$spatial_block_dataset
    )
  )
  
  cat("Prediction alignment: PASS\n")
  
  # Overall metrics reconciliation
  
  overall_metrics <- evaluation[, .(
    n = .N,
    log_mae = mean(
      abs(predicted_log - actual_log)
    ),
    log_rmse = sqrt(mean(
      (predicted_log - actual_log)^2
    )),
    count_mae = mean(
      abs(predicted_count - actual_count)
    ),
    count_rmse = sqrt(mean(
      (predicted_count - actual_count)^2
    ))
  ), by = .(workload, model)]
  
  metric_check <- merge(
    overall_metrics,
    archived_metrics,
    by = c("workload", "model"),
    suffixes = c("_computed", "_archived")
  )
  
  stopifnot(
    nrow(metric_check) == 12L,
    !anyDuplicated(
      metric_check[, .(workload, model)]
    )
  )
  
  for (metric in c(
    "n",
    "log_mae",
    "log_rmse",
    "count_mae",
    "count_rmse"
  )) {
    
    stopifnot(isTRUE(all.equal(
      metric_check[[paste0(metric, "_computed")]],
      metric_check[[paste0(metric, "_archived")]],
      tolerance = 1e-8,
      check.attributes = FALSE
    )))
  }
  
  cat("Archived overall metrics: PASS\n")
  
  # Performance by geographic overlap category
  
  overlap_metrics <- evaluation[, .(
    n = .N,
    log_mae = mean(
      abs(predicted_log - actual_log)
    ),
    log_rmse = sqrt(mean(
      (predicted_log - actual_log)^2
    )),
    count_mae = mean(
      abs(predicted_count - actual_count)
    ),
    count_rmse = sqrt(mean(
      (predicted_count - actual_count)^2
    )),
    count_bias = mean(
      predicted_count - actual_count
    )
  ), by = .(
    workload,
    overlap_category,
    model
  )]
  
  setorder(
    overlap_metrics,
    workload,
    overlap_category,
    log_mae
  )
  
  cat("\nMODEL PERFORMANCE BY OVERLAP:\n")
  
  print(overlap_metrics, digits = 8)
  
  # Paired baseline-versus-augmented comparisons
  
  paired_input <- evaluation[, .(
    query_id,
    workload,
    overlap_category,
    model_family = sub("-[AB]$", "", model),
    variant = sub("^.*-", "", model),
    log_error = abs(
      predicted_log - actual_log
    ),
    count_error = abs(
      predicted_count - actual_count
    )
  )]
  
  stopifnot(
    !anyDuplicated(
      paired_input[, .(
        query_id,
        model_family,
        variant
      )]
    )
  )
  
  paired_overlap <- dcast(
    paired_input,
    query_id + workload +
      overlap_category + model_family ~ variant,
    value.var = c(
      "log_error",
      "count_error"
    )
  )
  
  stopifnot(
    nrow(paired_overlap) ==
      nrow(overlap_results) * 3L,
    all(complete.cases(paired_overlap))
  )
  
  paired_overlap[, `:=`(
    log_gain = log_error_B - log_error_A,
    count_gain = count_error_B - count_error_A
  )]
  
  overlap_improvement <- paired_overlap[, .(
    n = .N,
    baseline_log_mae = mean(log_error_B),
    augmented_log_mae = mean(log_error_A),
    absolute_log_gain = mean(log_gain),
    log_improvement_pct =
      100 * mean(log_gain) / mean(log_error_B),
    count_improvement_pct =
      100 * mean(count_gain) / mean(count_error_B),
    pct_queries_improved =
      100 * mean(log_gain > 0),
    pct_queries_worsened =
      100 * mean(log_gain < 0),
    pct_queries_unchanged =
      100 * mean(log_gain == 0)
  ), by = .(
    workload,
    overlap_category,
    model_family
  )]
  
  setorder(
    overlap_improvement,
    workload,
    overlap_category,
    model_family
  )
  
  cat("\nPAIRED MOBILITY IMPROVEMENTS:\n")
  
  print(overlap_improvement, digits = 8)
  
  # Station-level sensitivity analysis
  
  no_overlap_ids <- overlap_results[
    split == "CTA_transfer" &
      overlap_category == "No overlap",
    query_id
  ]
  
  station_lookup <- cta[
    query_id %in% no_overlap_ids,
    .(
      query_id,
      station_id,
      station_name
    )
  ]
  
  stopifnot(
    nrow(station_lookup) ==
      length(no_overlap_ids),
    !anyDuplicated(station_lookup$query_id),
    !anyNA(station_lookup$station_id),
    !anyNA(station_lookup$station_name)
  )
  
  n_no_overlap_stations <- uniqueN(
    station_lookup$station_id
  )
  
  station_pairs <- merge(
    paired_overlap[
      workload == "CTA_transfer" &
        overlap_category == "No overlap"
    ],
    station_lookup,
    by = "query_id"
  )
  
  stopifnot(
    nrow(station_pairs) ==
      nrow(station_lookup) * 3L,
    !anyDuplicated(
      station_pairs[, .(
        query_id,
        model_family
      )]
    )
  )
  
  station_gains <- station_pairs[, .(
    n_queries = .N,
    baseline_log_mae = mean(log_error_B),
    augmented_log_mae = mean(log_error_A),
    mean_log_gain = mean(log_gain),
    mean_count_gain = mean(count_gain)
  ), by = .(
    station_id,
    station_name,
    model_family
  )]
  
  stopifnot(
    nrow(station_gains) ==
      n_no_overlap_stations * 3L
  )
  
  station_summary <- station_gains[, .(
    stations = .N,
    queries = sum(n_queries),
    equal_station_baseline_mae =
      mean(baseline_log_mae),
    equal_station_augmented_mae =
      mean(augmented_log_mae),
    equal_station_log_gain =
      mean(mean_log_gain),
    equal_station_improvement_pct =
      100 * mean(mean_log_gain) /
      mean(baseline_log_mae),
    stations_improved =
      sum(mean_log_gain > 0),
    stations_worsened =
      sum(mean_log_gain < 0),
    stations_unchanged =
      sum(mean_log_gain == 0)
  ), by = model_family]
  
  setorder(station_summary, model_family)
  
  setorder(
    station_gains,
    model_family,
    -mean_log_gain
  )
  
  cat("\nEQUAL-STATION-WEIGHTED RESULTS:\n")
  
  print(station_summary, digits = 8)
  
  cat("\nINDIVIDUAL RF STATION GAINS:\n")
  
  print(
    station_gains[model_family == "RF"],
    digits = 8
  )
  
  cat("\nSECTION 6: MODEL PERFORMANCE PASSED\n")
  
  # ----------------------------------------------------------
  # 7. Output exports and reproducibility metadata
  # ----------------------------------------------------------
  
  cat("\nPreparing output exports...\n")
  
  stopifnot(
    nrow(overlap_results) == 35394L,
    nrow(cv_overlap_results) == 136637L,
    nrow(evaluation) == 212364L,
    nrow(overall_metrics) == 12L,
    nrow(overlap_metrics) == 30L,
    nrow(paired_overlap) == 106182L,
    nrow(overlap_improvement) == 15L,
    length(no_overlap_ids) == 36L,
    n_no_overlap_stations == 18L,
    nrow(station_gains) == 54L,
    nrow(station_summary) == 3L
  )
  
  stopifnot(
    all(
      overlap_results[
        split == "CTA_transfer" &
          overlap_category == "No overlap",
        shared_crimes
      ] == 0L
    )
  )
  
  training_footprint_summary <- data.table(
    n_training_queries = length(train_idx),
    n_training_blocks = uniqueN(
      uci$spatial_block[train_idx]
    ),
    training_area_km2 = training_area_km2,
    source_crs = source_crs,
    metric_crs = metric_crs
  )
  
  output_tables <- list(
    geometry_validation = geometry_validation,
    training_footprint_summary =
      training_footprint_summary,
    overlap_results = overlap_results,
    overlap_summary = overlap_summary,
    overlap_categories = overlap_categories,
    cta_size_summary = cta_size_summary,
    crime_footprint_summary =
      crime_footprint_summary,
    incident_summary = incident_summary,
    incident_category_summary =
      incident_category_summary,
    cv_overlap_results = cv_overlap_results,
    cv_overlap_summary = cv_overlap_summary,
    cv_overall_summary = cv_overall_summary,
    overall_metrics = overall_metrics,
    overlap_metrics = overlap_metrics,
    paired_overlap = paired_overlap,
    overlap_improvement = overlap_improvement,
    station_gains = station_gains,
    station_summary = station_summary
  )
  
  dir.create(
    output_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  stopifnot(dir.exists(output_dir))
  
  for (nm in names(output_tables)) {
    
    fwrite(
      output_tables[[nm]],
      file.path(
        output_dir,
        paste0(nm, ".csv")
      )
    )
    
    cat("Exported:", nm, "\n")
  }
  
  # ----------------------------------------------------------
  # Visualization 1: Geographic overlap distribution
  # ----------------------------------------------------------
  
  category_order <- c(
    "No overlap",
    "Partial overlap",
    "Near-complete overlap"
  )
  
  category_colors <- c(
    "#B91C1C",
    "#D97706",
    "#0F766E"
  )
  
  plot_workloads <- c(
    "UCI_spatial_holdout",
    "CTA_transfer"
  )
  
  overlap_matrix <- matrix(
    0,
    nrow = 3L,
    ncol = 2L,
    dimnames = list(
      category_order,
      plot_workloads
    )
  )
  
  for (i in seq_len(nrow(overlap_categories))) {
    
    overlap_matrix[
      overlap_categories$overlap_category[i],
      overlap_categories$split[i]
    ] <- overlap_categories$percentage[i]
  }
  
  png(
    file.path(
      output_dir,
      "geographic_overlap_distribution.png"
    ),
    width = 1800,
    height = 1200,
    res = 180
  )
  
  par(mar = c(5, 5, 5, 2))
  
  barplot(
    overlap_matrix,
    col = category_colors,
    border = NA,
    ylim = c(0, 100),
    names.arg = c(
      "UCI holdout",
      "CTA transfer"
    ),
    ylab = "Percentage of eligible queries",
    main = "Geographic overlap with training footprint"
  )
  
  legend(
    "top",
    inset = c(0, -0.06),
    legend = category_order,
    fill = category_colors,
    horiz = TRUE,
    xpd = NA,
    bty = "n",
    cex = 0.85
  )
  
  dev.off()
  
  # ----------------------------------------------------------
  # Visualization 2: Cross-validation geographic overlap
  # ----------------------------------------------------------
  
  png(
    file.path(
      output_dir,
      "cv_geographic_overlap.png"
    ),
    width = 1800,
    height = 1200,
    res = 180
  )
  
  par(mar = c(5, 5, 5, 2))
  
  bp <- barplot(
    cv_overlap_summary$mean_overlap_pct,
    names.arg = paste(
      "Fold",
      cv_overlap_summary$fold_id
    ),
    col = "#0F766E",
    border = NA,
    ylim = c(0, 110),
    ylab = "Mean geographic overlap (%)",
    main = "Training-validation footprint overlap"
  )
  
  text(
    bp,
    cv_overlap_summary$mean_overlap_pct + 3,
    labels = sprintf(
      "%.4f%%",
      cv_overlap_summary$mean_overlap_pct
    ),
    cex = 0.85
  )
  
  dev.off()
  
  # ----------------------------------------------------------
  # Visualization 3: CTA mobility improvement by overlap
  # ----------------------------------------------------------
  
  plot_categories <- c(
    "Near-complete overlap",
    "Partial overlap",
    "No overlap"
  )
  
  model_order <- c("LM", "GAM", "RF")
  
  model_colors <- c(
    "#64748B",
    "#D97706",
    "#0F766E"
  )
  
  cta_improvement <- overlap_improvement[
    workload == "CTA_transfer"
  ]
  
  improvement_matrix <- matrix(
    NA_real_,
    nrow = 3L,
    ncol = 3L,
    dimnames = list(
      model_order,
      plot_categories
    )
  )
  
  for (i in seq_len(nrow(cta_improvement))) {
    
    improvement_matrix[
      cta_improvement$model_family[i],
      cta_improvement$overlap_category[i]
    ] <- cta_improvement$log_improvement_pct[i]
  }
  
  stopifnot(
    all(is.finite(improvement_matrix))
  )
  
  png(
    file.path(
      output_dir,
      "cta_mobility_improvement_by_overlap.png"
    ),
    width = 2000,
    height = 1300,
    res = 180
  )
  
  par(mar = c(5, 5, 5, 2))
  
  bp <- barplot(
    improvement_matrix,
    beside = TRUE,
    col = model_colors,
    border = NA,
    ylim = c(
      min(0, improvement_matrix) - 5,
      max(improvement_matrix) + 10
    ),
    names.arg = c(
      "Near-complete",
      "Partial",
      "No overlap"
    ),
    ylab = "Reduction in log MAE (%)",
    main = "CTA mobility augmentation by geographic overlap"
  )
  
  abline(h = 0, col = "grey40")
  
  text(
    bp,
    improvement_matrix +
      ifelse(improvement_matrix >= 0, 1.5, -1.5),
    labels = sprintf(
      "%.1f%%",
      improvement_matrix
    ),
    cex = 0.75
  )
  
  legend(
    "topright",
    legend = model_order,
    fill = model_colors,
    bty = "n"
  )
  
  dev.off()
  
  # ----------------------------------------------------------
  # Visualization 4: RF station-level sensitivity
  # ----------------------------------------------------------
  
  rf_station_plot <- copy(
    station_gains[model_family == "RF"]
  )
  
  setorder(
    rf_station_plot,
    mean_log_gain
  )
  
  station_labels <- paste0(
    rf_station_plot$station_name,
    " (",
    rf_station_plot$station_id,
    ")"
  )
  
  png(
    file.path(
      output_dir,
      "rf_nonoverlap_station_gains.png"
    ),
    width = 2000,
    height = 1800,
    res = 180
  )
  
  par(mar = c(5, 12, 5, 2))
  
  barplot(
    rf_station_plot$mean_log_gain,
    names.arg = station_labels,
    horiz = TRUE,
    las = 1,
    cex.names = 0.75,
    col = ifelse(
      rf_station_plot$mean_log_gain >= 0,
      "#0F766E",
      "#B91C1C"
    ),
    border = NA,
    xlim = c(
      min(0, rf_station_plot$mean_log_gain) - 0.05,
      max(0, rf_station_plot$mean_log_gain) + 0.05
    ),
    xlab = "Baseline minus augmented log MAE",
    main = "RF mobility gains: non-overlapping CTA stations"
  )
  
  abline(v = 0, col = "grey40")
  
  dev.off()
  
  # ----------------------------------------------------------
  # Reproducibility metadata
  # ----------------------------------------------------------
  
  input_manifest <- data.table(
    input_name = names(input_paths),
    file_path = unname(input_paths),
    file_size_bytes = as.numeric(
      file.info(input_paths)$size
    ),
    md5 = unname(
      tools::md5sum(input_paths)
    )
  )
  
  fwrite(
    input_manifest,
    file.path(output_dir, "input_manifest.csv")
  )
  
  elapsed_seconds <- as.numeric(
    difftime(
      Sys.time(),
      start_time,
      units = "secs"
    )
  )
  
  external_versions <- sf_extSoftVersion()
  
  run_metadata <- data.table(
    run_timestamp = format(
      Sys.time(),
      "%Y-%m-%d %H:%M:%S %Z"
    ),
    r_version = R.version.string,
    data_table_version = as.character(
      packageVersion("data.table")
    ),
    sf_version = as.character(
      packageVersion("sf")
    ),
    geos_version = unname(
      external_versions["GEOS"]
    ),
    gdal_version = unname(
      external_versions["GDAL"]
    ),
    proj_version = unname(
      external_versions["PROJ"]
    ),
    source_crs = source_crs,
    metric_crs = metric_crs,
    near_complete_threshold =
      near_complete_threshold,
    incident_batch_size = batch_size,
    training_queries = length(train_idx),
    uci_holdout_queries = length(hold_idx),
    cta_transfer_queries = length(cta_idx),
    cv_folds = 5L,
    cv_incident_sharing_calculated = FALSE,
    models_retrained = FALSE,
    script_md5 = unname(
      tools::md5sum(
        "10b_spatial_overlap_analysis.R"
      )
    ),
    elapsed_seconds = elapsed_seconds
  )
  
  fwrite(
    run_metadata,
    file.path(output_dir, "run_metadata.csv")
  )
  
  writeLines(
    capture.output(sessionInfo()),
    file.path(output_dir, "session_info.txt")
  )
  
  # ----------------------------------------------------------
  # Methodological interpretation
  # ----------------------------------------------------------
  
  writeLines(
    c(
      "STEP 10B: METHODOLOGICAL INTERPRETATION",
      "",
      "Only eligible fully covered queries are evaluated.",
      "Training footprints use the union of original polygons.",
      "Near-complete overlap is defined as at least 99.99 percent.",
      "No overlap means zero intersecting geographic area.",
      "Zero area overlap does not exclude boundary contact.",
      "",
      "Spatial block separation does not guarantee disjoint query footprints.",
      "Geographic overlap does not by itself establish direct target leakage.",
      "Incident memberships may count the same incident across multiple queries.",
      "Shared percentages are undefined for zero-crime queries.",
      "Cross-validation incident sharing was not directly quantified.",
      "",
      "Positive mobility gains favor augmented models.",
      "Station-weighted results give each station equal weight.",
      "Stations and query sizes are not necessarily independent.",
      "Overlap categories may differ in location, size and crime distribution.",
      "Results are descriptive and exploratory, not causal.",
      "Transfer is within Chicago and does not establish external geographic generalization.",
      "",
      "No models were retrained.",
      "Archived model results were not modified."
    ),
    file.path(output_dir, "interpretation.txt")
  )
  
  # ----------------------------------------------------------
  # Output manifest
  # ----------------------------------------------------------
  
  exported_files <- list.files(
    output_dir,
    full.names = TRUE
  )
  
  output_manifest <- data.table(
    file = basename(exported_files),
    size_bytes = as.numeric(
      file.info(exported_files)$size
    ),
    md5 = unname(
      tools::md5sum(exported_files)
    )
  )
  
  fwrite(
    output_manifest,
    file.path(output_dir, "output_manifest.csv")
  )
  
  stopifnot(
    nrow(output_manifest) == 26L,
    all(output_manifest$size_bytes > 0),
    !anyNA(output_manifest$md5)
  )
  
  cat("\nSECTION 7: OUTPUT EXPORTS PASSED\n")
  
  cat("\n========================================\n")
  cat("STEP 10B: ALL VALIDATIONS PASSED\n")
  cat("========================================\n")
  
  cat(
    "Output directory:", output_dir, "\n",
    "Files generated:",
    length(list.files(output_dir)), "\n",
    "Elapsed minutes:",
    round(elapsed_seconds / 60, 2), "\n"
  )
  
})