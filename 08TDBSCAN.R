# Multi-Parameter T-DBSCAN Batch Processing
library(data.table)
library(geosphere)
library(lubridate)
library(readxl)
library(parallel)
library(foreach)
library(doParallel)

# ============ Configuration ============
CONFIG <- list(
  input_folder = "./data/input",
  param_folder = "./data/parameters", 
  output_base_folder = "./data/output",
  n_cores = detectCores() - 2,
  chunk_size = 10
)

# ============ Scan Parameter Files ============
scan_parameter_files <- function(param_folder) {
  cat("Scanning parameter folder...\n")
  
  if (!dir.exists(param_folder)) {
    stop(sprintf("Parameter folder does not exist: %s", param_folder))
  }
  
  excel_files <- list.files(param_folder, pattern = "\\.xlsx?$", full.names = TRUE)
  
  if (length(excel_files) == 0) {
    stop("No Excel files found in parameter folder")
  }
  
  cat(sprintf("Found %d parameter file(s):\n", length(excel_files)))
  for (i in seq_along(excel_files)) {
    cat(sprintf("  %d. %s\n", i, basename(excel_files[i])))
  }
  
  return(excel_files)
}

# ============ Load Single Parameter File ============
load_single_parameter_file <- function(excel_file) {
  cat(sprintf("Reading parameter file: %s\n", basename(excel_file)))
  
  tryCatch({
    params_df <- as.data.table(read_excel(excel_file))
    required_cols <- c("filename", "eps", "maxIntervalTime", "minStayTime")
    missing_cols <- setdiff(required_cols, names(params_df))
    
    if (length(missing_cols) > 0) {
      cat(sprintf("Warning: Missing required columns: %s\n", paste(missing_cols, collapse = ", ")))
      return(NULL)
    }
    
    params_df <- params_df[!is.na(filename) & filename != ""]
    
    if (nrow(params_df) == 0) {
      cat("Warning: No valid data rows in parameter file\n")
      return(NULL)
    }
    
    param_name <- tools::file_path_sans_ext(basename(excel_file))
    params_df[, param_set := param_name]
    
    cat(sprintf("Successfully loaded %d file configurations\n", nrow(params_df)))
    return(params_df)
    
  }, error = function(e) {
    cat(sprintf("Error reading parameter file: %s\n", e$message))
    return(NULL)
  })
}

# ============ Load Data ============
load_data_stable <- function(csv_file) {
  cat(sprintf("Loading data: %s\n", basename(csv_file)))
  
  tryCatch({
    raw_data <- fread(csv_file, showProgress = FALSE, nThread = 2)
    
    if (nrow(raw_data) == 0) {
      cat("File is empty\n")
      return(data.table())
    }
    
    required_cols <- c("location.long", "location.lat", "timestamp")
    if (!all(required_cols %in% names(raw_data))) {
      cat("Missing required columns\n")
      return(data.table())
    }
    
    data <- raw_data[, .(
      longitude = as.numeric(location.long),
      latitude = as.numeric(location.lat), 
      timestamp = timestamp
    )]
    
    if (!inherits(data$timestamp, "POSIXct")) {
      data[, timestamp := as.POSIXct(timestamp, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")]
      
      if (sum(is.na(data$timestamp)) > nrow(data) * 0.5) {
        data[, timestamp := as.POSIXct(raw_data$timestamp, tz = "UTC")]
      }
    }
    
    data <- data[
      !is.na(longitude) & !is.na(latitude) & !is.na(timestamp) &
        longitude >= -180 & longitude <= 180 &
        latitude >= -90 & latitude <= 90
    ]
    
    if (nrow(data) == 0) {
      cat("No valid data after cleaning\n")
      return(data.table())
    }
    
    setorder(data, timestamp)
    data[, id := .I]
    
    cat(sprintf("Data loaded successfully: %d GPS points\n", nrow(data)))
    return(data)
    
  }, error = function(e) {
    cat(sprintf("Data loading failed: %s\n", e$message))
    return(data.table())
  })
}

# ============ Calculate Distances ============
calc_distances_vectorized <- function(lon1, lat1, lons, lats) {
  R <- 6371.0
  deg_to_rad <- pi / 180
  
  lat1_rad <- lat1 * deg_to_rad
  lats_rad <- lats * deg_to_rad
  dlat <- (lats - lat1) * deg_to_rad
  dlon <- (lons - lon1) * deg_to_rad
  
  a <- sin(dlat/2)^2 + cos(lat1_rad) * cos(lats_rad) * sin(dlon/2)^2
  c <- 2 * atan2(sqrt(a), sqrt(1-a))
  
  return(R * c)
}

# ============ T-DBSCAN No Overlap ============
tdbscan_no_overlap <- function(data, eps, max_interval_hours, min_stay_hours, verbose = FALSE) {
  n <- nrow(data)
  
  if (n == 0) {
    return(list(clusters = list(), noise = integer(0), labels = integer(0)))
  }
  
  if (verbose) {
    cat(sprintf("T-DBSCAN No Overlap: %d points\n", n))
    cat(sprintf("Parameters: eps=%g, maxInterval=%g hours, minStay=%g hours\n", 
                eps, max_interval_hours, min_stay_hours))
  }
  
  labels <- rep(0L, n)
  visited <- rep(FALSE, n)
  cluster_id <- 0L
  
  time_order <- order(data$timestamp)
  
  if (verbose) {
    pb <- txtProgressBar(0, n, style = 3)
  }
  
  for (idx in 1:n) {
    i <- time_order[idx]
    
    if (visited[i]) {
      if (verbose && idx %% 500 == 0) setTxtProgressBar(pb, idx)
      next
    }
    
    visited[i] <- TRUE
    
    if (labels[i] != 0) {
      if (verbose && idx %% 500 == 0) setTxtProgressBar(pb, idx)
      next
    }
    
    target_point <- data[i]
    distances <- calc_distances_vectorized(
      target_point$longitude, target_point$latitude,
      data$longitude, data$latitude
    )
    spatial_neighbors <- which(distances <= eps)
    
    if (length(spatial_neighbors) <= 1) {
      labels[i] <- -1L
      if (verbose && idx %% 500 == 0) setTxtProgressBar(pb, idx)
      next
    }
    
    neighbor_times <- data$timestamp[spatial_neighbors]
    time_order_neighbors <- order(neighbor_times)
    sorted_neighbors <- spatial_neighbors[time_order_neighbors]
    sorted_times <- neighbor_times[time_order_neighbors]
    
    temporal_neighbors <- sorted_neighbors[1]
    
    if (length(sorted_neighbors) > 1) {
      for (j in 2:length(sorted_neighbors)) {
        time_gap <- as.numeric(sorted_times[j] - sorted_times[j-1], units = "hours")
        if (time_gap <= max_interval_hours) {
          temporal_neighbors <- c(temporal_neighbors, sorted_neighbors[j])
        } else {
          break
        }
      }
    }
    
    if (length(temporal_neighbors) < 2) {
      labels[i] <- -1L
      if (verbose && idx %% 500 == 0) setTxtProgressBar(pb, idx)
      next
    }
    
    temporal_times <- data$timestamp[temporal_neighbors]
    time_span_hours <- as.numeric(max(temporal_times) - min(temporal_times), units = "hours")
    
    if (time_span_hours < min_stay_hours) {
      labels[i] <- -1L
      if (verbose && idx %% 500 == 0) setTxtProgressBar(pb, idx)
      next
    }
    
    existing_labels <- labels[temporal_neighbors]
    existing_clusters <- unique(existing_labels[existing_labels > 0])
    
    if (length(existing_clusters) > 0) {
      target_cluster <- existing_clusters[1]
      
      existing_cluster_points <- which(labels == target_cluster)
      if (length(existing_cluster_points) > 0) {
        existing_times <- data$timestamp[existing_cluster_points]
        new_times <- data$timestamp[temporal_neighbors]
        
        all_times <- c(existing_times, new_times)
        time_span_total <- as.numeric(max(all_times) - min(all_times), units = "hours")
        
        if (time_span_total > max_interval_hours * 100) {
          cluster_id <- cluster_id + 1L
          current_cluster_id <- cluster_id
          unassigned <- temporal_neighbors[labels[temporal_neighbors] == 0]
          labels[unassigned] <- current_cluster_id
          
          if (verbose) {
            cat(sprintf("\nCreating new cluster %d (time span too large: %.1f days)\n", 
                        current_cluster_id, time_span_total/24))
          }
        } else {
          current_cluster_id <- target_cluster
          unassigned <- temporal_neighbors[labels[temporal_neighbors] == 0]
          if (length(unassigned) > 0) {
            labels[unassigned] <- current_cluster_id
          }
        }
      } else {
        cluster_id <- cluster_id + 1L
        current_cluster_id <- cluster_id
        unassigned <- temporal_neighbors[labels[temporal_neighbors] == 0]
        labels[unassigned] <- current_cluster_id
      }
    } else {
      cluster_id <- cluster_id + 1L
      current_cluster_id <- cluster_id
      
      unassigned <- temporal_neighbors[labels[temporal_neighbors] == 0]
      labels[unassigned] <- current_cluster_id
      
      if (verbose) {
        cat(sprintf("\nCreating cluster %d: %d points\n", current_cluster_id, length(unassigned)))
      }
    }
    
    # Density expansion
    expansion_queue <- temporal_neighbors[
      !visited[temporal_neighbors] & 
        labels[temporal_neighbors] == current_cluster_id
    ]
    
    max_expansions <- 3
    expansion_count <- 0
    
    while (length(expansion_queue) > 0 && expansion_count < max_expansions) {
      expansion_count <- expansion_count + 1
      current_point <- expansion_queue[1]
      expansion_queue <- expansion_queue[-1]
      
      if (visited[current_point] || labels[current_point] != current_cluster_id) next
      visited[current_point] <- TRUE
      
      exp_distances <- calc_distances_vectorized(
        data$longitude[current_point], data$latitude[current_point],
        data$longitude, data$latitude
      )
      exp_spatial <- which(exp_distances <= eps)
      
      if (length(exp_spatial) <= 1) next
      
      exp_times <- data$timestamp[exp_spatial]
      exp_time_order <- order(exp_times)
      exp_sorted_neighbors <- exp_spatial[exp_time_order]
      exp_sorted_times <- exp_times[exp_time_order]
      
      exp_temporal <- exp_sorted_neighbors[1]
      
      if (length(exp_sorted_neighbors) > 1) {
        for (k in 2:length(exp_sorted_neighbors)) {
          time_gap <- as.numeric(exp_sorted_times[k] - exp_sorted_times[k-1], units = "hours")
          if (time_gap <= max_interval_hours) {
            exp_temporal <- c(exp_temporal, exp_sorted_neighbors[k])
          } else {
            break
          }
        }
      }
      
      if (length(exp_temporal) >= 2) {
        exp_time_span <- as.numeric(
          max(data$timestamp[exp_temporal]) - min(data$timestamp[exp_temporal]), 
          units = "hours"
        )
        
        if (exp_time_span >= min_stay_hours) {
          for (new_point in exp_temporal) {
            if (labels[new_point] == 0) {
              new_point_time <- data$timestamp[new_point]
              
              time_compatible <- TRUE
              if (cluster_id > 1) {
                for (other_cluster in 1:cluster_id) {
                  if (other_cluster == current_cluster_id) next
                  other_points <- which(labels == other_cluster)
                  if (length(other_points) > 0) {
                    other_times <- data$timestamp[other_points]
                    if (new_point_time >= min(other_times) && new_point_time <= max(other_times)) {
                      time_compatible <- FALSE
                      break
                    }
                  }
                }
              }
              
              if (time_compatible) {
                labels[new_point] <- current_cluster_id
                if (!visited[new_point]) {
                  expansion_queue <- c(expansion_queue, new_point)
                }
              }
            }
          }
        }
      }
    }
    
    if (verbose && idx %% 500 == 0) setTxtProgressBar(pb, idx)
  }
  
  if (verbose) close(pb)
  
  # Mark unassigned points as noise
  labels[labels == 0] <- -1L
  
  # Extract final clusters
  final_clusters <- list()
  final_used_clusters <- unique(labels[labels > 0])
  
  for (cid in final_used_clusters) {
    cluster_points <- which(labels == cid)
    if (length(cluster_points) > 0) {
      final_clusters[[length(final_clusters) + 1]] <- cluster_points
    }
  }
  
  noise_points <- which(labels == -1L)
  
  if (verbose) {
    cat(sprintf("\nClustering complete: %d clusters, %d noise points\n", 
                length(final_clusters), length(noise_points)))
  }
  
  return(list(
    clusters = final_clusters,
    noise = noise_points,
    labels = labels
  ))
}

# ============ Extract Stopovers ============
extract_stopovers_with_validation <- function(result, data, min_stay_hours, verbose = FALSE) {
  if (length(result$clusters) == 0) {
    return(data.table())
  }
  
  if (verbose) {
    cat(sprintf("Extracting stopovers (min stay time: %g hours)\n", min_stay_hours))
  }
  
  valid_stopovers <- data.table()
  
  for (i in seq_along(result$clusters)) {
    points <- result$clusters[[i]]
    cluster_data <- data[points]
    setorder(cluster_data, timestamp)
    
    center_lat <- mean(cluster_data$latitude)
    center_lon <- mean(cluster_data$longitude)
    start_time <- min(cluster_data$timestamp)
    end_time <- max(cluster_data$timestamp)
    duration_hours <- as.numeric(end_time - start_time, units = "hours")
    n_points <- nrow(cluster_data)
    
    if (duration_hours < min_stay_hours || n_points < 2) {
      if (verbose) {
        cat(sprintf("Skipping cluster %d: %.1fh < %gh or %d points < 2\n", 
                    i, duration_hours, min_stay_hours, n_points))
      }
      next
    }
    
    distances <- calc_distances_vectorized(center_lon, center_lat, 
                                           cluster_data$longitude, cluster_data$latitude)
    spatial_spread <- max(distances)
    
    if (n_points > 1) {
      time_diffs_hours <- as.numeric(diff(cluster_data$timestamp), units = "hours")
      max_gap_hours <- max(time_diffs_hours)
      avg_gap_hours <- mean(time_diffs_hours)
    } else {
      max_gap_hours <- 0
      avg_gap_hours <- 0
    }
    
    stopover <- data.table(
      stopover_id = nrow(valid_stopovers) + 1,
      n_points = n_points,
      duration_hours = round(duration_hours, 2),
      duration_days = round(duration_hours / 24, 2),
      center_lat = round(center_lat, 6),
      center_lon = round(center_lon, 6),
      spatial_spread_km = round(spatial_spread, 2),
      max_gap_hours = round(max_gap_hours, 2),
      avg_gap_hours = round(avg_gap_hours, 2),
      start_time = start_time,
      end_time = end_time
    )
    
    valid_stopovers <- rbind(valid_stopovers, stopover)
    
    if (verbose) {
      cat(sprintf("Stopover %d: %d points, %.1f days (%s - %s)\n", 
                  nrow(valid_stopovers), n_points, duration_hours/24,
                  format(start_time, "%m-%d"), format(end_time, "%m-%d")))
    }
  }
  
  if (nrow(valid_stopovers) > 1) {
    setorder(valid_stopovers, start_time)
    overlap_found <- FALSE
    
    for (i in 1:(nrow(valid_stopovers)-1)) {
      if (valid_stopovers$end_time[i] >= valid_stopovers$start_time[i+1]) {
        overlap_found <- TRUE
        if (verbose) {
          cat(sprintf("Overlap detected: stopover %d and %d require manual inspection\n", i, i+1))
        }
      }
    }
    
    if (!overlap_found && verbose) {
      cat("Time overlap validation passed\n")
    }
  }
  
  return(valid_stopovers)
}

# ============ Analyze Single File ============
analyze_single_with_param_set <- function(csv_file, config, param_set_name, verbose = FALSE) {
  bird_id <- tools::file_path_sans_ext(basename(csv_file))
  
  if (verbose) {
    cat(sprintf("=== Parameter Set %s Analysis ===\n", param_set_name))
    cat(sprintf("File: %s\n", basename(csv_file)))
  }
  
  start_time <- Sys.time()
  
  data <- load_data_stable(csv_file)
  
  if (nrow(data) == 0) {
    if (verbose) cat("No valid data\n")
    return(data.table())
  }
  
  result <- tdbscan_no_overlap(data, config$eps, config$maxIntervalTime, config$minStayTime, verbose)
  
  stopovers <- extract_stopovers_with_validation(result, data, config$minStayTime, verbose)
  
  elapsed_time <- as.numeric(Sys.time() - start_time, units = "secs")
  
  if (verbose) {
    cat(sprintf("Processing complete: %.2f seconds\n", elapsed_time))
    cat(sprintf("Found %d stopovers\n", nrow(stopovers)))
  }
  
  if (nrow(stopovers) > 0) {
    stopovers[, `:=`(
      bird_id = bird_id,
      eps_km = config$eps,
      maxIntervalTime_hours = config$maxIntervalTime,
      minStayTime_hours = config$minStayTime,
      param_set = param_set_name
    )]
  }
  
  return(stopovers)
}

# ============ Process Parameter Set ============
process_parameter_set <- function(param_df, input_folder, output_folder, n_cores = 4) {
  param_set_name <- param_df$param_set[1]
  cat(sprintf("\nProcessing parameter set: %s\n", param_set_name))
  cat(sprintf("Number of files: %d\n", nrow(param_df)))
  
  param_output_folder <- file.path(output_folder, param_set_name)
  if (!dir.exists(param_output_folder)) {
    dir.create(param_output_folder, recursive = TRUE)
  }
  
  cl <- makeCluster(n_cores)
  registerDoParallel(cl)
  
  clusterEvalQ(cl, {
    library(data.table)
    library(lubridate)
    library(tools)
  })
  
  clusterExport(cl, c(
    "load_data_stable", "calc_distances_vectorized", "tdbscan_no_overlap",
    "extract_stopovers_with_validation", "analyze_single_with_param_set"
  ))
  
  param_results <- foreach(
    i = 1:nrow(param_df),
    .packages = c("data.table", "lubridate", "tools"),
    .combine = 'list',
    .errorhandling = 'pass'
  ) %dopar% {
    tryCatch({
      file_info <- param_df[i]
      filename <- file_info$filename
      csv_file <- file.path(input_folder, paste0(filename, ".csv"))
      
      if (!file.exists(csv_file)) {
        return(list(
          bird_id = filename,
          param_set = param_set_name,
          status = "file_not_found",
          result = data.table(),
          error = sprintf("File not found: %s", csv_file)
        ))
      }
      
      config <- list(
        eps = as.numeric(file_info$eps),
        maxIntervalTime = as.numeric(file_info$maxIntervalTime),
        minStayTime = as.numeric(file_info$minStayTime)
      )
      
      result <- analyze_single_with_param_set(csv_file, config, param_set_name, verbose = FALSE)
      
      if (nrow(result) > 0) {
        output_file <- file.path(param_output_folder, paste0(filename, "_results.csv"))
        fwrite(result, output_file)
      }
      
      return(list(
        bird_id = filename,
        param_set = param_set_name,
        status = ifelse(nrow(result) > 0, "success", "no_stopovers"),
        result = result,
        n_stopovers = nrow(result),
        error = NA
      ))
      
    }, error = function(e) {
      return(list(
        bird_id = if(exists("filename")) filename else "unknown",
        param_set = param_set_name,
        status = "processing_error",
        result = data.table(),
        n_stopovers = 0,
        error = paste("Error:", as.character(e$message))
      ))
    })
  }
  
  stopCluster(cl)
  
  param_stopovers <- list()
  param_summary <- data.table()
  
  for (result in param_results) {
    if (is.list(result) && !is.null(result$bird_id)) {
      if (nrow(result$result) > 0) {
        param_stopovers[[result$bird_id]] <- result$result
      }
      
      param_summary <- rbind(param_summary, data.table(
        bird_id = result$bird_id,
        param_set = result$param_set,
        status = result$status,
        n_stopovers = ifelse(is.null(result$n_stopovers), 0, result$n_stopovers),
        error_message = ifelse(is.na(result$error), "", result$error)
      ))
    }
  }
  
  if (length(param_stopovers) > 0) {
    all_param_stopovers <- rbindlist(param_stopovers, fill = TRUE)
    summary_file <- file.path(param_output_folder, paste0("ALL_STOPOVERS_", param_set_name, ".csv"))
    fwrite(all_param_stopovers, summary_file)
  } else {
    all_param_stopovers <- data.table()
  }
  
  stats_file <- file.path(param_output_folder, paste0("STATISTICS_", param_set_name, ".csv"))
  fwrite(param_summary, stats_file)
  
  successful_count <- sum(param_summary$status == "success")
  total_stopovers <- sum(param_summary$n_stopovers, na.rm = TRUE)
  
  cat(sprintf("Parameter set %s completed:\n", param_set_name))
  cat(sprintf("  Success: %d/%d files\n", successful_count, nrow(param_summary)))
  cat(sprintf("  Total stopovers: %d\n", total_stopovers))
  
  return(list(
    param_set = param_set_name,
    stopovers = all_param_stopovers,
    summary = param_summary,
    success_count = successful_count,
    total_stopovers = total_stopovers
  ))
}

# ============ Main Analysis Function ============
main_multi_parameter_analysis <- function() {
  overall_start_time <- Sys.time()
  
  cat("=== Multi-Parameter T-DBSCAN Batch Analysis Started ===\n")
  cat(sprintf("Start time: %s\n", format(overall_start_time, "%H:%M:%S")))
  
  param_files <- scan_parameter_files(CONFIG$param_folder)
  
  all_params <- list()
  for (param_file in param_files) {
    param_data <- load_single_parameter_file(param_file)
    if (!is.null(param_data)) {
      all_params[[length(all_params) + 1]] <- param_data
    }
  }
  
  if (length(all_params) == 0) {
    stop("No parameter files successfully loaded")
  }
  
  if (!dir.exists(CONFIG$output_base_folder)) {
    dir.create(CONFIG$output_base_folder, recursive = TRUE)
  }
  
  all_results <- list()
  overall_summary <- data.table()
  
  for (i in seq_along(all_params)) {
    param_df <- all_params[[i]]
    param_set_name <- param_df$param_set[1]
    
    cat(sprintf("\n=== Processing parameter set %d/%d: %s ===\n", i, length(all_params), param_set_name))
    
    result <- process_parameter_set(param_df, CONFIG$input_folder, CONFIG$output_base_folder, CONFIG$n_cores)
    
    all_results[[param_set_name]] <- result
    
    if (nrow(result$summary) > 0) {
      overall_summary <- rbind(overall_summary, result$summary)
    }
  }
  
  overall_end_time <- Sys.time()
  total_time <- as.numeric(overall_end_time - overall_start_time, units = "mins")
  
  cat("\n=== Overall Summary Report ===\n")
  cat(sprintf("Total time: %.1f minutes\n", total_time))
  cat(sprintf("Parameter sets processed: %d\n", length(all_results)))
  
  param_set_stats <- data.table()
  total_files <- 0
  total_success <- 0
  total_stopovers <- 0
  
  for (result in all_results) {
    files_count <- nrow(result$summary)
    success_count <- result$success_count
    stopovers_count <- result$total_stopovers
    
    total_files <- total_files + files_count
    total_success <- total_success + success_count
    total_stopovers <- total_stopovers + stopovers_count
    
    param_set_stats <- rbind(param_set_stats, data.table(
      param_set = result$param_set,
      files_processed = files_count,
      successful_files = success_count,
      success_rate = round(success_count / files_count * 100, 1),
      total_stopovers = stopovers_count,
      avg_stopovers_per_file = round(stopovers_count / success_count, 2)
    ))
    
    cat(sprintf("Parameter set %s: %d/%d files successful, %d stopovers\n", 
                result$param_set, success_count, files_count, stopovers_count))
  }
  
  cat(sprintf("\nTotal: %d/%d files successful (%.1f%%), %d stopovers\n", 
              total_success, total_files, total_success/total_files*100, total_stopovers))
  
  overall_stats_file <- file.path(CONFIG$output_base_folder, "OVERALL_PARAMETER_STATISTICS.csv")
  fwrite(param_set_stats, overall_stats_file)
  
  detailed_stats_file <- file.path(CONFIG$output_base_folder, "DETAILED_PROCESSING_STATISTICS.csv")
  fwrite(overall_summary, detailed_stats_file)
  
  cat("\nMerging all parameter set stopover data...\n")
  
  all_combined_stopovers <- data.table()
  for (result in all_results) {
    if (nrow(result$stopovers) > 0) {
      all_combined_stopovers <- rbind(all_combined_stopovers, result$stopovers, fill = TRUE)
    }
  }
  
  if (nrow(all_combined_stopovers) > 0) {
    combined_file <- file.path(CONFIG$output_base_folder, "ALL_PARAMETERS_COMBINED_STOPOVERS.csv")
    fwrite(all_combined_stopovers, combined_file)
    cat(sprintf("Combined file saved: %s\n", basename(combined_file)))
    
    param_comparison <- all_combined_stopovers[, .(
      files_count = length(unique(bird_id)),
      stopovers_count = .N,
      avg_duration_days = round(mean(duration_days), 2),
      avg_spatial_spread_km = round(mean(spatial_spread_km), 2),
      eps_km = first(eps_km),
      maxIntervalTime_hours = first(maxIntervalTime_hours),
      minStayTime_hours = first(minStayTime_hours)
    ), by = param_set]
    
    comparison_file <- file.path(CONFIG$output_base_folder, "PARAMETER_COMPARISON.csv")
    fwrite(param_comparison, comparison_file)
    cat(sprintf("Parameter comparison file saved: %s\n", basename(comparison_file)))
  }
  
  cat("\n=== Multi-Parameter Analysis Complete ===\n")
  cat(sprintf("Output directory: %s\n", CONFIG$output_base_folder))
  
  return(list(
    param_set_results = all_results,
    overall_summary = overall_summary,
    param_set_stats = param_set_stats,
    combined_stopovers = all_combined_stopovers,
    processing_time_minutes = total_time
  ))
}

# ============ Test Single Parameter Set ============
test_single_parameter_set <- function(param_file, test_files = 3) {
  cat("=== Testing Single Parameter Set ===\n")
  cat(sprintf("Parameter file: %s\n", basename(param_file)))
  
  param_data <- load_single_parameter_file(param_file)
  if (is.null(param_data)) {
    cat("Parameter file loading failed\n")
    return(NULL)
  }
  
  test_params <- param_data[1:min(test_files, nrow(param_data))]
  param_set_name <- paste0("TEST_", param_data$param_set[1])
  test_params[, param_set := param_set_name]
  
  test_output <- file.path(CONFIG$output_base_folder, "TEST")
  if (!dir.exists(test_output)) {
    dir.create(test_output, recursive = TRUE)
  }
  
  cat(sprintf("Testing %d files...\n", nrow(test_params)))
  
  result <- process_parameter_set(test_params, CONFIG$input_folder, test_output, min(2, CONFIG$n_cores))
  
  cat("\nTest results:\n")
  cat(sprintf("Success: %d/%d\n", result$success_count, nrow(test_params)))
  cat(sprintf("Stopovers: %d\n", result$total_stopovers))
  
  return(result)
}