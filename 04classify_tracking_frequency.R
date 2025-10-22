# CSV Time Interval Analysis and File Classification Script
# Analyzes timestamp intervals in CSV files and classifies them based on 
# percentage of intervals ¡Ü 1 day

library(readr)
library(dplyr)
library(lubridate)

# Main function: analyze and classify CSV files
analyze_and_classify_csvs <- function(input_folder, output_frequent, output_sparse, threshold = 0.8) {
  
  # Create output folders
  if (!dir.exists(output_frequent)) dir.create(output_frequent, recursive = TRUE)
  if (!dir.exists(output_sparse)) dir.create(output_sparse, recursive = TRUE)
  
  # Get all CSV files
  csv_files <- list.files(input_folder, pattern = "\\.csv$", full.names = TRUE)
  
  if (length(csv_files) == 0) {
    cat("No CSV files found in the specified folder\n")
    return()
  }
  
  cat(sprintf("Found %d CSV files\n", length(csv_files)))
  
  # Store analysis results
  results <- data.frame(
    file = character(),
    total_points = integer(),
    monitoring_days = numeric(),
    total_intervals = integer(),
    intervals_le_one_day = integer(),
    intervals_gt_one_day = integer(),
    percentage_le_one_day = numeric(),
    min_interval_days = numeric(),
    max_interval_days = numeric(),
    avg_interval_days = numeric(),
    start_date = as.Date(character()),
    end_date = as.Date(character()),
    classification = character(),
    stringsAsFactors = FALSE
  )
  
  # Analyze each CSV file
  for (file_path in csv_files) {
    cat(sprintf("\nProcessing: %s\n", basename(file_path)))
    
    tryCatch({
      # Read CSV file
      data <- read_csv(file_path, show_col_types = FALSE)
      
      # Find timestamp column
      timestamp_col <- find_timestamp_column(data)
      
      if (is.null(timestamp_col)) {
        cat("  Warning: timestamp column not found, skipping\n")
        next
      }
      
      # Parse timestamps
      timestamps <- parse_timestamps(data[[timestamp_col]])
      valid_timestamps <- timestamps[!is.na(timestamps)]
      
      if (length(valid_timestamps) < 2) {
        cat("  Warning: less than 2 valid timestamps, skipping\n")
        next
      }
      
      # Sort by time
      valid_timestamps <- sort(valid_timestamps)
      
      # Analyze
      file_result <- analyze_overall(valid_timestamps, basename(file_path))
      results <- rbind(results, file_result)
      
      # Classify file
      overall_percentage <- file_result$percentage_le_one_day
      if (overall_percentage >= threshold) {
        dest_folder <- output_frequent
        cat(sprintf("  Classification: Frequent (%.1f%% >= %.0f%%)\n", 
                    overall_percentage * 100, threshold * 100))
      } else {
        dest_folder <- output_sparse
        cat(sprintf("  Classification: Sparse (%.1f%% < %.0f%%)\n", 
                    overall_percentage * 100, threshold * 100))
      }
      
      # Copy file
      dest_path <- file.path(dest_folder, basename(file_path))
      file.copy(file_path, dest_path, overwrite = TRUE)
      cat(sprintf("  Copied to: %s\n", dest_path))
      
    }, error = function(e) {
      cat(sprintf("  Error: %s\n", e$message))
    })
  }
  
  # Print summary
  cat("\n", paste(rep("=", 60), collapse=""), "\n")
  cat("Processing Summary:\n")
  cat(paste(rep("=", 60), collapse=""), "\n")
  print(results)
  
  # Classification statistics
  frequent_files <- results[results$percentage_le_one_day >= threshold, ]
  sparse_files <- results[results$percentage_le_one_day < threshold, ]
  
  cat(sprintf("\nClassification Statistics:\n"))
  cat(sprintf("- Frequent tracking (>= %.0f%%): %d files\n", threshold * 100, nrow(frequent_files)))
  cat(sprintf("- Sparse tracking (< %.0f%%): %d files\n", threshold * 100, nrow(sparse_files)))
  
  if (nrow(frequent_files) > 0) {
    cat("\nFrequent tracking files details:\n")
    cat(sprintf("- Average monitoring days: %.1f days\n", mean(frequent_files$monitoring_days)))
    cat(sprintf("- Average data points: %.0f\n", mean(frequent_files$total_points)))
    cat(sprintf("- Average percentage <= 1 day: %.1f%%\n", mean(frequent_files$percentage_le_one_day) * 100))
  }
  
  return(results)
}

# Overall analysis function
analyze_overall <- function(valid_timestamps, filename) {
  
  # Calculate basic info
  start_date <- as.Date(min(valid_timestamps))
  end_date <- as.Date(max(valid_timestamps))
  monitoring_days <- as.numeric(end_date - start_date)
  total_points <- length(valid_timestamps)
  
  # Calculate time intervals
  intervals_days <- as.numeric(diff(valid_timestamps), units = "days")
  
  # Count intervals <= 1 day and > 1 day
  intervals_le_one_day <- sum(intervals_days <= 1)
  intervals_gt_one_day <- sum(intervals_days > 1)
  total_intervals <- length(intervals_days)
  percentage_le_one_day <- intervals_le_one_day / total_intervals
  
  cat(sprintf("  Monitoring period: %s to %s (%d days)\n", start_date, end_date, monitoring_days))
  cat(sprintf("  Total intervals: %d\n", total_intervals))
  cat(sprintf("  Intervals <= 1 day: %d (%.1f%%)\n", intervals_le_one_day, percentage_le_one_day * 100))
  cat(sprintf("  Interval range: %.2f - %.2f days (avg: %.2f days)\n", 
              min(intervals_days), max(intervals_days), mean(intervals_days)))
  
  result <- data.frame(
    file = filename,
    total_points = total_points,
    monitoring_days = round(monitoring_days, 1),
    total_intervals = total_intervals,
    intervals_le_one_day = intervals_le_one_day,
    intervals_gt_one_day = intervals_gt_one_day,
    percentage_le_one_day = round(percentage_le_one_day, 4),
    min_interval_days = round(min(intervals_days), 2),
    max_interval_days = round(max(intervals_days), 2),
    avg_interval_days = round(mean(intervals_days), 2),
    start_date = start_date,
    end_date = end_date,
    classification = ifelse(percentage_le_one_day >= 0.8, "Frequent", "Sparse"),
    stringsAsFactors = FALSE
  )
  
  return(result)
}

# Find timestamp column
find_timestamp_column <- function(data) {
  possible_names <- c("timestamp", "time", "datetime", "date")
  
  for (name in possible_names) {
    if (name %in% names(data)) {
      return(name)
    }
  }
  
  for (name in possible_names) {
    matching_cols <- names(data)[grepl(name, names(data), ignore.case = TRUE)]
    if (length(matching_cols) > 0) {
      return(matching_cols[1])
    }
  }
  
  return(NULL)
}

# Parse timestamps
parse_timestamps <- function(timestamp_col) {
  if (inherits(timestamp_col, c("POSIXct", "POSIXt", "Date"))) {
    return(as.POSIXct(timestamp_col))
  }
  
  # Try common formats
  formats <- c(
    "%Y-%m-%d %H:%M:%S",
    "%Y/%m/%d %H:%M:%S",
    "%Y-%m-%d",
    "%Y/%m/%d"
  )
  
  for (fmt in formats) {
    parsed <- as.POSIXct(timestamp_col, format = fmt, tz = "UTC")
    if (sum(!is.na(parsed)) > length(parsed) * 0.7) {
      return(parsed)
    }
  }
  
  # Try lubridate auto-parsing
  parsed <- ymd_hms(timestamp_col, quiet = TRUE)
  if (sum(!is.na(parsed)) == 0) parsed <- ymd(timestamp_col, quiet = TRUE)
  if (sum(!is.na(parsed)) == 0) parsed <- dmy_hms(timestamp_col, quiet = TRUE)
  
  return(parsed)
}

#====================================================================
# Configuration
#====================================================================

# Set folder paths
input_folder <- "D:/MJ/birddata/land_filtered"
output_frequent <- "D:/MJ/birddata/frequent_tracking"  # >= 80% intervals <= 1 day
output_sparse <- "D:/MJ/birddata/sparse_tracking"      # < 80% intervals <= 1 day

# Analysis parameters
threshold <- 0.8  # 80% threshold

#====================================================================
# Execute Analysis
#====================================================================

cat("CSV Time Interval Analysis Tool\n")
cat("================================\n")
cat(sprintf("Input folder: %s\n", input_folder))
cat(sprintf("Frequent tracking output: %s\n", output_frequent))
cat(sprintf("Sparse tracking output: %s\n", output_sparse))
cat(sprintf("Threshold: %.0f%% (intervals <= 1 day)\n", threshold * 100))
cat("================================\n\n")

# Check if input folder exists
if (!dir.exists(input_folder)) {
  cat("Error: Input folder does not exist\n")
  cat("Current path:", input_folder, "\n")
} else {
  # Run analysis
  cat("Starting analysis...\n")
  results <- analyze_and_classify_csvs(input_folder, output_frequent, output_sparse, threshold)
  
  cat("\nAnalysis completed!\n")
  
  # Save results to CSV
  result_file <- file.path(dirname(output_frequent), "interval_analysis_results.csv")
  write_csv(results, result_file)
  cat(sprintf("Detailed results saved to: %s\n", result_file))
}