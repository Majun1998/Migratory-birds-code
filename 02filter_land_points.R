library(tools)
library(sf)
library(dplyr)
library(readr)
library(lubridate)
library(fs)
library(parallel)
library(foreach)
library(doParallel)
library(pbapply)

# Set folder paths
root_dir <- "D:/MJ/birddata/raw"
output_dir <- "D:/MJ/birddata/land_only"
skipped_dir <- "D:/MJ/birddata/skipped"
shapefile_path <- "D:/MJ/birddata/province/provincefinal.shp"

# Create output directories
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

if (!dir.exists(skipped_dir)) {
  dir.create(skipped_dir, recursive = TRUE)
}

# Load land boundary data
cat("Loading land boundary data...\n")
provinces <- st_read(shapefile_path, quiet = TRUE)
provinces_valid <- st_make_valid(provinces)

# Get all CSV files
csv_files <- list.files(path = root_dir, pattern = "\\.csv$", recursive = TRUE, full.names = TRUE)
total_files <- length(csv_files)

cat(sprintf("Found %d CSV files\n", total_files))

# Setup parallel processing
n_cores <- min(detectCores() - 1, 8)
cat(sprintf("Using %d CPU cores for parallel processing\n", n_cores))

cl <- makeCluster(n_cores)
registerDoParallel(cl)

# Export libraries to each core
clusterEvalQ(cl, {
  library(sf)
  library(dplyr)
  library(readr)
  library(tools)
  library(fs)
})

# Export variables to each core
clusterExport(cl, c("provinces_valid", "output_dir", "skipped_dir"))

# Define function to process single file
process_file <- function(csv_file, provinces_valid, output_dir, skipped_dir) {
  tryCatch({
    # Read data
    data <- read_csv(csv_file, show_col_types = FALSE)
    
    if (nrow(data) == 0) {
      file_copy(csv_file, file.path(skipped_dir, basename(csv_file)), overwrite = TRUE)
      return(list(status = "skipped", reason = "empty file", file = basename(csv_file)))
    }
    
    # Data cleaning
    original_rows <- nrow(data)
    data_clean <- data %>%
      filter(
        !is.na(timestamp),
        !is.na(location.long),
        !is.na(location.lat)
      ) %>%
      mutate(
        location.long = as.numeric(location.long),
        location.lat = as.numeric(location.lat)
      ) %>%
      filter(
        !is.na(location.long),
        !is.na(location.lat),
        location.long >= -180 & location.long <= 180,
        location.lat >= -90 & location.lat <= 90
      )
    
    if (nrow(data_clean) == 0) {
      file_copy(csv_file, file.path(skipped_dir, basename(csv_file)), overwrite = TRUE)
      return(list(status = "skipped", reason = "no valid coordinates", file = basename(csv_file)))
    }
    
    # Convert to sf object
    data_sf <- st_as_sf(data_clean, coords = c("location.long", "location.lat"), crs = st_crs(provinces_valid))
    
    # Re-add coordinate columns
    coords <- st_coordinates(data_sf)
    data_sf$location.long <- coords[, 1]
    data_sf$location.lat <- coords[, 2]
    
    # Spatial join to filter land points
    data_land <- st_join(data_sf, provinces_valid, join = st_within)
    data_land <- data_land[!is.na(data_land$NAME_1), ]
    
    if (nrow(data_land) == 0) {
      file_copy(csv_file, file.path(skipped_dir, basename(csv_file)), overwrite = TRUE)
      return(list(status = "skipped", reason = "no land points", file = basename(csv_file)))
    }
    
    # Remove geometry column
    data_final <- st_drop_geometry(data_land)
    
    # Save output file
    base_filename <- tools::file_path_sans_ext(basename(csv_file))
    output_filename <- file.path(output_dir, paste0(base_filename, "_land_only.csv"))
    write_csv(data_final, output_filename)
    
    return(list(
      status = "success", 
      file = basename(csv_file),
      original_rows = original_rows,
      final_rows = nrow(data_final),
      retention_rate = round(nrow(data_final) / original_rows * 100, 1)
    ))
    
  }, error = function(e) {
    file_copy(csv_file, file.path(skipped_dir, basename(csv_file)), overwrite = TRUE)
    return(list(status = "error", reason = as.character(e), file = basename(csv_file)))
  })
}

# Export function to each core
clusterExport(cl, "process_file")

# Start parallel processing
cat("Starting parallel processing...\n")
start_time <- Sys.time()

# Process all files with progress bar
results <- pblapply(csv_files, function(csv_file) {
  process_file(csv_file, provinces_valid, output_dir, skipped_dir)
}, cl = cl)

end_time <- Sys.time()
total_time <- as.numeric(difftime(end_time, start_time, units = "secs"))

# Stop parallel cluster
stopCluster(cl)

# Summary statistics
success_count <- sum(sapply(results, function(x) x$status == "success"))
skipped_count <- sum(sapply(results, function(x) x$status == "skipped"))
error_count <- sum(sapply(results, function(x) x$status == "error"))

cat("\n=====================================\n")
cat("Processing completed!\n")
cat(sprintf("Total files: %d\n", total_files))
cat(sprintf("Successfully processed: %d\n", success_count))
cat(sprintf("Skipped files: %d\n", skipped_count))
cat(sprintf("Error files: %d\n", error_count))
cat(sprintf("Total time: %.2f seconds\n", total_time))
cat(sprintf("Average per file: %.2f seconds\n", total_time / total_files))

# Show successfully processed files
if (success_count > 0) {
  cat("\nSuccessfully processed files:\n")
  for (result in results) {
    if (result$status == "success") {
      cat(sprintf("  %s: %d -> %d rows (retention: %s%%)\n", 
                  result$file, result$original_rows, result$final_rows, result$retention_rate))
    }
  }
}

# Show skipped files
if (skipped_count > 0) {
  cat("\nSkipped files:\n")
  for (result in results) {
    if (result$status == "skipped") {
      cat(sprintf("  %s: %s\n", result$file, result$reason))
    }
  }
}