# Load required packages
library(dplyr)
library(lubridate)
library(readr)
library(parallel)

# Set input and output paths
input_folder <- "D:/MJ/birddata/land_filtered"
output_folder <- "D:/MJ/birddata/downsampled"

# Define GPS data downsampling function
downsample_gps <- function(file_path, out_path = NULL, interval = 60, time_col = "timestamp") {
  # Read CSV file
  data <- read_csv(file_path, show_col_types = FALSE)
  
  # Check if timestamp column exists
  if (!time_col %in% colnames(data)) {
    stop(paste("Error: timestamp column not found:", time_col))
  }
  
  cat(paste("Original rows:", nrow(data), "\n"))
  
  # Convert timestamp to datetime format
  cat("Converting timestamp...\n")
  
  data$time <- tryCatch({
    ymd_hms(data[[time_col]])
  }, error = function(e) {
    tryCatch({
      as.POSIXct(data[[time_col]], format = "%Y-%m-%d %H:%M:%S")
    }, error = function(e2) {
      as.POSIXct(data[[time_col]])
    })
  })
  
  # Remove rows with failed timestamp conversion
  if (sum(is.na(data$time)) > 0) {
    warning(paste(sum(is.na(data$time)), "timestamps failed to convert"))
    data <- data[!is.na(data$time), ]
  }
  
  # Sort data by time
  data <- data[order(data$time), ]
  
  # Calculate time groups
  start_time <- min(data$time)
  data$group <- floor(as.numeric(difftime(data$time, start_time, units = "mins")) / interval)
  
  # Select first point in each time group
  downsampled <- data %>%
    group_by(group) %>%
    slice_head(n = 1) %>%
    ungroup() %>%
    select(-group, -time)
  
  # Output statistics
  cat(paste("Downsampled rows:", nrow(downsampled), "\n"))
  compression_rate <- round((1 - nrow(downsampled) / nrow(data)) * 100, 2)
  cat(paste("Compression rate:", compression_rate, "%\n"))
  
  # Generate output filename
  if (is.null(out_path)) {
    file_name <- tools::file_path_sans_ext(basename(file_path))
    out_path <- paste0(file_name, "_downsampled_", interval, "min.csv")
  }
  
  # Save downsampled data
  write_csv(downsampled, out_path)
  cat(paste("Saved to:", out_path, "\n"))
  
  return(downsampled)
}

# Define batch processing function
batch_process <- function(input_dir, output_dir = NULL, pattern = "\\.csv$", 
                          interval = 60, time_col = "timestamp", 
                          use_parallel = FALSE, cores = NULL) {
  
  # Get all CSV files
  files <- list.files(input_dir, pattern = pattern, full.names = TRUE)
  
  if (length(files) == 0) {
    stop("No CSV files found in the specified folder")
  }
  
  # Create output folder
  if (is.null(output_dir)) {
    output_dir <- file.path(input_dir, "downsampled")
  }
  
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  cat(paste("Found", length(files), "CSV files\n"))
  
  if (use_parallel && length(files) > 2) {
    # Parallel processing
    if (is.null(cores)) {
      cores <- min(detectCores() - 1, length(files))
    }
    
    cat(paste("Using", cores, "cores for parallel processing\n"))
    
    # Create processing function
    process_file <- function(file_info) {
      file_path <- file_info$file
      output_path <- file_info$output
      interval_val <- file_info$interval
      time_col_val <- file_info$time_col
      
      library(dplyr)
      library(lubridate)
      library(readr)
      
      downsample_local <- function(file_path, out_path, interval, time_col) {
        data <- read_csv(file_path, show_col_types = FALSE)
        
        if (!time_col %in% colnames(data)) {
          stop(paste("Error: timestamp column not found:", time_col))
        }
        
        data$time <- tryCatch({
          ymd_hms(data[[time_col]])
        }, error = function(e) {
          tryCatch({
            as.POSIXct(data[[time_col]], format = "%Y-%m-%d %H:%M:%S")
          }, error = function(e2) {
            as.POSIXct(data[[time_col]])
          })
        })
        
        data <- data[!is.na(data$time), ]
        data <- data[order(data$time), ]
        
        start_time <- min(data$time)
        data$group <- floor(as.numeric(difftime(data$time, start_time, units = "mins")) / interval)
        
        downsampled <- data %>%
          group_by(group) %>%
          slice_head(n = 1) %>%
          ungroup() %>%
          select(-group, -time)
        
        write_csv(downsampled, out_path)
        return(nrow(downsampled))
      }
      
      try({
        result <- downsample_local(file_path, output_path, interval_val, time_col_val)
        return(list(file = basename(file_path), rows = result, success = TRUE))
      }, silent = TRUE)
      
      return(list(file = basename(file_path), rows = 0, success = FALSE))
    }
    
    # Prepare file info list
    file_info_list <- lapply(files, function(f) {
      list(
        file = f,
        output = file.path(output_dir, paste0(tools::file_path_sans_ext(basename(f)), 
                                              "_downsampled_", interval, "min.csv")),
        interval = interval,
        time_col = time_col
      )
    })
    
    # Parallel processing
    cl <- makeCluster(cores)
    results <- parLapply(cl, file_info_list, process_file)
    stopCluster(cl)
    
    successful <- sum(sapply(results, function(r) r$success))
    cat(paste("\nParallel processing completed! Successfully processed", successful, 
              "files out of", length(files), "\n"))
    
  } else {
    # Sequential processing
    cat("Using sequential processing mode\n")
    for (i in seq_along(files)) {
      cat(paste("\nProcessing file", i, "/", length(files), ":", basename(files[i]), "\n"))
      
      out_file <- file.path(output_dir, paste0(tools::file_path_sans_ext(basename(files[i])), 
                                               "_downsampled_", interval, "min.csv"))
      
      try({
        downsample_gps(files[i], out_file, interval, time_col)
      }, silent = FALSE)
    }
    cat("\nSequential processing completed!\n")
  }
}

# Run batch processing (sequential mode for stability)
cat("Starting batch processing...\n\n")
batch_process(input_folder, output_folder, use_parallel = FALSE)

# For parallel processing (when you have many files), use:
# batch_process(input_folder, output_folder, use_parallel = TRUE, cores = 8)

cat("\n", paste(rep("=", 50), collapse=""), "\n")
cat("GPS data downsampling completed!\n")
cat("Note: Data is automatically sorted by time\n")
cat("The earliest point in each time window is selected\n\n")