# Interactive Bird Trajectory Map Generator
# Generates HTML and PDF maps with speed-colored trajectories

library(leaflet)
library(dplyr)
library(geosphere)
library(readr)
library(htmlwidgets)
library(webshot)

# Install phantomjs if needed (for PDF export)
if (!webshot::is_phantomjs_installed()) {
  webshot::install_phantomjs()
}

# ====== Configuration ======

input_folder <- "D:/MJ/birddata/migration_maps"

# ====== Core Functions ======

# Read CSV file
read_trajectory_csv <- function(csv_file_path) {
  cat("Reading:", basename(csv_file_path), "\n")
  
  data <- read_csv(csv_file_path, show_col_types = FALSE)
  
  # Check required columns
  required_cols <- c("timestamp", "location.long", "location.lat")
  if(!all(required_cols %in% names(data))) {
    cat("Error: Missing required columns\n")
    return(NULL)
  }
  
  # Rename columns
  data <- data %>%
    rename(
      longitude = location.long,
      latitude = location.lat,
      datetime = timestamp
    )
  
  # Convert time format
  if(is.character(data$datetime)) {
    data$datetime <- as.POSIXct(data$datetime)
  }
  
  # Remove NA and sort by time
  data <- data[complete.cases(data[c("longitude", "latitude", "datetime")]), ]
  data <- data[order(data$datetime), ]
  
  cat("Loaded", nrow(data), "GPS points\n")
  return(data)
}

# Calculate speed
calculate_speed <- function(data) {
  data$distance_km <- 0
  data$speed_kmh <- 0
  
  for(i in 2:nrow(data)) {
    # Calculate distance (km)
    data$distance_km[i] <- distHaversine(
      c(data$longitude[i-1], data$latitude[i-1]),
      c(data$longitude[i], data$latitude[i])
    ) / 1000
    
    # Calculate time difference (hours)
    time_diff_hours <- as.numeric(
      difftime(data$datetime[i], data$datetime[i-1], units = "hours")
    )
    
    # Calculate speed (km/h)
    if(time_diff_hours > 0) {
      data$speed_kmh[i] <- data$distance_km[i] / time_diff_hours
    }
  }
  
  return(data)
}

# Create interactive map
create_trajectory_map <- function(data) {
  # Calculate speed
  data <- calculate_speed(data)
  
  # Calculate speed range
  valid_speeds <- data$speed_kmh[data$speed_kmh > 0 & !is.na(data$speed_kmh)]
  if(length(valid_speeds) > 0) {
    min_speed <- min(valid_speeds)
    max_speed <- max(valid_speeds)
  } else {
    min_speed <- 0
    max_speed <- 1
  }
  
  cat("Speed range:", round(min_speed, 1), "-", round(max_speed, 1), "km/h\n")
  
  # Create color palette
  color_pal <- colorNumeric(
    palette = c("blue", "red"),
    domain = c(min_speed, max_speed),
    na.color = "gray"
  )
  
  # Create base map
  map <- leaflet(data) %>%
    addTiles(urlTemplate = "https://mt1.google.com/vt/lyrs=m&x={x}&y={y}&z={z}",
             attribution = 'Map data ??2023 Google') %>%
    setView(lng = mean(data$longitude), 
            lat = mean(data$latitude), 
            zoom = 10)
  
  # Add trajectory segments (colored by speed)
  for(i in 2:nrow(data)) {
    map <- map %>%
      addPolylines(
        lng = c(data$longitude[i-1], data$longitude[i]),
        lat = c(data$latitude[i-1], data$latitude[i]),
        color = color_pal(data$speed_kmh[i]),
        weight = 4,
        opacity = 0.8
      )
  }
  
  # Add markers
  for(i in 1:nrow(data)) {
    point_color <- if(i == 1) "green" else if(i == nrow(data)) "red" else "blue"
    
    map <- map %>%
      addCircleMarkers(
        lng = data$longitude[i],
        lat = data$latitude[i],
        radius = 8,
        color = "white",
        fillColor = point_color,
        fillOpacity = 0.9,
        weight = 2,
        popup = paste0(
          "Point: ", i, "<br>",
          "Time: ", format(data$datetime[i], "%Y-%m-%d %H:%M"), "<br>",
          "Coordinates: (", round(data$latitude[i], 4), ", ", round(data$longitude[i], 4), ")",
          if(i > 1) paste0("<br>Speed: ", round(data$speed_kmh[i], 2), " km/h") else ""
        )
      )
  }
  
  # Add legend
  map <- map %>%
    addLegend(
      position = "bottomright",
      pal = color_pal,
      values = valid_speeds,
      title = paste0("Speed (km/h)<br>",
                     "<small>Min: ", round(min_speed, 1), "<br>",
                     "Max: ", round(max_speed, 1), "</small>"),
      opacity = 0.8
    )
  
  return(map)
}

# Export to HTML and PDF
export_map <- function(map, html_file, pdf_file) {
  # Save HTML
  saveWidget(map, html_file, selfcontained = TRUE)
  cat("Saved HTML:", basename(html_file), "\n")
  
  # Convert to PDF
  tryCatch({
    webshot(html_file, pdf_file, 
            vwidth = 1200, vheight = 800,
            zoom = 2)
    cat("Saved PDF:", basename(pdf_file), "\n")
  }, error = function(e) {
    cat("PDF export failed:", e$message, "\n")
  })
}

# Find all CSV files recursively
find_csv_files <- function(folder_path) {
  csv_files <- character(0)
  items <- list.files(folder_path, full.names = TRUE, include.dirs = TRUE)
  
  for(item in items) {
    if(dir.exists(item)) {
      csv_files <- c(csv_files, find_csv_files(item))
    } else if(grepl("\\.csv$", item, ignore.case = TRUE)) {
      csv_files <- c(csv_files, item)
    }
  }
  
  return(csv_files)
}

# ====== Main Processing Function ======

batch_process_maps <- function(input_folder) {
  cat("=== Interactive Trajectory Map Generator ===\n")
  cat("Input folder:", input_folder, "\n\n")
  
  if(!dir.exists(input_folder)) {
    cat("Error: Input folder does not exist!\n")
    return(invisible())
  }
  
  # Find all CSV files
  cat("Scanning for CSV files...\n")
  csv_files <- find_csv_files(input_folder)
  
  if(length(csv_files) == 0) {
    cat("Error: No CSV files found!\n")
    return(invisible())
  }
  
  cat("Found", length(csv_files), "CSV files\n\n")
  
  # Statistics
  successful_count <- 0
  failed_count <- 0
  start_time <- Sys.time()
  
  # Process each CSV file
  for(i in 1:length(csv_files)) {
    csv_file <- csv_files[i]
    csv_dir <- dirname(csv_file)
    base_name <- tools::file_path_sans_ext(basename(csv_file))
    
    cat("[", i, "/", length(csv_files), "]", base_name, "\n")
    
    # Set output paths
    html_file <- file.path(csv_dir, paste0(base_name, "_map.html"))
    pdf_file <- file.path(csv_dir, paste0(base_name, "_map.pdf"))
    
    # Process file
    tryCatch({
      data <- read_trajectory_csv(csv_file)
      
      if(!is.null(data) && nrow(data) > 0) {
        trajectory_map <- create_trajectory_map(data)
        export_map(trajectory_map, html_file, pdf_file)
        
        successful_count <- successful_count + 1
        cat("Completed\n\n")
      } else {
        cat("Failed: Data empty or invalid\n\n")
        failed_count <- failed_count + 1
      }
      
    }, error = function(e) {
      cat("Failed:", e$message, "\n\n")
      failed_count <- failed_count + 1
    })
  }
  
  # Final statistics
  end_time <- Sys.time()
  processing_time <- as.numeric(difftime(end_time, start_time, units = "mins"))
  
  cat("=== Processing Complete ===\n")
  cat("Total files:", length(csv_files), "\n")
  cat("Successful:", successful_count, "\n")
  cat("Failed:", failed_count, "\n")
  cat("Success rate:", round(successful_count/length(csv_files)*100, 1), "%\n")
  cat("Total time:", round(processing_time, 2), "minutes\n")
  
  return(invisible(list(
    total = length(csv_files),
    successful = successful_count,
    failed = failed_count,
    time = processing_time
  )))
}

# ====== Execute ======

cat("Interactive Trajectory Map Generator\n")
cat("Features:\n")
cat("- Auto scans all subfolders for CSV files\n")
cat("- Generates HTML and PDF maps\n")
cat("- Speed-colored trajectories (blue=slow, red=fast)\n")
cat("- Green=start, Red=end, Blue=intermediate points\n")
cat("- Click markers for detailed info\n\n")

result <- batch_process_maps(input_folder)

cat("\nProgram completed!\n")