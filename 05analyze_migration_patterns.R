# Bird Migration Data Analyzer
# Analyzes GPS tracking data, identifies migration phases, and generates visualization maps

library(ggplot2)
library(dplyr)
library(geosphere)
library(readr)
library(sf)

# ====== Configuration ======

# Folder paths
input_folder <- "D:/MJ/birddata/downsampled"
output_folder <- "D:/MJ/birddata/migration_maps"
country_map_path <- "D:/MJ/birddata/maps/countries.shp"

# Map configuration
map_config <- list(
  line_size = 0.5,
  arrow_size = 0.05,
  dpi = 300,
  width = 14,
  height = 10
)

# Migration phase identification parameters
phase_config <- list(
  smoothing_window = 30,
  trend_threshold = 0.005,
  min_phase_duration = 10
)

# ====== Core Functions ======

# Read CSV file
read_trajectory_csv <- function(csv_file_path) {
  cat("Reading CSV file:", basename(csv_file_path), "\n")
  
  tryCatch({
    data <- read_csv(csv_file_path, show_col_types = FALSE)
    
    # Check required columns
    required_cols <- c("timestamp", "location.long", "location.lat")
    missing_cols <- required_cols[!required_cols %in% names(data)]
    
    if(length(missing_cols) > 0) {
      cat("Error: Missing required columns:", paste(missing_cols, collapse = ", "), "\n")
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
    
    # Remove NA values and sort by time
    data <- data[complete.cases(data[c("longitude", "latitude", "datetime")]), ]
    data <- data[order(data$datetime), ]
    
    cat("Successfully read", nrow(data), "GPS points\n")
    return(data)
    
  }, error = function(e) {
    cat("Failed to read CSV file:", e$message, "\n")
    return(NULL)
  })
}

# Calculate movement metrics
calculate_movement_metrics <- function(data) {
  n <- nrow(data)
  data$distance_km <- 0
  data$speed_kmh <- 0
  data$lat_change <- 0
  
  if(n > 1) {
    for(i in 2:n) {
      # Calculate distance
      data$distance_km[i] <- distHaversine(
        c(data$longitude[i-1], data$latitude[i-1]),
        c(data$longitude[i], data$latitude[i])
      ) / 1000
      
      # Calculate time difference
      time_diff_hours <- as.numeric(
        difftime(data$datetime[i], data$datetime[i-1], units = "hours")
      )
      
      # Calculate speed
      if(time_diff_hours > 0) {
        data$speed_kmh[i] <- data$distance_km[i] / time_diff_hours
      }
      
      # Calculate latitude change
      data$lat_change[i] <- data$latitude[i] - data$latitude[i-1]
    }
  }
  
  return(data)
}

# Calculate latitude trend
calculate_latitude_trend <- function(data) {
  n <- nrow(data)
  data$lat_trend <- 0
  window_size <- phase_config$smoothing_window
  
  for(i in 1:n) {
    start_idx <- max(1, i - window_size + 1)
    end_idx <- min(n, i + window_size - 1)
    
    window_indices <- start_idx:end_idx
    window_lats <- data$latitude[window_indices]
    
    if(length(window_lats) >= 3) {
      tryCatch({
        trend_model <- lm(window_lats ~ window_indices)
        data$lat_trend[i] <- coef(trend_model)[2]
      }, error = function(e) {
        data$lat_trend[i] <- 0
      })
    }
  }
  
  return(data)
}

# Classify migration phases
classify_migration_phases <- function(data) {
  n <- nrow(data)
  phases <- rep("unknown", n)
  
  for(i in 1:n) {
    month <- as.numeric(format(data$datetime[i], "%m"))
    lat_trend <- data$lat_trend[i]
    
    # Based on latitude trend
    if(abs(lat_trend) > phase_config$trend_threshold) {
      if(lat_trend > 0) {
        phases[i] <- "northward"
      } else {
        phases[i] <- "southward"
      }
    } else {
      # Based on month
      if(month %in% c(3, 4, 5, 6)) {
        phases[i] <- "northward"
      } else if(month %in% c(9, 10, 11, 12)) {
        phases[i] <- "southward"
      }
    }
  }
  
  return(phases)
}

# Identify migration phases
identify_migration_phases <- function(data) {
  cat("Identifying migration phases...\n")
  
  # Calculate movement metrics
  data <- calculate_movement_metrics(data)
  data <- calculate_latitude_trend(data)
  
  # Add year and month
  data$year <- format(data$datetime, "%Y")
  data$month <- as.numeric(format(data$datetime, "%m"))
  
  # Classify migration phases
  data$migration_phase <- classify_migration_phases(data)
  
  return(data)
}

# Create phase segments
create_phase_segments <- function(data, phase_type) {
  phase_indices <- which(data$migration_phase == phase_type)
  
  if(length(phase_indices) < 2) {
    return(data.frame())
  }
  
  segments <- data.frame()
  consecutive_groups <- split(phase_indices, cumsum(c(1, diff(phase_indices) != 1)))
  
  for(group in consecutive_groups) {
    if(length(group) >= 2) {
      for(i in 2:length(group)) {
        curr_idx <- group[i]
        prev_idx <- group[i-1]
        
        segment <- data.frame(
          x = data$longitude[prev_idx],
          y = data$latitude[prev_idx],
          xend = data$longitude[curr_idx],
          yend = data$latitude[curr_idx],
          speed = data$speed_kmh[curr_idx],
          phase = phase_type
        )
        
        segments <- rbind(segments, segment)
      }
    }
  }
  
  return(segments)
}

# Create migration map
create_migration_map <- function(data, phase_type, year, country_map = NULL) {
  # Filter data by year and phase
  year_data <- data[data$year == year, ]
  segments <- create_phase_segments(year_data, phase_type)
  
  if(nrow(segments) == 0) {
    cat("Warning: Cannot generate map for", phase_type, "phase - insufficient data\n")
    return(NULL)
  }
  
  cat("Creating map for", phase_type, "phase with", nrow(segments), "trajectory segments\n")
  
  # Calculate map boundaries
  lng_range <- range(c(segments$x, segments$xend), na.rm = TRUE)
  lat_range <- range(c(segments$y, segments$yend), na.rm = TRUE)
  
  lng_margin <- (lng_range[2] - lng_range[1]) * 0.1
  lat_margin <- (lat_range[2] - lat_range[1]) * 0.1
  
  lng_range <- c(lng_range[1] - lng_margin, lng_range[2] + lng_margin)
  lat_range <- c(lat_range[1] - lat_margin, lat_range[2] + lat_margin)
  
  # Calculate speed range
  valid_speeds <- segments$speed[segments$speed > 0 & !is.na(segments$speed)]
  if(length(valid_speeds) > 0) {
    min_speed <- min(valid_speeds)
    max_speed <- max(valid_speeds)
  } else {
    min_speed <- 0
    max_speed <- 1
  }
  
  # Calculate scale bar
  lat_center <- mean(lat_range)
  map_width_deg <- lng_range[2] - lng_range[1]
  km_per_degree <- cos(lat_center * pi / 180) * 111.32
  map_width_km <- map_width_deg * km_per_degree
  target_scale_km <- map_width_km * 0.1
  
  # Round to appropriate value
  if(target_scale_km < 20) {
    scale_km <- round(target_scale_km / 5) * 5
  } else if(target_scale_km < 100) {
    scale_km <- round(target_scale_km / 10) * 10
  } else {
    scale_km <- round(target_scale_km / 50) * 50
  }
  
  scale_km <- max(50, scale_km)
  scale_deg <- scale_km / km_per_degree
  
  # Create base map
  if(!is.null(country_map) && file.exists(country_map_path)) {
    tryCatch({
      country_data <- st_read(country_map_path, quiet = TRUE)
      p <- ggplot() +
        theme_void() +
        theme(panel.background = element_rect(fill = "lightblue", color = NA),
              plot.background = element_rect(fill = "white", color = NA)) +
        geom_sf(data = country_data, fill = "white", color = "grey60", size = 0.3) +
        coord_sf(xlim = lng_range, ylim = lat_range, expand = FALSE)
      cat("Successfully loaded map file\n")
    }, error = function(e) {
      cat("Map file loading failed, using default map:", e$message, "\n")
      p <- ggplot() +
        coord_fixed(xlim = lng_range, ylim = lat_range) +
        theme_void() +
        theme(panel.background = element_rect(fill = "lightblue", color = NA),
              plot.background = element_rect(fill = "white", color = NA))
    })
  } else {
    cat("Using default map\n")
    p <- ggplot() +
      coord_fixed(xlim = lng_range, ylim = lat_range) +
      theme_void() +
      theme(panel.background = element_rect(fill = "lightblue", color = NA),
            plot.background = element_rect(fill = "white", color = NA))
  }
  
  # Add trajectory with speed coloring
  p <- p +
    geom_segment(data = segments,
                 aes(x = x, y = y, xend = xend, yend = yend, color = speed),
                 size = map_config$line_size,
                 alpha = 0.7,
                 arrow = arrow(length = unit(map_config$arrow_size, "cm"), 
                               type = "closed", 
                               angle = 10)) +
    scale_color_gradient(low = "blue", 
                         high = "red",
                         name = "Speed (km/h)",
                         breaks = c(min_speed, max_speed),
                         labels = c(paste("Min:", round(min_speed, 1)), 
                                    paste("Max:", round(max_speed, 1))),
                         guide = guide_colorbar(
                           barwidth = 12, 
                           barheight = 0.6,
                           title.position = "top",
                           title.hjust = 0.5
                         ))
  
  # Add scale bar
  scale_x <- lng_range[1] + (lng_range[2] - lng_range[1]) * 0.05
  scale_y <- lat_range[1] + (lat_range[2] - lat_range[1]) * 0.08
  tick_length <- (lat_range[2] - lat_range[1]) * 0.008
  
  p <- p +
    annotate("segment", 
             x = scale_x, 
             xend = scale_x + scale_deg,
             y = scale_y, 
             yend = scale_y, 
             size = 0.8,
             color = "black") +
    annotate("segment", 
             x = scale_x, 
             xend = scale_x,
             y = scale_y, 
             yend = scale_y + tick_length, 
             size = 0.8,
             color = "black") +
    annotate("segment", 
             x = scale_x + scale_deg, 
             xend = scale_x + scale_deg,
             y = scale_y, 
             yend = scale_y + tick_length, 
             size = 0.8,
             color = "black") +
    annotate("text", 
             x = scale_x + scale_deg/2,
             y = scale_y - 0.08,
             label = paste(scale_km, "km"), 
             size = 4,
             hjust = 0.5,
             vjust = 1,
             color = "black")
  
  # Phase title
  phase_title <- ifelse(phase_type == "northward", "Spring Migration", "Autumn Migration")
  
  # Add title and theme
  p <- p +
    theme_void() +
    theme(
      plot.title = element_text(size = 18, hjust = 0.5, face = "bold", margin = margin(b = 10)),
      plot.subtitle = element_text(size = 14, hjust = 0.5, margin = margin(b = 15)),
      plot.caption = element_text(size = 11, hjust = 0.5, margin = margin(t = 15)),
      legend.position = "bottom",
      legend.title = element_text(size = 12, face = "bold"),
      legend.text = element_text(size = 10),
      panel.background = element_rect(fill = "lightblue", color = NA),
      plot.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(30, 30, 30, 30),
      panel.grid.major = element_line(color = "grey80", size = 0.3, linetype = "dashed")
    ) +
    labs(
      title = paste0(phase_title, " (", year, ")"),
      subtitle = paste0("Tracking points: ", nrow(segments)),
      caption = "Blue-red gradient shows speed | Arrows show direction"
    )
  
  cat("Map creation completed\n")
  return(p)
}

# Save migration map
save_migration_map <- function(plot, filename, bird_output_dir) {
  if(is.null(plot)) {
    cat("  Warning: Plot object is NULL, skipping save\n")
    return(FALSE)
  }
  
  # Create output directory
  if(!dir.exists(bird_output_dir)) {
    dir.create(bird_output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  
  # Clean filename
  safe_filename <- gsub("[<>:\"/\\|?*]", "_", filename)
  
  # Build file paths
  png_file <- file.path(bird_output_dir, paste0(safe_filename, ".png"))
  
  # Save PNG
  png_success <- tryCatch({
    ggsave(filename = png_file, plot = plot,
           width = map_config$width, height = map_config$height,
           dpi = map_config$dpi, units = "in", bg = "white")
    cat("  Saved:", safe_filename, ".png\n")
    TRUE
  }, error = function(e) {
    cat("  Failed to save PNG:", e$message, "\n")
    FALSE
  })
  
  return(png_success)
}

# Export bird data to CSV
export_bird_data <- function(data_with_phases, bird_name, bird_output_dir) {
  # Export complete data
  complete_data <- data.frame(
    bird_id = bird_name,
    timestamp = data_with_phases$datetime,
    longitude = data_with_phases$longitude,
    latitude = data_with_phases$latitude,
    year = data_with_phases$year,
    month = data_with_phases$month,
    migration_phase = data_with_phases$migration_phase,
    distance_km = data_with_phases$distance_km,
    speed_kmh = data_with_phases$speed_kmh
  )
  
  complete_csv <- file.path(bird_output_dir, "complete_data.csv")
  
  tryCatch({
    write_csv(complete_data, complete_csv)
    cat("  Exported: complete_data.csv\n")
  }, error = function(e) {
    cat("  Failed to export complete data:", e$message, "\n")
  })
  
  # Export phase-specific data
  years <- unique(data_with_phases$year)
  phases <- c("northward", "southward")
  
  for(year in years) {
    for(phase in phases) {
      phase_data <- data_with_phases[data_with_phases$year == year & 
                                       data_with_phases$migration_phase == phase, ]
      
      if(nrow(phase_data) >= 10) {
        phase_csv_data <- data.frame(
          bird_id = bird_name,
          timestamp = phase_data$datetime,
          longitude = phase_data$longitude,
          latitude = phase_data$latitude,
          migration_phase = phase_data$migration_phase,
          distance_km = phase_data$distance_km,
          speed_kmh = phase_data$speed_kmh
        )
        
        phase_csv <- file.path(bird_output_dir, paste0(year, "_", phase, ".csv"))
        
        tryCatch({
          write_csv(phase_csv_data, phase_csv)
          cat("  Exported:", paste0(year, "_", phase, ".csv"), "\n")
        }, error = function(e) {
          cat("  Failed to export phase data:", e$message, "\n")
        })
      }
    }
  }
}

# ====== Main Processing Function ======

process_migration_data <- function() {
  cat("=== Bird Migration Data Analyzer ===\n")
  cat("Input folder:", input_folder, "\n")
  cat("Output folder:", output_folder, "\n\n")
  
  # Find CSV files
  csv_files <- list.files(input_folder, pattern = "\\.csv$", full.names = TRUE)
  
  if(length(csv_files) == 0) {
    cat("Error: No CSV files found in input folder!\n")
    return()
  }
  
  cat("Found", length(csv_files), "CSV files\n\n")
  
  # Process each CSV file (each file represents one bird)
  for(csv_file in csv_files) {
    # Get bird name
    original_bird_name <- tools::file_path_sans_ext(basename(csv_file))
    
    # Simplify bird name
    bird_name <- original_bird_name
    bird_name <- gsub("_land_downsampled.*$", "", bird_name)
    bird_name <- gsub("_downsampled.*$", "", bird_name)
    bird_name <- gsub("_land_only.*$", "", bird_name)
    bird_name <- gsub("_\\d+min.*$", "", bird_name)
    
    cat("Processing bird:", bird_name, "\n")
    
    # Create bird output directory
    bird_output_dir <- file.path(output_folder, bird_name)
    if(!dir.exists(bird_output_dir)) {
      dir.create(bird_output_dir, recursive = TRUE, showWarnings = FALSE)
    }
    
    # Read data
    data <- read_trajectory_csv(csv_file)
    if(is.null(data)) {
      cat("Skipping this file\n\n")
      next
    }
    
    # Identify migration phases
    cat("Identifying migration phases...\n")
    data_with_phases <- identify_migration_phases(data)
    
    # Export data to CSV
    cat("Exporting data to CSV...\n")
    export_bird_data(data_with_phases, bird_name, bird_output_dir)
    
    # Generate maps by year
    years <- unique(data_with_phases$year)
    phases <- c("northward", "southward")
    
    cat("Generating migration maps:\n")
    
    for(year in years) {
      for(phase in phases) {
        year_phase_data <- data_with_phases[data_with_phases$year == year & 
                                              data_with_phases$migration_phase == phase, ]
        
        if(nrow(year_phase_data) >= 10) {
          cat("  Processing", year, phase, "phase (", nrow(year_phase_data), "points)...\n")
          
          # Create map
          map_plot <- create_migration_map(data_with_phases, phase, year, country_map_path)
          
          if(!is.null(map_plot)) {
            filename <- paste0(year, "_", phase)
            save_migration_map(map_plot, filename, bird_output_dir)
          }
        }
      }
    }
    
    cat("Completed:", bird_name, "\n")
    cat("Output folder:", bird_output_dir, "\n\n")
  }
  
  cat("All birds processed!\n")
  cat("Main output directory:", output_folder, "\n")
}

# ====== Execute Main Program ======

process_migration_data()