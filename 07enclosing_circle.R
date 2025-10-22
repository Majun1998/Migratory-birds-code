# Minimum Enclosing Circle Calculator for GPS Trajectories
# Uses Welzl algorithm

library(readr)
library(dplyr)
library(geosphere)

# ====== Configuration ======

csv_file_path <- "D:/MJ/birddata/analysis/bird_trajectory.csv"
output_dir <- "D:/MJ/birddata/analysis"

start_point <- 530
end_point <- 1100

# ====== Core Functions ======

# Haversine distance (km)
haversine_distance <- function(p1, p2) {
  distHaversine(p1, p2) / 1000
}

# Check if point is inside circle
is_inside_circle <- function(point, center, radius_km) {
  dist <- haversine_distance(point, center)
  return(dist <= radius_km + 0.001)
}

# Circle from 1 point
circle_from_1_point <- function(p1) {
  list(center = p1, radius_km = 0)
}

# Circle from 2 points
circle_from_2_points <- function(p1, p2) {
  lat1 <- p1[2] * pi / 180
  lon1 <- p1[1] * pi / 180
  lat2 <- p2[2] * pi / 180
  lon2 <- p2[1] * pi / 180
  
  dlon <- lon2 - lon1
  Bx <- cos(lat2) * cos(dlon)
  By <- cos(lat2) * sin(dlon)
  
  lat3 <- atan2(sin(lat1) + sin(lat2), sqrt((cos(lat1) + Bx)^2 + By^2))
  lon3 <- lon1 + atan2(By, cos(lat1) + Bx)
  
  center <- c(lon3 * 180 / pi, lat3 * 180 / pi)
  radius_km <- haversine_distance(p1, p2) / 2
  
  list(center = center, radius_km = radius_km)
}

# Circle from 3 points
circle_from_3_points <- function(p1, p2, p3) {
  d12 <- haversine_distance(p1, p2)
  d13 <- haversine_distance(p1, p3)
  d23 <- haversine_distance(p2, p3)
  
  min_dist <- min(d12, d13, d23)
  if(min_dist < 0.001) {
    max_dist <- max(d12, d13, d23)
    if(max_dist == d12) return(circle_from_2_points(p1, p2))
    if(max_dist == d13) return(circle_from_2_points(p1, p3))
    return(circle_from_2_points(p2, p3))
  }
  
  ref_lat <- p1[2] * pi / 180
  
  x1 <- 0
  y1 <- 0
  
  x2 <- (p2[1] - p1[1]) * pi / 180 * 6371000 * cos(ref_lat)
  y2 <- (p2[2] - p1[2]) * pi / 180 * 6371000
  
  x3 <- (p3[1] - p1[1]) * pi / 180 * 6371000 * cos(ref_lat)
  y3 <- (p3[2] - p1[2]) * pi / 180 * 6371000
  
  D <- 2 * (x2 * y3 - x3 * y2)
  
  if(abs(D) < 1e-6) {
    distances <- c(d12, d13, d23)
    max_dist_idx <- which.max(distances)
    
    if(max_dist_idx == 1) return(circle_from_2_points(p1, p2))
    if(max_dist_idx == 2) return(circle_from_2_points(p1, p3))
    return(circle_from_2_points(p2, p3))
  }
  
  ux <- (x2*x2 + y2*y2) * y3 - (x3*x3 + y3*y3) * y2
  uy <- (x3*x3 + y3*y3) * x2 - (x2*x2 + y2*y2) * x3
  
  center_x_m <- ux / D
  center_y_m <- uy / D
  
  center_lon <- p1[1] + center_x_m / (6371000 * cos(ref_lat)) * 180 / pi
  center_lat <- p1[2] + center_y_m / 6371000 * 180 / pi
  
  center <- c(center_lon, center_lat)
  
  radius_km <- max(
    haversine_distance(center, p1),
    haversine_distance(center, p2),
    haversine_distance(center, p3)
  )
  
  list(center = center, radius_km = radius_km)
}

# Trivial case
trivial_case <- function(boundary_points) {
  n <- length(boundary_points) / 2
  
  if(n == 0) {
    return(list(center = c(0, 0), radius_km = 0))
  } else if(n == 1) {
    p1 <- c(boundary_points[1], boundary_points[2])
    return(circle_from_1_point(p1))
  } else if(n == 2) {
    p1 <- c(boundary_points[1], boundary_points[2])
    p2 <- c(boundary_points[3], boundary_points[4])
    return(circle_from_2_points(p1, p2))
  } else if(n == 3) {
    p1 <- c(boundary_points[1], boundary_points[2])
    p2 <- c(boundary_points[3], boundary_points[4])
    p3 <- c(boundary_points[5], boundary_points[6])
    return(circle_from_3_points(p1, p2, p3))
  }
  
  stop("Invalid boundary points")
}

# Welzl recursive algorithm
welzl_recursive <- function(points_matrix, boundary_points = numeric(0)) {
  n_points <- nrow(points_matrix)
  n_boundary <- length(boundary_points) / 2
  
  if(n_points == 0 || n_boundary == 3) {
    return(trivial_case(boundary_points))
  }
  
  random_idx <- sample(1:n_points, 1)
  selected_point <- points_matrix[random_idx, ]
  remaining_points <- points_matrix[-random_idx, , drop = FALSE]
  
  circle <- welzl_recursive(remaining_points, boundary_points)
  
  if(is_inside_circle(selected_point, circle$center, circle$radius_km)) {
    return(circle)
  }
  
  new_boundary <- c(boundary_points, selected_point)
  return(welzl_recursive(remaining_points, new_boundary))
}

# Calculate minimum enclosing circle
calculate_enclosing_circle <- function(longitudes, latitudes) {
  cat("Calculating minimum enclosing circle...\n")
  
  n <- length(longitudes)
  if(n == 0) return(list(center_longitude = 0, center_latitude = 0, radius_km = 0, area_km2 = 0))
  if(n == 1) return(list(center_longitude = longitudes[1], center_latitude = latitudes[1], radius_km = 0, area_km2 = 0))
  
  points_matrix <- cbind(longitudes, latitudes)
  shuffle_idx <- sample(1:n)
  points_matrix <- points_matrix[shuffle_idx, , drop = FALSE]
  
  circle <- welzl_recursive(points_matrix)
  
  max_distance <- 0
  for(i in 1:n) {
    dist <- haversine_distance(c(longitudes[i], latitudes[i]), circle$center)
    if(dist > max_distance) max_distance <- dist
  }
  
  cat("Results:\n")
  cat(sprintf("  Center: (%.6f¡ã, %.6f¡ã)\n", circle$center[1], circle$center[2]))
  cat(sprintf("  Radius: %.2f km\n", max_distance))
  cat(sprintf("  Area: %.1f km2\n\n", pi * max_distance^2))
  
  return(list(
    center_longitude = circle$center[1],
    center_latitude = circle$center[2],
    radius_km = max_distance,
    area_km2 = pi * max_distance^2
  ))
}

# Export results
export_results <- function(result, output_dir, csv_file_path, n_points) {
  if(!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  filename <- tools::file_path_sans_ext(basename(csv_file_path))
  output_file <- file.path(output_dir, paste0(filename, "_circle.csv"))
  
  summary_data <- data.frame(
    filename = filename,
    center_longitude = round(result$center_longitude, 6),
    center_latitude = round(result$center_latitude, 6),
    radius_km = round(result$radius_km, 2),
    area_km2 = round(result$area_km2, 1),
    n_points = n_points
  )
  
  write_csv(summary_data, output_file)
  cat("Results saved to:", basename(output_file), "\n")
}

# ====== Main Function ======

calculate_home_range <- function(csv_file, start_pt, end_pt) {
  cat("=== Minimum Enclosing Circle Analysis ===\n")
  cat("File:", basename(csv_file), "\n")
  cat("Point range:", start_pt, "-", end_pt, "\n\n")
  
  # Read data
  data <- read_csv(csv_file, show_col_types = FALSE)
  selected_data <- data %>%
    filter(point_sequence >= start_pt & point_sequence <= end_pt)
  
  cat("Loaded", nrow(selected_data), "points\n\n")
  
  # Extract coordinates
  if("location.long" %in% names(selected_data) && "location.lat" %in% names(selected_data)) {
    longitudes <- selected_data$location.long
    latitudes <- selected_data$location.lat
  } else {
    cat("Error: Coordinate columns not found\n")
    return(NULL)
  }
  
  # Calculate enclosing circle (using all points)
  result <- calculate_enclosing_circle(longitudes, latitudes)
  
  # Export
  export_results(result, output_dir, csv_file, length(longitudes))
  
  cat("Analysis completed!\n")
  return(result)
}

# ====== Execute ======

if(file.exists(csv_file_path)) {
  result <- calculate_home_range(csv_file_path, start_point, end_point)
} else {
  cat("Error: File not found\n")
}