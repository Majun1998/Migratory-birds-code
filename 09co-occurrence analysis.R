
# ================================
# Path Configuration
# ================================
input_data_path <- "./data/input/flu.csv"
output_dir <- "./data/output/monthday_analysis"

# Create output directory
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
}

# Load packages
library(dplyr)
library(lubridate)
library(readr)
library(tidyr)
library(combinat)

print("=== Species Pair Month-Day Analysis (Cross-year Aggregation) ===")

# ================================
# Data Processing
# ================================
print("Reading and processing data...")

# Read data
data <- read_csv(input_data_path)

# Data preprocessing
data_processed <- data %>%
  mutate(
    start_time = ymd_hms(start_time),
    end_time = ymd_hms(end_time),
    start_date = as.Date(start_time),
    end_date = as.Date(end_time)
  ) %>%
  filter(!is.na(species), !is.na(DDD), !is.na(start_time), !is.na(end_time),
         start_time <= end_time) %>%
  mutate(
    DDD = as.character(DDD),
    species = as.character(species),
    bird_id = as.character(bird_id)
  )

# Expand data by day, keep only month-day information
expand_dates <- function(start_date, end_date) {
  if(is.na(start_date) || is.na(end_date) || start_date > end_date) {
    return(data.frame())
  }
  
  dates <- seq(from = start_date, to = end_date, by = "day")
  
  data.frame(
    full_date = dates,
    month_day = format(dates, "%m-%d"),
    month = month(dates),
    day = day(dates),
    year = year(dates),
    stringsAsFactors = FALSE
  )
}

data_expanded <- data_processed %>%
  rowwise() %>%
  do({
    row <- .
    date_info <- expand_dates(row$start_date, row$end_date)
    if(nrow(date_info) == 0) {
      data.frame()
    } else {
      data.frame(
        bird_id = row$bird_id,
        species = row$species,
        DDD = row$DDD,
        full_date = date_info$full_date,
        month_day = date_info$month_day,
        month = date_info$month,
        day = date_info$day,
        year = date_info$year,
        stringsAsFactors = FALSE
      )
    }
  }) %>%
  ungroup()

print(paste("Expanded records:", nrow(data_expanded)))

# ================================
# Key Step: Aggregate by Month-Day (Cross-year)
# ================================
print("Aggregating species by month-day (cross-year)...")

# Aggregate all species by month-day and province (ignore year)
monthday_species_aggregated <- data_expanded %>%
  group_by(DDD, month_day, month, day) %>%
  summarise(
    species_list = list(unique(species)),
    species_count = n_distinct(species),
    years_involved = paste(sort(unique(year)), collapse = ";"),
    occurrence_dates = list(unique(full_date)),
    total_occurrence_dates = n_distinct(full_date),
    .groups = 'drop'
  ) %>%
  filter(species_count >= 2)

print(paste("Month-day-province combinations with multiple species:", nrow(monthday_species_aggregated)))

# ================================
# Generate Species Pairs (by Month-Day)
# ================================
print("Generating month-day species pair data...")

generate_species_pairs_monthday <- function(ddd, month_day_val, month_val, day_val,
                                            species_list, years_involved, 
                                            total_dates, species_count_val) {
  species_list <- sort(unique(species_list))
  n_species <- length(species_list)
  
  if (n_species < 2) {
    return(data.frame())
  }
  
  pairs <- combn(species_list, 2, simplify = FALSE)
  
  pairs_df <- data.frame(
    DDD = ddd,
    month_day = month_day_val,
    month = month_val,
    day = day_val,
    species_1 = sapply(pairs, `[`, 1),
    species_2 = sapply(pairs, `[`, 2),
    species_count = species_count_val,
    years_involved = years_involved,
    occurrence_dates_count = total_dates,
    stringsAsFactors = FALSE
  )
  
  return(pairs_df)
}

# Generate species pairs
detailed_species_pairs_monthday <- data.frame()

total_rows <- nrow(monthday_species_aggregated)
pb <- txtProgressBar(min = 0, max = total_rows, style = 3)

for(i in 1:total_rows) {
  row <- monthday_species_aggregated[i, ]
  pairs <- generate_species_pairs_monthday(
    ddd = row$DDD,
    month_day_val = row$month_day,
    month_val = row$month,
    day_val = row$day,
    species_list = row$species_list[[1]],
    years_involved = row$years_involved,
    total_dates = row$total_occurrence_dates,
    species_count_val = row$species_count
  )
  
  if(nrow(pairs) > 0) {
    detailed_species_pairs_monthday <- rbind(detailed_species_pairs_monthday, pairs)
  }
  
  setTxtProgressBar(pb, i)
}
close(pb)

print(paste("Month-day species pair records:", nrow(detailed_species_pairs_monthday)))

# Create species pair identifier
detailed_species_pairs_monthday <- detailed_species_pairs_monthday %>%
  mutate(
    pair_name = paste(pmin(species_1, species_2), pmax(species_1, species_2), sep = " - ")
  ) %>%
  arrange(DDD, month, day, species_1, species_2)

# ================================
# Summary Statistics (by Month-Day)
# ================================
print("Calculating summary statistics...")

# 1. Province month-day summary
province_monthday_summary <- detailed_species_pairs_monthday %>%
  group_by(DDD) %>%
  summarise(
    total_monthday_pairs = n(),
    active_month_days = n_distinct(month_day),
    avg_pairs_per_monthday = round(mean(n()), 2),
    max_pairs_per_monthday = max(table(month_day)),
    total_species_involved = length(unique(c(species_1, species_2))),
    unique_pair_types = n_distinct(pair_name),
    .groups = 'drop'
  ) %>%
  mutate(
    log_total_monthday_pairs = round(log(total_monthday_pairs + 1), 3)
  ) %>%
  arrange(desc(total_monthday_pairs))

print("Province month-day pair summary (TOP10):")
print(head(province_monthday_summary, 10))

# 2. Species pair type statistics (by month-day)
species_pair_monthday_summary <- detailed_species_pairs_monthday %>%
  group_by(pair_name, species_1, species_2) %>%
  summarise(
    occurrence_monthdays = n(),
    provinces_count = n_distinct(DDD),
    months_present = n_distinct(month),
    total_occurrence_dates = sum(occurrence_dates_count),
    years_span = paste(sort(unique(unlist(strsplit(years_involved, ";")))), collapse = ";"),
    .groups = 'drop'
  ) %>%
  arrange(desc(occurrence_monthdays))

print("Species pair month-day statistics (TOP10):")
print(head(species_pair_monthday_summary, 10))

# 3. Month-day activity statistics (nationwide)
monthday_activity_nationwide <- detailed_species_pairs_monthday %>%
  group_by(month_day, month, day) %>%
  summarise(
    total_pairs_nationwide = n(),
    provinces_active = n_distinct(DDD),
    unique_pair_types = n_distinct(pair_name),
    total_species_involved = length(unique(c(species_1, species_2))),
    .groups = 'drop'
  ) %>%
  arrange(desc(total_pairs_nationwide))

print("Month-day activity (Nationwide TOP10):")
print(head(monthday_activity_nationwide, 10))

# 4. Monthly summary
monthly_summary <- detailed_species_pairs_monthday %>%
  group_by(month) %>%
  summarise(
    total_pairs = n(),
    unique_monthdays = n_distinct(month_day),
    provinces_involved = n_distinct(DDD),
    unique_pair_types = n_distinct(pair_name),
    .groups = 'drop'
  ) %>%
  arrange(month)

print("Monthly summary:")
print(monthly_summary)

# ================================
# Export Data
# ================================
print("Exporting data...")

write_csv(detailed_species_pairs_monthday, 
          file.path(output_dir, "detailed_species_pairs_by_monthday.csv"))
write_csv(province_monthday_summary, 
          file.path(output_dir, "province_monthday_summary.csv"))
write_csv(species_pair_monthday_summary, 
          file.path(output_dir, "species_pair_monthday_summary.csv"))
write_csv(monthday_activity_nationwide, 
          file.path(output_dir, "monthday_activity_nationwide.csv"))
write_csv(monthly_summary, 
          file.path(output_dir, "monthly_summary.csv"))

print("\n=== Month-Day Analysis Completed ===")