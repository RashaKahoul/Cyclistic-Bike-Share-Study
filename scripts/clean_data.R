###############################################################################
# Phase 3 — Full cleaning pipeline (step-by-step, headings commented)
###############################################################################

# Load required libraries
library(tidyverse)
library(lubridate)
library(janitor)
library(stringr)
library(here)

# ---------------------------
# Define paths using here()
# ---------------------------
data_raw_combined <- here("data_clean", "all_trips_raw.csv")
out_clean_rds     <- here("data_clean", "all_trips_clean.rds")
out_clean_csv     <- here("data_clean", "all_trips_clean.csv")
out_logs          <- here("outputs", "cleaning_removal_summary.csv")
out_sample_csv    <- here("data_clean", "sample_trips_100k.csv")
out_dict          <- here("docs", "data_dictionary.csv")

# ---------------------------
# Step 1 — Load combined raw file & inspect
# ---------------------------
message("Loading combined data from: ", data_raw_combined)
all_trips <- readr::read_csv(data_raw_combined, show_col_types = FALSE)

# Quick checks:
initial_n <- nrow(all_trips)
initial_unique_ids <- n_distinct(all_trips$ride_id)
message("Initial rows: ", initial_n, " | unique ride_id: ", initial_unique_ids)

# A quick look at structure
glimpse(all_trips)

# ---------------------------
# Step 2 — Standardize column names & trim strings
# ---------------------------
all_trips <- all_trips %>%
  janitor::clean_names() %>%
  mutate(
    across(
      .cols = c(start_station_name, end_station_name, rideable_type, member_casual),
      .fns  = ~ na_if(str_squish(.), "")
    )
  )

# Check names & a few values
glimpse(all_trips)
head(select(all_trips, start_station_name, end_station_name, rideable_type, member_casual), 8)

# ---------------------------
# Step 3 — Parse datetimes with timezone
# ---------------------------
all_trips <- all_trips %>%
  mutate(
    started_at = lubridate::ymd_hms(started_at, tz = "America/Chicago"),
    ended_at   = lubridate::ymd_hms(ended_at,   tz = "America/Chicago")
  )

# Diagnostics: count parse failures (NAs)
parsed_na_started <- sum(is.na(all_trips$started_at))
parsed_na_ended   <- sum(is.na(all_trips$ended_at))
message("Parsed NA started_at: ", parsed_na_started, " | ended_at: ", parsed_na_ended)

# ---------------------------
# Step 4 — Compute ride duration & derived time features
# ---------------------------
all_trips <- all_trips %>%
  mutate(
    ride_length_mins = as.numeric(difftime(ended_at, started_at, units = "mins")),
    ride_length_secs = as.numeric(difftime(ended_at, started_at, units = "secs")),
    date = as.Date(started_at),
    month = month(started_at, label = TRUE, abbr = FALSE),
    day_of_week = wday(started_at, label = TRUE, abbr = FALSE),
    hour = hour(started_at),
    year = year(started_at)
  )

# Quick ride_length summary
all_trips %>% summarise(
  min = min(ride_length_mins, na.rm = TRUE),
  median = median(ride_length_mins, na.rm = TRUE),
  mean = mean(ride_length_mins, na.rm = TRUE),
  max = max(ride_length_mins, na.rm = TRUE)
) %>% print()

# ---------------------------
# Step 5 — Identify problematic rows (flag them, do not drop yet)
# ---------------------------
all_trips <- all_trips %>%
  mutate(
    flag_negative_or_missing_duration = is.na(ride_length_mins) | (ride_length_mins < 1),
    flag_too_long = !is.na(ride_length_mins) & (ride_length_mins > 1440), # >24h
    flag_missing_both_stations = is.na(start_station_name) & is.na(end_station_name),
    flag_duplicate_id = duplicated(ride_id)
  )

# Create a removal summary (counts per reason)
removal_summary <- tibble(
  reason = c(
    "negative_or_short_or_missing_duration",
    "too_long_>24h",
    "missing_both_stations",
    "duplicate_ride_id"
  ),
  count = c(
    sum(all_trips$flag_negative_or_missing_duration, na.rm = TRUE),
    sum(all_trips$flag_too_long, na.rm = TRUE),
    sum(all_trips$flag_missing_both_stations, na.rm = TRUE),
    sum(all_trips$flag_duplicate_id, na.rm = TRUE)
  )
)

# Save the removal summary for documentation
if (!dir.exists(dirname(out_logs))) dir.create(dirname(out_logs), recursive = TRUE)
readr::write_csv(removal_summary, out_logs)

# Print the summary to console
print(removal_summary)

# ---------------------------
# Step 6 — Apply filters & remove duplicates (actual cleaning)
# ---------------------------
all_trips_clean <- all_trips %>%
  filter(
    !flag_negative_or_missing_duration,
    !flag_too_long,
    !flag_missing_both_stations
  ) %>%
  distinct(ride_id, .keep_all = TRUE) %>%
  select(-starts_with("flag_"))

# Report counts
final_n <- nrow(all_trips_clean)
message("Rows before cleaning: ", initial_n, " | After cleaning: ", final_n,
        " | Removed: ", initial_n - final_n)

# ---------------------------
# Step 7 — Enrich dataset with categories & flags
# ---------------------------
all_trips_clean <- all_trips_clean %>%
  mutate(
    is_weekend = day_of_week %in% c("Saturday", "Sunday"),
    same_start_end_station = if_else(
      (!is.na(start_station_id) & !is.na(end_station_id) & start_station_id == end_station_id) |
        (!is.na(start_station_name) & !is.na(end_station_name) & start_station_name == end_station_name),
      TRUE, FALSE, missing = FALSE
    ),
    ride_length_cat = case_when(
      ride_length_mins < 10 ~ "short (<10m)",
      ride_length_mins < 30 ~ "medium (10-30m)",
      TRUE ~ "long (>=30m)"
    ),
    member_casual = case_when(
      tolower(member_casual) %in% c("member", "subscriber") ~ "member",
      tolower(member_casual) %in% c("casual", "customer", "dependent") ~ "casual",
      TRUE ~ as.character(member_casual)
    )
  ) %>%
  mutate(member_casual = factor(member_casual, levels = c("member", "casual")))

# Quick checks
glimpse(all_trips_clean)
all_trips_clean %>% count(member_casual)

# ---------------------------
# Step 8 — Optional distance calculation (only if geosphere & lat/lon exist)
# ---------------------------
if (requireNamespace("geosphere", quietly = TRUE) &&
    any(!is.na(all_trips_clean$start_lat)) && any(!is.na(all_trips_clean$end_lat))) {
  
  all_trips_clean <- all_trips_clean %>%
    mutate(
      distance_m = geosphere::distHaversine(cbind(start_lng, start_lat), cbind(end_lng, end_lat)),
      distance_km = distance_m / 1000
    )
} else {
  message("Skipping distance calculation: geosphere not installed or lat/lon missing.")
}

# ---------------------------
# Step 9 — Sanity checks & assertions
# ---------------------------
checks <- list(
  no_negative = all(all_trips_clean$ride_length_mins > 0, na.rm = TRUE),
  unique_ids  = nrow(all_trips_clean) == n_distinct(all_trips_clean$ride_id),
  year_covered = (min(all_trips_clean$year, na.rm = TRUE) >= 2022 &
                    max(all_trips_clean$year, na.rm = TRUE) <= 2022)
)
print(checks)
if (!all(unlist(checks))) warning("One or more sanity checks failed. Inspect data.")

# ---------------------------
# Step 10 — Save cleaned dataset + sample + dictionary
# ---------------------------
# Ensure folders exist
if (!dir.exists(dirname(out_clean_rds))) dir.create(dirname(out_clean_rds), recursive = TRUE)
if (!dir.exists(dirname(out_clean_csv))) dir.create(dirname(out_clean_csv), recursive = TRUE)
if (!dir.exists(dirname(out_sample_csv))) dir.create(dirname(out_sample_csv), recursive = TRUE)
if (!dir.exists(dirname(out_dict))) dir.create(dirname(out_dict), recursive = TRUE)

# Save outputs
readr::write_rds(all_trips_clean, out_clean_rds, compress = "gz")
readr::write_csv(all_trips_clean, out_clean_csv)

# Stratified sample (~2% per group)
set.seed(123)
sample_trips <- all_trips_clean %>% group_by(member_casual) %>% slice_sample(prop = 0.02) %>% ungroup()
readr::write_csv(sample_trips, out_sample_csv)

# Data dictionary stub
col_info <- tibble(column = names(all_trips_clean), description = NA_character_) %>%
  mutate(description = case_when(
    column == "ride_id" ~ "Unique trip identifier",
    column == "rideable_type" ~ "Bike type (classic/electric/docked)",
    column == "started_at" ~ "Trip start timestamp (America/Chicago)",
    column == "ended_at" ~ "Trip end timestamp (America/Chicago)",
    column == "ride_length_mins" ~ "Duration in minutes (ended_at - started_at)",
    TRUE ~ description
  ))
readr::write_csv(col_info, out_dict)

message("Phase 3 cleaning finished. Clean dataset saved to: ", out_clean_rds)
