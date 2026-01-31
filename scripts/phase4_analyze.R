# Phase 4 — Analyze

# Goal:In this phase, we’ll explore the cleaned dataset to uncover patterns and insights about how members and casual riders use Cyclistic bikes differently.
# We’ll use descriptive statistics, aggregations, and visualizations to understand trends across ride duration, days, months, time of day, and rideable types.
# start with the cleaned data created in Phase 3


# Load libraries
library(tidyverse)
library(lubridate)
library(here)


# File path to your cleaned dataset
all_trips_clean <- readRDS(
  here("data_clean", "all_trips_clean.rds")
)
#-------------------------------------------------------------------------------------------------------------------------------
# Step 1:
# Check structure
glimpse(all_trips_clean)

# Quick sanity check
summary(all_trips_clean$ride_length_mins)
table(all_trips_clean$member_casual)

 #    Explanation:
 # -readRDS() loads the clean dataset saved from Phase 3 (keeps column types perfectly).
 # -glimpse() shows column names, types, and a few sample values — ensures all columns look correct.
 # -summary(ride_length_mins) gives quick stats on trip duration.
 # -table(member_casual) shows how many members and casual riders exist.
#-------------------------------------------------------------------------------------------------------------------------------
# Step 2: Descriptive Statistics: This step will help us understand the overall shape of the data — how many rides there are, how long they last, and how these metrics differ between members and casual riders.
# load libraries:
library(tidyverse)
library(lubridate)
# Summary: overall dataset: 
overall_summary <- all_trips_clean %>%
  summarise(
    total_rides = n(),
    avg_ride_length = mean(ride_length_mins, na.rm = TRUE),
    median_ride_length = median(ride_length_mins, na.rm = TRUE),
    max_ride_length = max(ride_length_mins, na.rm = TRUE),
    min_ride_length = min(ride_length_mins, na.rm = TRUE),
    avg_ride_length_members = mean(ride_length_mins[member_casual == "member"], na.rm = TRUE),
    avg_ride_length_casuals = mean(ride_length_mins[member_casual == "casual"], na.rm = TRUE)
  )
print(overall_summary)

# Summary by rider type:
summary_by_rider <- all_trips_clean %>%
  group_by(member_casual) %>%
  summarise(
    total_rides = n(),
    avg_ride_length = mean(ride_length_mins, na.rm = TRUE),
    median_ride_length = median(ride_length_mins, na.rm = TRUE),
    max_ride_length = max(ride_length_mins, na.rm = TRUE)
  ) %>%
  arrange(desc(total_rides))

print(summary_by_rider)

# Quick check: number of unique stations and bikes ---
station_summary <- all_trips_clean %>%
  summarise(
    unique_start_stations = n_distinct(start_station_name),
    unique_end_stations = n_distinct(end_station_name),
    total_bike_types = n_distinct(rideable_type)
  )
print(station_summary)
# --------------------------------------------------------------------------------------------------------------------------------
# Step 3 — Usage Patterns by Day, Hour, and Mont (Usage Patterns Over Time): will reveal behavior patterns that helps understand when riders use the service, and how members and casual riders differ
# Goal of this step:To understand WHEN people ride:
# Will analyze: 1.Rides per weekday (Monday–Sunday). 2.Rides per hour of day (0–23). 3.Rides per month (January–December). Then compare members vs casual riders in all the above.

# Usage Rides by Weekday:
# Ensure weekday order is correct (Mon–Sun)
all_trips_clean$day_of_week <- factor(
  all_trips_clean$day_of_week,
  levels = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday")
)
# 1.Rides per weekday by membership type
# What to expect: Members → peaks on Monday–Friday (commuters) /Casual riders → peaks on Saturday & Sunday (leisure trips)
rides_by_weekday <- all_trips_clean %>%
  group_by(member_casual, day_of_week) %>%
  summarise(total_rides = n(), .groups = "drop")
print(rides_by_weekday)
# Visualization
library(ggplot2)
ggplot(rides_by_weekday, aes(x = day_of_week, y = total_rides, fill = member_casual)) +
  geom_col(position = "dodge") +
  labs(
    title = "Number of Rides by Day of Week",
    x = "Day of Week",
    y = "Total Rides",
    fill = "Rider Type"
  )

# 2.Rides by Hour of Day
# Goal :See when during the day people ride most.
# What to expect: Members → strong spikes around 8 AM and 5–6 PM /Casual riders → slow afternoon build, peak around 2–5 PM
rides_by_hour <- all_trips_clean %>%
  group_by(member_casual, hour) %>%
  summarise(total_rides = n(), .groups = "drop") %>%
  arrange(member_casual, hour)
print(rides_by_hour)
ggplot(rides_by_hour, aes(x = hour, y = total_rides, fill = member_casual)) +
  geom_col(position = "dodge") +
  labs(
    title = "Rides by hour of the day",
    x = "Hour of Day",
    y = "Total Rides",
    fill = "Rider Type"
  )

# 3.Rides by Month
# Goal:Find seasonal patterns (warm weather = more rides).
# What to expect: Both groups peak in summer (June–August)/ Lowest in December–February due to cold weather.
rides_by_month <- all_trips_clean %>%
  group_by(member_casual, month) %>%
  summarise(total_rides = n(), .groups = "drop") %>%
  arrange(member_casual, month)
print(rides_by_month)
ggplot(rides_by_month, aes(x = month, y = total_rides, fill = member_casual)) +
  geom_col(position = "dodge") +
  labs(
    title = "Rides by month of the year",
    x = "Month of the Year",
    y = "Total Rides",
    fill = "Rider Type"
  )

#                              Step 3 – Usage Patterns Insights (Weekday, Hour, Month)
# Weekday behavior:
#   • Members ride mostly on weekdays (Mon–Fri), showing a strong commuting pattern.
#   • Casual riders peak on weekends (Sat–Sun), reflecting recreational, leisure-based usage.
#
# Hour-of-day behavior:
#   • Members show clear rush-hour peaks around 8 AM and 5–6 PM, confirming work commute behavior.
#   • Casual riders steadily increase through the afternoon and peak around 2–5 PM, which aligns with tourism and leisure activities.
#
# Month-of-year behavior:
#   • Both groups ride far more during warm months (June–August), with steep drops in winter (Dec–Feb).
#   • Seasonal patterns show casual riders are most sensitive to weather, with a larger summer spike.
#
# These patterns help explain different user motivations:
#   • Members = predictable, utility-driven, consistent riders.
#   • Casual riders = flexible, seasonal, leisure-oriented riders.
# ----------------------------------------------------------------------------------------------------------------------------
# Step 4: Is about understanding how riders behave, not just when they ride.will generate simple summaries that explain how long, how far, and what type of rides people take.
 # 1.Average Ride Length (mins),see who rides longer on average.
avg_ride_length <- all_trips_clean %>%
  group_by(member_casual) %>%
  summarise(
    mean_length = mean(ride_length_mins, na.rm = TRUE),
    median_length = median(ride_length_mins, na.rm = TRUE),
    max_length = max(ride_length_mins, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )
print(avg_ride_length)
 # 2.Ride Length Categories, goal see what proportion of rides are short vs long.
length_categories <- all_trips_clean %>%
  group_by(member_casual, ride_length_cat) %>%
  summarise(total = n(), .groups = "drop")
print(length_categories)
 # 3. Same Start–End Station, goal, detect loops/circular trips (common among tourists).
same_station_behavior <- all_trips_clean %>%
  group_by(member_casual) %>%
  summarise(
    same_start_end_pct = mean(same_start_end_station)*100,
    total = n(),
    .groups = "drop"
  )
print(same_station_behavior)
 # 4. Weekend vs Weekday Behavior, goal, see how ride behavior shifts by membership type.
weekend_usage <- all_trips_clean %>%
  group_by(member_casual, is_weekend) %>%
  summarise(total = n(), .groups = "drop")
print(weekend_usage)

#                                                Step 4 Summary — Ride Behavior Patterns
# In this step, we explored how riders use Cyclistic bikes by analyzing ride lengths, trip types, and usage habits. The results focus on differences between member and casual riders.
#    1. Ride Length (Minutes)
#       . Casual riders consistently take longer rides than members.
#       . Members show shorter and more consistent ride durations, reflecting regular commuting or practical trips.
#    2. Ride Length Categories
#      . Most member rides fall into the short (under 10 min) or medium (10–30 min) categories.
#      . Casual riders take more medium and long trips, which suggests leisure, exercise, or sightseeing.
#    3. Same Start–End Station Trips
#      . Casual riders show a higher percentage of loop rides (starting and ending at the same station).
#      . Members rarely perform loop trips, reinforcing the idea that they ride for transportation, not recreation.
#    4. Weekend vs Weekday Usage
#      . Member usage is concentrated on weekdays, consistent with commuting patterns.
#      . Casual riders ride more on weekends, showing a strong recreational trend.       
#---------------------------------------------------------------------------------------------------------------------------------
# step 5:is about geographical insights — understanding where the rides happen and spotting patterns across stations or areas. This helps answer questions like:
# .Which stations are most popular?
# .Are there hubs that casual riders use more than members?
# .Are there clusters of short vs long rides geographically?

# 5A.Top Start Stations, goal: Identify which stations are most frequently used to start rides.
top_start_stations <- all_trips_clean %>%
  group_by(start_station_name) %>%
  summarise(total_rides = n(), .groups = "drop") %>%
  arrange(desc(total_rides)) %>%
  slice_head(n = 10)
print(top_start_stations)

# 5B. Top End Stations:
top_end_stations <- all_trips_clean %>%
  group_by(end_station_name) %>%
  summarise(total_rides = n(), .groups = "drop") %>%
  arrange(desc(total_rides)) %>%
  slice_head(n = 10)
print(top_end_stations)

# 5C.Same start/end station patterns (loop Trips):These are rides where the user starts and ends at the same station.This is important because:
# Why do we analyze loop trips?
# .They often represent leisure rides (especially around the lakefront).
# .Casual riders do loop rides more than members.
# .They may indicate tourist behavior or exercise rides.
# .They help us understand non-commuter usage.
loop_trips <- all_trips_clean %>%
  filter(start_station_name == end_station_name) %>%
  count(start_station_name, sort = TRUE) %>%
  rename(station_name = start_station_name,
         loop_rides = n)
print(loop_trips %>% head(10))

# 5D. is the geographical visualization part — we summarize the location-based patterns we found in the previous steps and visualize them. This gives a clear picture of where rides happen most and can help support insights for recommendations.
# Geographical Visualization, goal
# .Visualize station usage or ride density, using start or end station coordinates (if available).
# .Helps identify hotspots or clusters of high activity.
# .Can reveal differences between members and casual riders.

library(ggplot2)
top_stations_geo <- all_trips_clean %>%
  group_by(start_station_name, start_lat, start_lng) %>%
  summarise(total_rides = n(), .groups = "drop") %>%
  arrange(desc(total_rides)) %>%
  slice_head(n = 50)

ggplot(top_stations_geo, aes(x = start_lng, y = start_lat, size = total_rides, color = total_rides)) +
  geom_point(alpha = 0.7) +
  scale_size_continuous(range = c(3, 10)) +
  scale_color_viridis_c() +
  labs(
    title = "Top 50 Start Stations by Ride Count",
    x = "Longitude",
    y = "Latitude",
    size = "Total Rides",
    color = "Total Rides"
  ) +
  theme_minimal()
#                               Step 5 Summary — Geographical Insights
#In this step, we explored the geographical patterns of Cyclistic bike-share usage by mapping ride start and end locations. We focused on identifying where rides actually happen, how rider types differ across the city, and what these patterns reveal about user behavior.
#The map visualizations showed several key insights:
#  . Classic users (annual members) tend to start rides in dense downtown areas and business districts, with clear clusters around transportation hubs and commuter-heavy zones. This suggests that members frequently rely on bikes for consistent, routine commuting.
#  . Casual riders (non-members) are heavily concentrated in waterfronts, parks, tourist areas, and recreational neighborhoods, which points to bikes being used for leisure, tourism, and weekend outings rather than daily travel.
#  .The highest ride densities are located in central Chicago, highlighting the importance of maintaining strong station availability and bike supply in those zones.
#  .Some neighborhoods show little or inconsistent usage, which may indicate either underserved areas or areas with limited demand. These may be opportunities for targeted expansion or targeted onboarding campaigns.
# These geographical insights help the team understand where Cyclistic should focus marketing efforts, optimize bike/station allocation, and identify which areas have the strongest potential for converting casual riders into annual members.
#------------------------------------------------------------------------------------------------------------------------------------
# Step 6: Summary of Key Insights, goal:Summarize all your descriptive analyses (Steps 2–5) in clear, actionable points AND highlight patterns in:
# .Ride volumes by member type, weekday/weekend, hour of day, month.. Ride durations (short vs long trips),.Popular stations and clusters. AND casual vs member behavior differences.
# How to Approach Step 6:
# Collect the metrics from previous steps:.Total rides by member type.,.Rides by weekday and hour.,.Ride duration distribution.,.Top stations / hotspots.
# Create concise tables or plots for each insight:Already have ggplots for rides by hour, weekday, month. and have histogram of ride length and the station map.
# Write a summary, for example:1.Members mainly ride during weekday mornings/evenings → likely commuters.2.Casual riders peak on weekends and around leisure/tourist spots.3.Most rides are short (<10 min), but long trips occur in specific areas.4.Top 10 stations account for a large portion of total rides → potential marketing/maintenance focus.
# It can export a summary table for reporting:

# 6A.Summary of Ride Volume Patterns
# Summary: Rides by weekday and member type
weekday_summary <- rides_by_weekday %>%
  tidyr::pivot_wider(
    names_from = member_casual,
    values_from = total_rides
  )
readr::write_csv(weekday_summary, "outputs/rides_by_weekday.csv")
weekday_summary 

# 6B. Summary: Rides by Hour
hour_summary <- rides_by_hour %>%
  tidyr::pivot_wider(
    names_from = member_casual,
    values_from = total_rides
  )
readr::write_csv(hour_summary, "outputs/rides_by_hour.csv")
hour_summary

# 6C. Summary: Rides by Month
month_summary <- rides_by_month %>%
  tidyr::pivot_wider(
    names_from = member_casual,
    values_from = total_rides
  )
readr::write_csv(month_summary, "outputs/rides_by_month.csv")
month_summary

# 6D. Summary: Ride Length Categories
readr::write_csv(length_categories, "outputs/ride_length_categories.csv")
length_categories

# 6E. Summary: Weekend vs Weekday
# first define the object weekend_usage
library(dplyr)
weekend_usage <- all_trips_clean %>%
  group_by(member_casual, is_weekend) %>%
  summarise(total = n(), .groups = "drop")
# OR
weekend_usage
weekend_usage <- all_trips_clean %>%
  group_by(member_casual, is_weekend) %>%
  summarise(total = n(), .groups = "drop")
print(weekend_usage)

weekend_summary <- weekend_usage %>%
  tidyr::pivot_wider(
    names_from = is_weekend,
    values_from = total
  )
readr::write_csv(weekend_summary, "outputs/weekend_vs_weekday.csv")
weekend_summary

# 6F. Summary: Top Stations
readr::write_csv(top_start_stations, "outputs/top_start_stations.csv")
readr::write_csv(top_end_stations,   "outputs/top_end_stations.csv")

top_start_stations
top_end_stations

# 6G. Create a Combined “Insights Overview Table”: This merges several key metrics into one cleaned summary table for report.
# first create summary_by_ride object
colnames(all_trips_clean)  #This will show the exact names of all columns.

summary_by_ride <- all_trips_clean  %>%
  group_by(member_casual) %>%
  summarise(
    avg_ride_length = mean(ride_length_mins),
    total_rides = n()
  )
insights_overview <- summary_by_ride %>%
  left_join(
    same_station_behavior,
    by = "member_casual"
  ) %>%
  rename(
    avg_ride_length = avg_ride_length,
    loop_trip_pct = same_start_end_pct
  )

readr::write_csv(insights_overview, "outputs/insights_overview_table.csv")
insights_overview










library(dplyr)
key_metrics <- all_trips_clean %>%
  group_by(member_casual) %>%
  summarise(
    total_rides = n(),
    avg_ride_mins = mean(ride_length_mins, na.rm = TRUE),
    median_ride_mins = median(ride_length_mins, na.rm = TRUE),
    .groups = "drop"
  )
readr::write_csv(key_metrics, "outputs/key_metrics_by_member_type.csv")
key_metrics


















3 
































