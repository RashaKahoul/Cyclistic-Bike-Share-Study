
# Load required libraries
library(tidyverse)   #includes dplyr, readr, purrr, etc.
library(here)



# Set file path
data_path <- here("data_raw")

# List all CSV files in data_raw folder
files <- list.files(data_path, pattern = "*.csv", full.names = TRUE)


# Read and combine all 12 files into one dataframe
all_trips <- files %>%
  purrr::map_dfr(readr::read_csv)

# Save combined raw dataset to data_clean folder

write_csv(
  all_trips,
  here("data_clean", "all_trips_raw.csv")
)
getwd()
