# Cyclistic Bike-Share Study: How to Convert Casual Riders to Members

![R](https://img.shields.io/badge/R-4.3.1-blue)
![License](https://img.shields.io/badge/License-MIT-green)
![Last Commit](https://img.shields.io/github/last-commit/rashakahoul/Cyclistic-Bike-Share-Study?color=orange)



*Author: Rasha Kahoul | Date: 2026-01-28*


## Getting Started

1. Clone this repository: `git clone <repo_url>`
2. Open `Cyclistic_Analysis.Rmd` in RStudio
3. Install required packages: `tidyverse`, `lubridate`, `ggplot2`, `dplyr`, `readr`
4. Run the RMarkdown to reproduce the analysis and visualizations


## Project Overview

The Cyclistic Bike-Share Study aims to analyze the behavior of Cyclistic bike-share users in order to provide actionable recommendations on converting casual riders into annual members. The study follows the Google Data Analytics framework, using R for data cleaning, analysis, and visualization.

## Objectives

- Understand the patterns and trends of Cyclistic bike-share riders.
- Compare casual riders versus annual members in terms of usage, trip duration, and seasonality.
- Provide actionable insights to increase membership conversions.
- Prepare the analysis for stakeholders with clear visualizations and reports.

## Data

The dataset contains 12 months of Cyclistic ride data, including:
- `ride_id` – Unique ride identifier
- `rideable_type` – Type of bike (classic, electric, docked)
- `started_at` – Start timestamp
- `ended_at` – End timestamp
- `member_casual` – Rider type (member or casual)
- `start_station_name` & `end_station_name` – Station names
- `start_lat`, `start_lng`, `end_lat`, `end_lng` – Geolocation data

Source: [Cyclistic bike-share public data on Motivate](https://www.divvybikes.com/system-data)


## Methodology
The study follows the Google Data Analytics framework:
- Ask: Define the business problem – increasing member conversion.
- Prepare: Import, clean, and merge 12 months of data.
- Process: Transform data, calculate key metrics (trip duration, frequency).
- Analyze: Compare casual vs member behavior by ride length, day of week, and bike type.
- Share: Present insights via visualizations and actionable recommendations.

## Tools & Libraries
- R & RStudio
- Install required packages

```r
install.packages(c("tidyverse", "lubridate", "ggplot2", "dplyr", "readr"))
```
## Key Insights
- Members tend to ride more frequently and for longer trips than casual riders.
- Casual riders peak on weekends, while members ride consistently throughout the week.
- Marketing campaigns focused on weekends and special events could help convert casual riders.
- Electric bikes attract a higher proportion of casual riders, suggesting a promotional opportunity.

## Recommendations
- Launch targeted promotions during peak casual rider periods (weekends, summer months).
- Offer discounted annual memberships for casual riders who frequently use electric bikes.
- Introduce incentives for weekday rides to encourage casual riders to become members.
- Use location data to identify high-traffic stations and target nearby users for membership campaigns.

## Repository Structure
Cyclistic-Bike-Share-Study/
│
├─ data/                # Raw and cleaned datasets
├─ R/                   # R scripts for data cleaning, analysis, visualization
├─ output/              # Charts, tables, and final reports
├─ Cyclistic_Analysis.Rmd # RMarkdown project file
└─ README.md            # Project documentation

## Conclusion
This study provides a data-driven understanding of Cyclistic bike-share riders and identifies key strategies to convert casual riders into annual members. The findings are designed to guide Cyclistic’s marketing and operational strategies for membership growth.

## License
This project is open-source and available under the MIT License