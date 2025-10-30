# =========================================================
# data_analysis_shiny.R
# TrafficFlowProject - Stage 3
# Prepare datasets for Shiny dashboard
# =========================================================

library(data.table)
library(tidyverse)
library(lubridate)
library(sf)
library(leaflet)

# ===== Load Cleaned Datasets =====
mumbai_delhi <- fread("data_processed/mumbai_delhi_cleaned.csv")
bangalore <- fread("data_processed/bangalore_cleaned.csv")
india_accidents <- fread("data_processed/india_accidents_cleaned.csv")
smart_traffic <- fread("data_processed/smart_traffic_cleaned.csv")

# ===== 1️⃣ Mumbai-Delhi: Aggregate ride safety & traffic =====
mumbai_delhi_summary <- mumbai_delhi %>%
  group_by(city, date = as.Date(ride_date)) %>%
  summarise(
    total_rides = n(),
    cancelled_rides = sum(ride_cancellation_status == "Cancelled"),
    total_crimes = sum(crime_severity, na.rm=TRUE),
    avg_driver_rating = mean(driver_rating, na.rm=TRUE),
    avg_fare = mean(ride_fare_inr, na.rm=TRUE)
  )

# ===== 2️⃣ Bangalore Traffic: Hourly / daily aggregation =====
bangalore_summary <- bangalore %>%
  mutate(date = as.Date(date)) %>%
  group_by(date, area_name) %>%
  summarise(
    avg_traffic_volume = mean(traffic_volume, na.rm=TRUE),
    avg_speed = mean(average_speed, na.rm=TRUE),
    congestion_level = mean(congestion_level, na.rm=TRUE)
  )

# ===== 3️⃣ India Accidents: City-level severity =====
india_accidents_summary <- india_accidents %>%
  mutate(date = paste(year, month, sep = "-") %>% lubridate::my()) %>%
  group_by(city_name, date) %>%
  summarise(
    accidents_total = n(),
    fatalities_total = sum(number_of_fatalities, na.rm=TRUE),
    casualties_total = sum(number_of_casualties, na.rm=TRUE)
  )

# ===== 4️⃣ Smart Traffic: Location-based hourly data =====
smart_traffic_summary <- smart_traffic %>%
  mutate(hour = hour(timestamp)) %>%
  group_by(location_id, hour) %>%
  summarise(
    avg_speed = mean(avg_vehicle_speed, na.rm=TRUE),
    traffic_volume = sum(traffic_volume, na.rm=TRUE),
    accidents_reported = sum(accident_reported, na.rm=TRUE)
  )

# ===== 5️⃣ Save Preprocessed Datasets for Shiny =====
fwrite(mumbai_delhi_summary, "data_processed/mumbai_delhi_summary.csv")
fwrite(bangalore_summary, "data_processed/bangalore_summary.csv")
fwrite(india_accidents_summary, "data_processed/india_accidents_summary.csv")
fwrite(smart_traffic_summary, "data_processed/smart_traffic_summary.csv")

message("✅ All datasets prepared for Shiny dashboard!")

# ===== Optional: Preview Maps (for Shiny) =====
# Example: Basic Leaflet map for Mumbai-Delhi rides
# Uncomment to test
# leaflet(mumbai_delhi) %>%
#   addTiles() %>%
#   addCircleMarkers(lng = ~longitude, lat = ~latitude,
#                    radius = 3, color = "red", popup = ~paste("Ride ID:", ride_id))
