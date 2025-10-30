# ------------------------
# D. Smart Traffic features (time-series and rolling windows)
# ------------------------
smart_fe <- copy(smart)

# Ensure timestamp parsed
if(!("timestamp" %in% names(smart_fe))) {
  stop("smart traffic missing 'timestamp' column")
}
smart_fe$timestamp <- as.POSIXct(smart_fe$timestamp, tz="UTC", format = "%Y-%m-%d %H:%M:%S")

# numeric conversion
smart_fe$traffic_volume <- as.numeric(smart_fe$traffic_volume)
smart_fe$avg_vehicle_speed <- as.numeric(smart_fe$avg_vehicle_speed)

setDT(smart_fe)
setorder(smart_fe, location_id, timestamp)

# --- Rolling window features ---
smart_fe[, rolling_15 := zoo::rollapplyr(
  traffic_volume, width = 15, FUN = sum, fill = NA, partial = TRUE), by = location_id]

smart_fe[, rolling_60 := zoo::rollapplyr(
  traffic_volume, width = 60, FUN = sum, fill = NA, partial = TRUE), by = location_id]

# --- Lag features ---
smart_fe[, lag1_vol := shift(traffic_volume, 1, type = "lag"), by = location_id]
smart_fe[, lag2_vol := shift(traffic_volume, 2, type = "lag"), by = location_id]

# --- Vehicle mix ratios ---
smart_fe[, vehicle_total := pmax(vehicle_count_cars + vehicle_count_trucks + vehicle_count_bikes, 1)]
smart_fe[, cars_ratio := vehicle_count_cars / vehicle_total]
smart_fe[, trucks_ratio := vehicle_count_trucks / vehicle_total]
smart_fe[, bikes_ratio := vehicle_count_bikes / vehicle_total]

# Save processed file
fwrite(smart_fe, file.path(dp, "smart_traffic_fe.csv"))
