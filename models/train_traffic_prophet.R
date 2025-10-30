# ============================================================
# Script: train_traffic_prophet.R
# Stage 4 - Traffic Flow Forecasting using Facebook Prophet
# ============================================================

library(data.table)
library(dplyr)
library(prophet)
library(Metrics)
library(ggplot2)

set.seed(42)
root <- "C:/Projects/TrafficFlowProject"
dp <- file.path(root, "data_processed")
models_dir <- file.path(root, "models")
outputs_dir <- file.path(root, "outputs")

dir.create(models_dir, showWarnings = FALSE)
dir.create(outputs_dir, showWarnings = FALSE)

# 1️⃣ Load feature-engineered smart traffic dataset
smart_path <- file.path(dp, "smart_traffic_fe.csv")
if(!file.exists(smart_path)) stop("❌ smart_traffic_fe.csv not found.")
smart <- fread(smart_path, showProgress = FALSE)
cat("Smart rows:", nrow(smart), "\n")

# 2️⃣ Timestamp verification
if(!"timestamp" %in% names(smart)) stop("timestamp missing in smart_traffic_fe.csv")
smart[, timestamp := as.POSIXct(timestamp, tz = "UTC", format = "%Y-%m-%d %H:%M:%S")]

# 3️⃣ Aggregate to hourly level per location
smart_hourly <- smart %>%
  mutate(hour = format(timestamp, "%Y-%m-%d %H:00:00")) %>%
  group_by(location_id, hour) %>%
  summarise(hourly_volume = sum(traffic_volume, na.rm = TRUE), .groups = "drop") %>%
  mutate(ds = as.POSIXct(hour, tz = "UTC"), y = as.numeric(hourly_volume))

# 4️⃣ Choose busiest location (highest total flow)
top_loc <- smart_hourly %>%
  group_by(location_id) %>%
  summarise(total = sum(y, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(total)) %>%
  slice(1) %>%
  pull(location_id)

cat("Selected top location:", top_loc, "\n")

df_loc <- smart_hourly %>%
  filter(location_id == top_loc) %>%
  arrange(ds)

# 5️⃣ Train/test split
n <- nrow(df_loc)
test_n <- min(72, floor(n * 0.2))
train_n <- n - test_n
if(train_n < 24) stop("Not enough data to train Prophet for this location")

train_df <- df_loc[1:train_n, c("ds", "y")]
test_df  <- df_loc[(train_n + 1):n, c("ds", "y")]

# 6️⃣ Train Prophet Model
cat("🚀 Training Prophet model for traffic flow forecasting...\n")
m <- prophet(
  train_df,
  yearly.seasonality = FALSE,
  weekly.seasonality = TRUE,
  daily.seasonality = TRUE
)

# 7️⃣ Forecast next 72 hours
future <- make_future_dataframe(m, periods = test_n, freq = "hour")
forecast <- predict(m, future)

# 8️⃣ Evaluation on test period
pred <- tail(forecast$yhat, test_n)
actual <- test_df$y
rmse_val <- rmse(actual, pred)
mae_val  <- mae(actual, pred)
mape_val <- mape(actual, pred)

metrics <- data.table(
  RMSE = rmse_val,
  MAE  = mae_val,
  MAPE = mape_val
)

cat("✅ Forecasting complete.\n")
cat("RMSE:", round(rmse_val, 3), " MAE:", round(mae_val, 3), " MAPE:", round(mape_val, 3), "\n")

# 9️⃣ Save model, forecast, and metrics
saveRDS(m, file.path(models_dir, "traffic_prophet_model.rds"))
fwrite(forecast, file.path(outputs_dir, "traffic_forecast.csv"))
fwrite(metrics, file.path(outputs_dir, "traffic_forecast_metrics.csv"))

# 🔟 Visualization: actual vs predicted
p <- ggplot() +
  geom_line(data = train_df, aes(x = ds, y = y), color = "blue", alpha = 0.6) +
  geom_line(data = test_df, aes(x = ds, y = y), color = "red", alpha = 0.8) +
  geom_line(data = tail(forecast, test_n), aes(x = ds, y = yhat), color = "green", size = 1) +
  labs(title = paste("Traffic Flow Forecasting (Location", top_loc, ")"),
       x = "Timestamp", y = "Traffic Volume",
       caption = "Blue = Train | Red = Actual Test | Green = Forecast") +
  theme_minimal()

ggsave(file.path(outputs_dir, "traffic_forecast_plot.png"), p, width = 10, height = 6, dpi = 300)

cat("---------------------------------------------------------------\n")
cat("✅ Prophet model, forecast, and metrics saved to:", outputs_dir, "\n")
cat("📊 Plot exported to:", file.path(outputs_dir, "traffic_forecast_plot.png"), "\n")
cat("---------------------------------------------------------------\n")
