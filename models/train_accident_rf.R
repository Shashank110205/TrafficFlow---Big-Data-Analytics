# ============================================================
# Script: train_accident_rf.R
# Stage 3 - Accident Severity Prediction Model (Random Forest)
# ============================================================

# --- Load Libraries ---
suppressPackageStartupMessages({
  library(data.table)
  library(dplyr)
  library(randomForest)
  library(caret)
  library(jsonlite)
})

# --- Directory Setup ---
set.seed(42)
root <- "C:/Projects/TrafficFlowProject"
dp <- file.path(root, "data_processed")
models_dir <- file.path(root, "models")
outputs_dir <- file.path(root, "outputs")

dir.create(models_dir, showWarnings = FALSE)
dir.create(outputs_dir, showWarnings = FALSE)

# --- Load Preprocessed Accident Data ---
acc_path <- file.path(dp, "india_accidents_fe.csv")
if (!file.exists(acc_path)) stop("❌ File not found: india_accidents_fe.csv")

acc <- fread(acc_path, showProgress = FALSE)
cat("✅ Data Loaded Successfully\n")
cat("Rows in accidents:", nrow(acc), "\n")

# --- Preprocess: Feature Selection & Cleaning ---
if (!"accident_severity" %in% names(acc)) {
  stop("❌ 'accident_severity' column missing in india_accidents_fe.csv")
}

acc <- acc %>%
  mutate(accident_severity = as.factor(accident_severity))

# Candidate features
features <- c(
  "weather_conditions", "road_type", "lighting_conditions",
  "traffic_control_presence", "speed_limit_km_h",
  "driver_age", "driver_gender", "alcohol_involvement",
  "number_of_vehicles_involved", "accident_risk_score"
)

features <- intersect(features, names(acc))
df <- acc %>% select(all_of(c("accident_severity", features))) %>% na.omit()
cat("Rows after NA-drop:", nrow(df), "\n")

# --- Convert to Factors (Safe for data.table) ---
fact_cols <- c(
  "weather_conditions", "road_type", "lighting_conditions",
  "traffic_control_presence", "driver_gender", "alcohol_involvement"
)
fact_cols <- intersect(fact_cols, names(df))
setDT(df)  # ensure df is a data.table

for (col in fact_cols) {
  set(df, j = col, value = as.factor(df[[col]]))
}

# --- Train-Test Split ---
train_idx <- sample(seq_len(nrow(df)), size = 0.8 * nrow(df))
train <- df[train_idx, ]
test <- df[-train_idx, ]
cat("Train rows:", nrow(train), " Test rows:", nrow(test), "\n")

# --- Model Training (Random Forest) ---
cat("🚀 Training Random Forest Model...\n")
rf_model <- randomForest(
  accident_severity ~ ., 
  data = train, 
  ntree = 300, 
  mtry = 4, 
  importance = TRUE
)

# --- Predictions & Evaluation ---
pred <- predict(rf_model, test)
conf_mat <- confusionMatrix(pred, test$accident_severity)

metrics <- list(
  Accuracy = conf_mat$overall["Accuracy"],
  Kappa = conf_mat$overall["Kappa"],
  Sensitivity = mean(conf_mat$byClass[, "Sensitivity"], na.rm = TRUE),
  Specificity = mean(conf_mat$byClass[, "Specificity"], na.rm = TRUE)
)

cat("✅ Model Training Complete\n")
cat("Accuracy:", round(metrics$Accuracy, 3), "\n")

# --- Save Model and Results ---
saveRDS(rf_model, file.path(models_dir, "accident_rf.rds"))
fwrite(as.data.table(metrics), file.path(outputs_dir, "accident_rf_metrics.csv"))

# Confusion Matrix
conf_dt <- as.data.table(conf_mat$table, keep.rownames = TRUE)
fwrite(conf_dt, file.path(outputs_dir, "accident_rf_confusion.csv"))

# --- Feature Importance ---
importance_df <- as.data.table(importance(rf_model), keep.rownames = TRUE)
setnames(importance_df, "rn", "Feature")
fwrite(
  importance_df,
  file.path(outputs_dir, "accident_rf_feature_importance.csv")
)

# --- Log Completion ---
cat("---------------------------------------------------------------\n")
cat("✅ Random Forest Model Saved to:", models_dir, "\n")
cat("✅ Metrics & Confusion Matrix Saved to:", outputs_dir, "\n")
cat("---------------------------------------------------------------\n")
