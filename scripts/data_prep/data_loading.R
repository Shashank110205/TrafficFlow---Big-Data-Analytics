# ===============================================================
# Stage 2: Data Ingestion - MongoDB to Processed CSV
# ===============================================================
# Author: Shashank Tiwari
# Project: Traffic Flow Optimization using R, R-Shiny, and MongoDB
# ---------------------------------------------------------------
# Loads data from MongoDB (trafficdb) and exports cleaned CSVs
# into data_processed/ for downstream analytics and modeling.
# ---------------------------------------------------------------

library(mongolite)
library(tidyverse)
library(lubridate)
library(data.table)

# --- MongoDB Connection ---
mongo_url <- "mongodb://localhost"
db_name <- "trafficdb"

# --- Helper to Load a Mongo Collection ---
load_collection <- function(collection_name) {
  cat(paste0("📥 Loading ", collection_name, " from MongoDB...\n"))
  con <- mongo(collection = collection_name, db = db_name, url = mongo_url)
  df <- con$find()
  cat(paste0("✅ ", collection_name, " loaded successfully (", nrow(df), " records)\n"))
  return(df)
}

# --- Load Each Dataset ---
mumbai_delhi_df   <- load_collection("mumbai_delhi")
bangalore_df      <- load_collection("bangalore")
india_accidents_df <- load_collection("india_accidents")
smart_traffic_df  <- load_collection("smart_traffic")

# --- Save Raw Backups (optional for traceability) ---
write.csv(mumbai_delhi_df, "data_processed/mumbai_delhi_raw.csv", row.names = FALSE)
write.csv(bangalore_df, "data_processed/bangalore_raw.csv", row.names = FALSE)
write.csv(india_accidents_df, "data_processed/india_accidents_raw.csv", row.names = FALSE)
write.csv(smart_traffic_df, "data_processed/smart_traffic_raw.csv", row.names = FALSE)

cat("---------------------------------------------------------------\n")
cat("✅ Data Loading Complete - Raw data exported to data_processed/\n")
cat("---------------------------------------------------------------\n")
