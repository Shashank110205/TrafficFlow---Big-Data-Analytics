# ===============================================================
# Stage 2: Data Cleaning and Standardization
# ===============================================================
# Cleans and preprocesses data from data_processed/raw CSVs,
# standardizes schema, and exports final cleaned versions.
# ---------------------------------------------------------------

library(tidyverse)
library(data.table)

# --- Helper Functions ---
clean_names <- function(df) {
  names(df) <- tolower(gsub("[^[:alnum:]_]", "_", names(df)))
  return(df)
}

basic_clean <- function(df) {
  df <- df %>% distinct()
  df <- df %>% mutate(across(where(is.character), trimws))
  df <- df %>% drop_na()
  return(df)
}

save_clean_summary <- function(df, name) {
  clean_name <- paste0("data_processed/", name, "_cleaned.csv")
  summary_name <- paste0("data_processed/", name, "_summary.csv")
  
  write.csv(df, clean_name, row.names = FALSE)
  
  summary_df <- as.data.frame(summary(df))
  write.csv(summary_df, summary_name, row.names = TRUE)
  
  cat(paste0("✅ ", name, " cleaned and summaries saved.\n"))
}

# --- Load Raw Files ---
mumbai_delhi_df   <- read.csv("data_processed/mumbai_delhi_raw.csv")
bangalore_df      <- read.csv("data_processed/bangalore_raw.csv")
india_accidents_df <- read.csv("data_processed/india_accidents_raw.csv")
smart_traffic_df  <- read.csv("data_processed/smart_traffic_raw.csv")

# --- Apply Cleaning ---
mumbai_delhi_df   <- basic_clean(clean_names(mumbai_delhi_df))
bangalore_df      <- basic_clean(clean_names(bangalore_df))
india_accidents_df <- basic_clean(clean_names(india_accidents_df))
smart_traffic_df  <- basic_clean(clean_names(smart_traffic_df))

# --- Save Processed Outputs ---
save_clean_summary(mumbai_delhi_df, "mumbai_delhi")
save_clean_summary(bangalore_df, "bangalore")
save_clean_summary(india_accidents_df, "india_accidents")
save_clean_summary(smart_traffic_df, "smart_traffic")

cat("---------------------------------------------------------------\n")
cat("✅ All datasets cleaned and saved successfully.\n")
cat("---------------------------------------------------------------\n")
