# =========================================
# stage2_mongo_import.R
# TrafficFlowProject - Stage 2
# Imports cleaned datasets into MongoDB
# =========================================

library(data.table)
library(mongolite)
library(jsonlite)

# ===== MongoDB Connection =====
mongo_url <- "mongodb://localhost"
db_name <- "trafficdb"

# ===== Load Cleaned Data =====
mumbai_delhi <- fread("data_processed/mumbai_delhi_cleaned.csv")
bangalore <- fread("data_processed/bangalore_cleaned.csv")
india_accidents <- fread("data_processed/india_accidents_cleaned.csv")
smart_traffic <- fread("data_processed/smart_traffic_cleaned.csv")

# ===== Convert Data to JSON =====
write_json(mumbai_delhi, "mongo_import/mumbai_delhi.json", pretty = TRUE, auto_unbox = TRUE)
write_json(bangalore, "mongo_import/bangalore.json", pretty = TRUE, auto_unbox = TRUE)
write_json(india_accidents, "mongo_import/india_accidents.json", pretty = TRUE, auto_unbox = TRUE)
write_json(smart_traffic, "mongo_import/smart_traffic.json", pretty = TRUE, auto_unbox = TRUE)

# ===== MongoDB Insert Functions =====
insert_to_mongo <- function(json_file, collection_name){
  conn <- mongo(collection = collection_name, db = db_name, url = mongo_url)
  data <- fromJSON(json_file)
  conn$insert(data)
  message(paste0("✅ Inserted ", nrow(data), " records into collection '", collection_name, "'"))
}

# ===== Insert Each Dataset =====
insert_to_mongo("mongo_import/mumbai_delhi.json", "mumbai_delhi")
insert_to_mongo("mongo_import/bangalore.json", "bangalore")
insert_to_mongo("mongo_import/india_accidents.json", "india_accidents")
insert_to_mongo("mongo_import/smart_traffic.json", "smart_traffic")

message("✅ All datasets imported into MongoDB!")
