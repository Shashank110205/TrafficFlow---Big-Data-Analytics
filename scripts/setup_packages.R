# ===============================================================
# Traffic Flow Optimization Project - Environment Setup Script
# ===============================================================
# Author: Shashank Tiwari
# University: Mumbai University
# Stage 1: Environment & Package Setup
# ---------------------------------------------------------------

# ✅ 1. List of required packages
required_packages <- c(
  "tidyverse", "data.table", "lubridate", "hms", "mongolite",
  "DT", "plotly", "leaflet", "sf", "shiny", "shinydashboard",
  "shinyWidgets", "randomForest", "caret", "prophet", "stream",
  "igraph", "memoise", "shinycssloaders"
)

# ✅ 2. Install missing packages
to_install <- setdiff(required_packages, rownames(installed.packages()))
if(length(to_install) > 0) {
  install.packages(to_install, dependencies = TRUE)
  cat("✅ Installed packages:", paste(to_install, collapse = ", "), "\n")
} else {
  cat("✅ All required packages are already installed.\n")
}

# ✅ 3. Confirm environment details
cat("---------------------------------------------------------------\n")
cat("R Version:", R.Version()$version.string, "\n")
cat("Working Directory:", getwd(), "\n")
cat("---------------------------------------------------------------\n")

# ✅ 4. Connect to MongoDB (Testing)
library(mongolite)

tryCatch({
  mumbai_test <- mongo(collection = "mumbai_delhi", db = "trafficdb", url = "mongodb://localhost")
  cat("✅ MongoDB Connection Successful.\n")
  cat("📊 Mumbai-Delhi Collection Document Count:", mumbai_test$count(), "\n")
}, error = function(e) {
  cat("❌ MongoDB Connection Failed:", e$message, "\n")
})
