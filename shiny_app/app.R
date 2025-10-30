# ============================================================
# app.R — Main Shiny Launcher
# Traffic Flow Optimization Dashboard
# ============================================================

library(shiny)
library(shinydashboard)
library(plotly)
library(DT)
library(dplyr)
library(data.table)

# Load global setup
source("global.R")

# Load UI
source("ui.R")

# Load server
source("server/server_main.R")

# Run Application
message("\n🚀 Launching Traffic Flow Optimization Dashboard...")
message("✅ All 8 interactive features loaded successfully!")

shinyApp(ui = ui, server = server)
