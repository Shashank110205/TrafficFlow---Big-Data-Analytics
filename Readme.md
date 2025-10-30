# TrafficFlowProject

Traffic Flow Optimization using Big Data Analytics — R, RStudio, R-Shiny, MongoDB.

## Folder Structure
- `data_raw/`          → Original CSV datasets (don’t modify)
- `data_processed/`    → Cleaned and processed datasets
- `mongo_import/`      → JSON/CSV files ready for MongoDB import
- `scripts/`           → Data cleaning, ETL, model scripts
- `models/`            → Trained models or serialized outputs
- `shiny_app/`         → R-Shiny dashboard and modules
- `notebooks/`         → RMarkdown analysis notebooks
- `docs/`              → Reports or documentation

## Quick Start
1. Open `TrafficFlowProject.Rproj` in RStudio.
2. Place raw CSVs into `data_raw/` subfolders.
3. Run preprocessing scripts under `scripts/data_prep/`.
4. Launch the dashboard: open `shiny_app/app.R` → click **Run App**.
