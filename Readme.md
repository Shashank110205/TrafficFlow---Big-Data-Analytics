# 🚦 Traffic Flow Optimization using R, R-Shiny, and MongoDB

![R](https://img.shields.io/badge/R-276DC3?style=for-the-badge&logo=r&logoColor=white)
![Shiny](https://img.shields.io/badge/Shiny-D3D3D3?style=for-the-badge&logo=rstudio&logoColor=blue)
![MongoDB](https://img.shields.io/badge/MongoDB-4EA94B?style=for-the-badge&logo=mongodb&logoColor=white)
![License](https://img.shields.io/badge/License-MIT-green.svg)
![Status](https://img.shields.io/badge/Status-Active-success)

---

## 📘 Project Overview

This project — **Traffic Flow Optimization** — is a complete data-driven R-Shiny application developed as a **Mini Project for Big Data Analysis** (Mumbai University).  
It integrates **Big Data**, **Predictive Modeling**, and **Interactive Dashboards** to analyze and optimize traffic patterns in major Indian cities.

The dashboard provides **real-time insights, forecasting, and predictive analytics** using R, MongoDB, and machine-learning models built on structured datasets.

---

## 🧠 Objective

> To design and develop a smart dashboard that visualizes, predicts, and optimizes urban traffic flow using data analytics and machine learning.


---
## ⚙️ Key Components

| Component | Description |
|------------|-------------|
| **R-Shiny Dashboard** | Interactive UI with live visualizations and data controls |
| **MongoDB Integration** | Real-time data stream connection for dynamic analysis |
| **Machine Learning Models** | Random Forest (Accident Prediction) and Prophet (Traffic Forecasting) |
| **ETL Pipeline** | Data cleaning, feature engineering, and preprocessing scripts |
| **Interactive Visuals** | Plotly charts, DT tables, dynamic filters, and download modules |
---

```
TrafficFlowProject/
├── data_raw/ # Original datasets (Mumbai–Delhi, Bangalore, etc.)
├── data_processed/ # Cleaned and feature-engineered data
├── scripts/ # ETL, ML, and visualization scripts
│ ├── data_prep/
│ ├── etl/
│ ├── models/
│ └── visuals/
├── models/ # Trained model files (.rds)
├── outputs/ # Forecasts, metrics, and feature importance CSVs
├── mongo_import/ # MongoDB import JSON files
├── shiny_app/ # Full R-Shiny application
│ ├── app.R
│ ├── global.R
│ ├── ui.R
│ ├── server/
│ │ └── server_main.R
│ └── www/
│ └── custom.css
├── docs/ # Reports and documentation
└── Readme.md
```

## 🧩 Datasets Used

| Dataset | City | Purpose |
|----------|------|----------|
| **ride_safety_dataset.csv** | Mumbai–Delhi | Road safety and travel patterns |
| **Banglore_traffic_Dataset.csv** | Bangalore | Real-time traffic data and congestion |
| **accident_prediction_india.csv** | All-India | Accident severity and cause prediction |
| **smart_traffic_management_dataset.csv** | Smart City | IoT & sensor-based traffic data |

---

## 🧮 Machine Learning Models

1. **Random Forest Classifier**
   - Predicts accident severity & risk based on weather, road type, and time.
   - Outputs: `accident_rf_metrics.csv`, `feature_importance.csv`, `confusion.csv`.

2. **Prophet Time-Series Model**
   - Forecasts future traffic congestion or flow trends.
   - Outputs: `traffic_forecast.csv`, `traffic_forecast_metrics.csv`.

---

## 🖥️ Dashboard Features (7–8 Interactive Components)

1. **Dataset Selector** – Choose among 4 city datasets (Mumbai–Delhi, Bangalore, India, Smart City).  
2. **Value Boxes** – Display key stats (Total Records, Avg Congestion, Avg Speed, Prediction Accuracy).  
3. **Interactive Charts (Plotly)** – Congestion Distribution, Speed by Hour, Safety vs Congestion.  
4. **Forecasting Module** – Prophet-based predictions with date sliders and dynamic plots.  
5. **MongoDB Live Stream Tab** – Real-time streaming data fetched directly from MongoDB.  
6. **Data Table Viewer (DT)** – Paginated preview of top records with search & scroll.  
7. **Download Feature** – Export forecasted traffic data as CSV.  
8. **Automatic Refresh System** – Refresh MongoDB data dynamically using action buttons.

> These features collectively ensure the dashboard is **highly interactive and analytics-driven**, meeting both academic and practical requirements.

---

## 📊 Example Visualizations

- **Traffic Congestion Distribution**
- **Average Speed by Hour**
- **Congestion vs Safety Score**
- **Forecasted Traffic Trend (Prophet)**
- **Feature Importance (Random Forest)**

All visuals are created using **Plotly** for interactivity.

---

## 🧠 Technologies Used

| Category | Tools |
|-----------|-------|
| **Languages** | R (4.5.1), Shiny |
| **Database** | MongoDB (NoSQL) |
| **Visualization** | Plotly, ggplot2, DT |
| **Machine Learning** | Random Forest, Prophet |
| **Data Handling** | dplyr, data.table, jsonlite |
| **Version Control** | Git + GitHub |

---



