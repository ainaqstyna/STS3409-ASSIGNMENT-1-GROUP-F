# Interactive Maximum Likelihood Estimation for ASEAN Climate Indicators

**Course:** STS3409 – Computational Statistics  
**Assignment:** Group Assignment 1  
**Academic Session:** 2026/2027
**Group:** F  

---

## 1. Project Overview

This project focuses on applying Maximum Likelihood Estimation (MLE) to analyse climate indicators in an ASEAN country using historical climate data.

An interactive dashboard is developed using R and Shiny to explore climate data, estimate distribution parameters, visualise likelihood functions and perform statistical inference and model diagnostics.

## 2. Project Objectives

The objectives of this project are:

- To explore and visualise historical climate data.
- To identify suitable probability distributions for different climate variables.
- To estimate distribution parameters using Maximum Likelihood Estimation.
- To investigate likelihood functions and likelihood surfaces.
- To evaluate fitted distributions using statistical inference and diagnostic techniques.

## 3. Dataset Information

The project uses historical daily climate data obtained from approved climate data sources.

| Description | Details |
|---|---|
| Country | Cambodia |
| Study Period | 1961-2014 |
| Data Frequency | Daily |
| Climate Variables | 1) Air Temperature 
2) Wind Speed 
3) Specific Humidity |

### Data Sources

- [NASA Earthdata](https://www.earthdata.nasa.gov/)

## 4. Statistical Methodology

The following statistical methods are applied:

- Exploratory Data Analysis (EDA)
- Probability Distribution Fitting
- Maximum Likelihood Estimation (MLE)
- Log-Likelihood Function
- Score Function
- Fisher Information Matrix
- Standard Error Estimation
- Confidence Interval Estimation
- Model Diagnostics

## 5. Shiny Dashboard Features

The interactive dashboard consists of four main modules:

### 5.1 Data Explorer
- Summary statistics
- Time series plots
- Histograms
- Seasonal trend visualisation

### 5.2 MLE Engine
- Selection of climate variables
- Selection of probability distributions
- Log-likelihood calculation
- Score function evaluation
- Maximum Likelihood Estimates

### 5.3 Likelihood Surfaces
- Two-dimensional likelihood contour plots
- Three-dimensional likelihood visualisation
- Exploration of likelihood functions

### 5.4 Inference and Diagnostics
- Fisher Information Matrix
- Standard error estimation
- Fitted density plots
- Q-Q plots
- Model diagnostics

## 6. Repository Structure

```text
STS3409-Group-Assignment-1/
│
├── data/
│   ├── raw/
│   └── processed/
│
├── scripts/
├── report/
├── presentation/
├── www/
│
├── ui.R
├── server.R
└── README.md
```

## 7. How to Run the Application

1. Clone this repository.
2. Open the project folder in RStudio.
3. Install the required R packages.
4. Ensure that the required datasets are available.
5. Run the following command in the RStudio Console:

```r
shiny::runApp()
```

## 8. Required R Packages

The project uses R packages for data manipulation, statistical analysis and dashboard development.

```r
install.packages(c(
  "shiny",
  "ggplot2",
  "dplyr",
  "tidyr",
  "readr",
  "MASS",
  "fitdistrplus",
  "plotly"
))
```

## 9. Shiny Application

**Live Dashboard:** [CAMBODIA CLIMATE MLE](https://ainanurkaiyisah.shinyapps.io/CAMBODIA_CLIMATE_MLE/)

## 10. Group Members

| No. | Name | Student ID |
|---|---|---|
| 1 | Haykal Farid Ridha bin Khalid | 227442 |
| 2 | Aina Nur Kaiyisah binti Ahmad Rozi | 229018 |
| 3 | Nor Aina Qistina binti Azrin | 230181 |

## 11. References

All datasets, statistical methods and supporting academic references used in this project will be acknowledged in the scientific report.

---

**STS3409 – Computational Statistics | Group Assignment 1 | Group F**
