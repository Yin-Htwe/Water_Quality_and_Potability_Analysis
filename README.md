
# Water Quality and Potability Analysis

![R](https://img.shields.io/badge/Language-R-276DC3)
![ggplot2](https://img.shields.io/badge/Visualization-ggplot2-blue)
![Shiny](https://img.shields.io/badge/Dashboard-R%20Shiny-orange)
![Statistics](https://img.shields.io/badge/Analysis-Statistics-green)
![R Markdown](https://img.shields.io/badge/Report-R%20Markdown-purple)

## Project Overview

This project investigates water quality and potability through statistical analysis, exploratory data analysis (EDA), data visualization, and regression modeling using R.

The study analyzes 3,276 water samples across nine physicochemical measurements to understand water quality characteristics, explore relationships between variables, and compare potable and non-potable water samples.

The project also includes an interactive Shiny dashboard and a reproducible R Markdown report.

## Project Objectives

- Perform data cleaning and preprocessing.
- Handle missing values using median imputation.
- Calculate descriptive statistics.
- Explore relationships between water quality variables.
- Compare potable and non-potable water samples.
- Implement simple and multiple linear regression.
- Evaluate regression models and their assumptions.
- Create meaningful visualizations using ggplot2.
- Develop an interactive dashboard using R Shiny.
- Produce a reproducible statistical analysis report.

## Technology Stack

| Technology | Purpose |
|---|---|
| R | Statistical computing |
| RStudio | Development environment |
| dplyr | Data manipulation |
| ggplot2 | Data visualization |
| Shiny | Interactive dashboard |
| R Markdown | Reproducible reporting |
| knitr | Report generation |
| Git and GitHub | Version control |

## Dataset Description

The dataset contains 3,276 observations and 10 variables.

| Variable | Description |
|---|---|
| ph | Acidity or alkalinity of water |
| Hardness | Mineral content of water |
| Solids | Total dissolved solids |
| Chloramines | Chloramine concentration |
| Sulfate | Sulfate concentration |
| Conductivity | Electrical conductivity |
| Organic_carbon | Organic carbon concentration |
| Trihalomethanes | Trihalomethane concentration |
| Turbidity | Cloudiness of water |
| Potability | Recorded drinking water suitability label |

### Potability Labels

- 0: Not potable
- 1: Potable

## Project Workflow

```mermaid
flowchart TD
    A[Water Quality Dataset] --> B[Data Cleaning]
    B --> C[Missing Value Imputation]
    C --> D[Descriptive Statistics]
    D --> E[Exploratory Data Analysis]
    E --> F[Regression Analysis]
    E --> G[Data Visualization]
    F --> H[Model Evaluation]
    G --> I[Shiny Dashboard]
    H --> J[R Markdown Report]
    G --> J
```

## Methodology

### 1. Data Cleaning and Preprocessing

- Import the CSV dataset.
- Identify missing values.
- Check duplicate observations.
- Validate pH values and potability labels.
- Apply median imputation.
- Generate a cleaned dataset.

### 2. Descriptive Statistics

Calculate the following statistical measures:

- Mean
- Median
- Mode
- Standard deviation
- Minimum and maximum values
- Frequency and percentage distributions

### 3. Exploratory Data Analysis

Explore the distributions and relationships of water quality variables using:

- Histograms
- Bar charts
- Box plots
- Scatter plots
- Line graphs
- Pearson correlation heatmaps

### 4. Simple Linear Regression

Investigate the relationship between Conductivity and Solids.

Model specification:

    Solids ~ Conductivity

The model is evaluated using:

- R-squared
- Adjusted R-squared
- P-value
- Root Mean Squared Error (RMSE)
- Confidence intervals
- Residual analysis
- Normal Q-Q plots

### 5. Multiple Linear Regression

Investigate how multiple water quality measurements explain variation in Solids.

Model specification:

    Solids ~ Conductivity + ph + Hardness +
             Chloramines + Sulfate + Organic_carbon +
             Trihalomethanes + Turbidity

The simple and multiple regression models are compared using R-squared, adjusted R-squared, in-sample RMSE, and a nested F-test.

### 6. Data Manipulation

Perform data manipulation using dplyr functions:

- filter()
- select()
- mutate()
- summarize()
- arrange()
- group_by()

### 7. Interactive Dashboard

The project includes an R Shiny application for interactive exploration of water quality data.

### 8. Reproducible Reporting

R Markdown is used to combine statistical analysis, R code, visualizations, results, and interpretations into an HTML report.

## Key Findings

| Metric | Result |
|---|---:|
| Total samples | 3,276 |
| Potable samples | 1,278 |
| Non-potable samples | 1,998 |
| Potable percentage | 39.01% |
| Non-potable percentage | 60.99% |
| Average pH | 7.074 |
| Conductivity-Solids correlation | 0.014 |
| Simple regression R-squared | 0.00019 |
| Simple regression p-value | 0.4287 |
| Simple regression in-sample RMSE | 8,766.39 |

### Statistical Interpretation

- Approximately 39% of the water samples were labeled potable.
- Potable and non-potable samples had nearly identical average pH values.
- Conductivity showed a very weak linear relationship with Solids.
- Conductivity alone explained approximately 0.019% of the observed variation in Solids.
- The simple regression relationship was not statistically significant at the 5% significance level.

These findings demonstrate the importance of evaluating statistical relationships rather than assuming that individual water quality measurements provide strong predictive information.

## Project Structure

```text
Water_Quality_and_Potability_Analysis/
│
├── Final_Project.R
├── Final_Project.Rmd
├── Final_Project.html
├── app.R
├── water_potability.csv
├── .gitignore
├── .gitattributes
└── README.md
```

## Installation

### 1. Prerequisites

Install:

- R
- RStudio
- Git

### 2. Install Required R Packages

Run the following command in the RStudio Console:

```r
install.packages(c(
  "ggplot2",
  "dplyr",
  "shiny",
  "rmarkdown",
  "knitr"
))
```

Install any additional packages required by the Shiny application.

### 3. Dataset Configuration

Place `water_potability.csv` in the root directory of the project.

If the dataset is not included in the repository, obtain it separately before running the analysis.

## How to Run

### Run Statistical Analysis

```r
source("Final_Project.R")
```

### Launch the Shiny Dashboard

```r
shiny::runApp("app.R")
```

### Generate the HTML Report

```r
rmarkdown::render("Final_Project.Rmd")
```

### View the Analysis Report

Download and open `Final_Project.html` in a web browser.

## Limitations

- Median imputation may affect data distributions and statistical relationships.
- The dataset may not represent all real-world water sources.
- Regression results describe statistical associations rather than causal relationships.
- In-sample regression performance does not establish generalization to unseen data.
- The analysis does not replace laboratory testing or professional drinking water safety assessments.

## Future Improvements

- Implement logistic regression for potability classification.
- Explore Random Forest and other machine learning algorithms.
- Compare alternative missing-value imputation techniques.
- Perform cross-validation and out-of-sample evaluation.
- Enhance the interactive Shiny dashboard.
- Deploy the dashboard to shinyapps.io.
- Publish the HTML report using GitHub Pages.

## Skills Demonstrated

- R Programming
- Statistical Analysis
- Data Cleaning and Preprocessing
- Exploratory Data Analysis
- Descriptive Statistics
- Correlation Analysis
- Simple and Multiple Linear Regression
- Hypothesis Testing
- Model Diagnostics
- Data Visualization
- Interactive Dashboard Development
- Reproducible Research
- Git and Version Control

## Author

**Yin Htwe (PK)**

Statistics and Data Science | AI & Machine Learning

## Acknowledgements

This project was developed for academic and educational purposes to demonstrate practical applications of statistics and data science using R.
