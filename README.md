# Heart Disease Exploratory Data Analysis & Shiny App

## Overview
This repository contains the R pipeline for acquiring, cleaning, exploring, and building an interactive Shiny dashboard using the Cleveland Heart Disease dataset from the UCI Machine Learning Repository.

The workflow is split into two stages:
1. **Data Acquisition & Labeling:** Downloading the raw `processed.cleveland.data` file from UCI, assigning column headers, recoding numeric codes into readable factor labels, and exporting `heart_disease_cleveland_labeled.csv`.
2. **Main Analysis & Shiny App:** Renaming clinical variables, running exploratory data analysis (EDA) visualizations, and launching the `bslib` Shiny interface.

---

## Prerequisites & Packages
Install the required R packages before running either script:

```r
install.packages(c(
  "tidyverse", "bslib", "lubridate",
  "visdat", "shiny", "janitor", "forcats",
  "scales", "DT", "plotly", "thematic",
  "rmarkdown", "knitr", "showtext"
))
```

---

## Step 1: Data Access & Labeling
The raw dataset originates from the **UCI Machine Learning Repository** (`processed.cleveland.data`), which contains 303 patient records across 14 clinical attributes without header rows and uses `?` to denote missing values.

To generate the `heart_disease_cleveland_labeled.csv` file required by the main script, run the following setup script first:

```r
library(dplyr)

# 1. Download data directly from UCI Machine Learning Repository
url <- "https://archive.ics.uci.edu/ml/machine-learning-databases/heart-disease/processed.cleveland.data"
heart_data <- read.csv(url, header = FALSE, na.strings = "?")

# 2. Assign standard 14 column names
colnames(heart_data) <- c(
  "age", "sex", "cp", "trestbps", "chol", 
  "fbs", "restecg", "thalach", "exang", 
  "oldpeak", "slope", "ca", "thal", "num"
)

# 3. Recode categorical features into human-readable factors for EDA
heart_data_clean <- heart_data %>%
  mutate(
    # Demographics & Binary Flags
    sex = factor(sex, levels = c(0, 1), labels = c("Female", "Male")),
    fbs = factor(fbs, levels = c(0, 1), labels = c("<= 120 mg/dl", "> 120 mg/dl")),
    exang = factor(exang, levels = c(0, 1), labels = c("No", "Yes")),
    
    # Chest Pain Type
    cp = factor(cp, levels = c(1, 2, 3, 4), labels = c(
      "Typical Angina", 
      "Atypical Angina", 
      "Non-Anginal Pain", 
      "Asymptomatic"
    )),
    
    # Resting ECG Results
    restecg = factor(restecg, levels = c(0, 1, 2), labels = c(
      "Normal", 
      "ST-T Wave Abnormality", 
      "Left Ventricular Hypertrophy"
    )),
    
    # Peak Exercise ST Slope
    slope = factor(slope, levels = c(1, 2, 3), labels = c(
      "Upsloping", 
      "Flat", 
      "Downsloping"
    )),
    
    # Thalassemia Status
    thal = factor(thal, levels = c(3, 6, 7), labels = c(
      "Normal", 
      "Fixed Defect", 
      "Reversible Defect"
    )),
    
    # Target Variable: Binary Diagnosis (0 = Healthy, 1-4 = Heart Disease)
    target = factor(ifelse(num > 0, "Disease Present", "No Disease"))
  )

# 4. Inspect the formatted dataset
glimpse(heart_data_clean)
summary(heart_data_clean)

# 5. Save the labeled dataset to a CSV file
write.csv(heart_data_clean, "heart_disease_cleveland_labeled.csv", row.names = FALSE)
```

---

## Step 2: Data Cleaning & Preprocessing (Main Script)
Once `heart_disease_cleveland_labeled.csv` is saved in your working directory, the main script applies additional preprocessing:
* **Variable Renaming:** Clinical abbreviations are renamed to descriptive names (e.g., `trestbps` $\rightarrow$ `resting_bp`, `chol` $\rightarrow$ `cholesterol`, `thalach` $\rightarrow$ `max_heart_rate`, `num` $\rightarrow$ `heart_disease_severity`).
* **Factor & Target Engineering:**
  * Converts all character columns to factors.
  * Creates `heart_disease_binary` (`"Absent"` for `0`, `"Present"` for `1–4`).
  * Converts `heart_disease_severity` into an ordered factor (`"No Disease"`, `"Severity 1"` through `"Severity 4"`).
* **Missing Value Removal:** Drops the 6 incomplete cases (where `ca` or `thal` contained `?` in the raw UCI file) using `na.omit()`, leaving **297 complete patient records**.

---

## Step 3: Exploratory Data Analysis (EDA)
The EDA section generates six visualizations and summary statistics:
1. **Heart Disease Prevalence by Sex:** Dodged bar chart comparing disease severity proportions across male and female patients.
2. **Cholesterol by Severity & Sex:** Summary table of mean cholesterol levels alongside a dodged boxplot + jittered distribution with group mean markers.
3. **Cholesterol by Binary Disease Status & Sex:** Boxplot and jittered point distribution comparing `"Absent"` vs. `"Present"` groups.
4. **Cholesterol Density Curves:** Kernel density estimates with rug ticks across all five severity levels.
5. **Fasting Blood Sugar (`> 120 mg/dl`) Proportions:** 100% stacked bar chart displaying elevated fasting blood sugar percentages and sample counts (`n`) by disease presence.
6. **Blood Pressure vs. Cholesterol Bubble Plot:** Multi-variable scatter plot mapping `resting_bp` vs. `cholesterol`, colored by disease severity and sized by `max_heart_rate`.

---

## Step 4: Shiny App Structure

The Shiny app includes three main tabs and a global age filter ranging from 29 to 77 years. The plots, tables, and statistical results update automatically when the selected age range changes.

### Overview & Data
- Heart disease severity by sex.
- Fasting blood sugar by heart disease status.
- Searchable and sortable patient data table.
- Descriptive statistics, including N, mean, SD, median, and IQR.
- CSV downloads for filtered patient data and descriptive statistics.

### Cholesterol Analysis
- Comparison of cholesterol levels by heart disease status or severity.
- Boxplots with individual observations.
- Density plots showing cholesterol distributions.

### Bivariate Explorer
- Selection of two numerical variables for interactive scatterplots.
- Grouping and faceting by categorical variables.
- Optional linear trend lines.
- Pearson correlation analysis, including sample size, correlation coefficient, p-value, and 95% confidence interval.

The correlation results are calculated using all complete observations within the selected age range, regardless of plot grouping.
---

## Step 5: Running the Shiny App

1. Clone or download this GitHub repository.
2. Open the project in RStudio.
3. Install the required R packages listed above.
4. Make sure `heart_disease_cleveland_labeled.csv` is in the project directory.
5. Open `App.R` and click **Run App**.

Alternatively, run the following command in the R console:

```r
shiny::runApp("App.R")
```

The labeled dataset is already included in the repository, so users do not need to repeat the data acquisition step unless they want to recreate the dataset.
---

## Contributors

This project was developed as part of BHDS 2010 – Statistical Programming for Health Data Science at Brown University, Fall 2026.

- **Wilex Roger:** Data preparation, exploratory data analysis, user interface, and clinical visualizations.
- **Asma Salamah:** Descriptive statistics, Pearson correlation analysis, scatterplot layout improvements, and CSV download features.

## Project Links

- [GitHub Repository](https://github.com/asma206/BHDS2010_ShinyApp)
- [Current Hosted Application](https://wilex-roger.shinyapps.io/Heart/)

## References

- [UCI Machine Learning Repository – Heart Disease Dataset](https://doi.org/10.24432/C52P4X)
- [Posit – Shiny for R](https://shiny.posit.co/r/)

## Limitations

The application is intended for exploratory analysis and educational purposes, not for clinical diagnosis. The analysis is based on 297 complete patient records from a historical dataset. Correlation results describe associations and do not establish causation.
## Dynamic HTML Report

The application allows users to download a personalized HTML report based on their selected age range and clinical variables.

The report includes:

- Selected age range and sample size.
- Descriptive statistics for key clinical variables.
- Scatterplot based on the selected variables.
- Pearson correlation results, p-value, and 95% confidence interval.
- Study limitations and data source.

The report is generated dynamically using R Markdown, parameterized reports, and Shiny's downloadHandler function.