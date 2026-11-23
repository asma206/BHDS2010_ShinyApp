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
  "tidyverse", "bslib", "Hmisc", "lubridate", 
  "visdat", "shiny", "janitor", "forcats", "scales"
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

## Step 4: Shiny App Structure & Collaboration To-Do List
The bottom section of the script builds a `bslib::page_sidebar()` UI layout:
* **Sidebar Controls (Completed):**
  * `var_x` & `var_y`: `varSelectInput()` dropdowns to choose numeric explanatory and response variables.
  * `age`: `sliderInput()` filtering patient ages between 29 and 77.
  * `vars`: `selectizeInput()` allowing users to select up to 2 categorical variables for stratification.
* **Main Panel (`navset_card_underline`):** Contains three navigation tabs (`Panel One`, `Panel Two`, `Pannel Three`).

### Next Steps for Partner Hand-Off
* **Implement `server()` logic:** Add a reactive dataset filtered by `input$age` and build `renderPlot()` outputs inside `server()`.
* **Update UI `plotOutput()` IDs:** Replace placeholder IDs (`"bill_depth"`, `"body_mass"`) and populate the empty `card()` containers in `Panel One` to match the server outputs.
* **Minor Cleanup:** Update the second boxplot subtitle (`"black diamonds"`) to match `stat_summary(..., color = "red")`.

