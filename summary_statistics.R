# Heart Disease - Summary Statistics
# BHDS 2010 Shiny App Project

library(dplyr)

# Load the dataset
url <- "https://archive.ics.uci.edu/ml/machine-learning-databases/heart-disease/processed.cleveland.data"

heart <- read.csv(url, header = FALSE, na.strings = "?")

colnames(heart) <- c(
  "age", "sex", "cp", "trestbps", "chol",
  "fbs", "restecg", "thalach", "exang",
  "oldpeak", "slope", "ca", "thal", "num"
)

# Create heart disease status
heart$disease_status <- factor(
  ifelse(heart$num == 0, "No Disease", "Disease Present")
)

# Calculate summary statistics
heart_summary <- heart %>%
  group_by(disease_status) %>%
  summarise(
    Count = n(),
    Mean_Age = round(mean(age, na.rm = TRUE), 2),
    Mean_Cholesterol = round(mean(chol, na.rm = TRUE), 2),
    Mean_BP = round(mean(trestbps, na.rm = TRUE), 2),
    Mean_Heart_Rate = round(mean(thalach, na.rm = TRUE), 2),
    .groups = "drop"
  )

print(heart_summary)