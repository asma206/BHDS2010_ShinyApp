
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
