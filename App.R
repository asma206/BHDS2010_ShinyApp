
library(tidyverse)
library(bslib)
library(Hmisc)
library(lubridate)
library(visdat)
library(shiny)
library(janitor)
library(forcats)

# import into the shiny app the data data

heart <- read_csv("heart_disease_cleveland_labeled.csv", show_col_types = FALSE)

# Data Cleaning By  renaming variables to be more human readable
heart <- heart %>%
  rename(
    age                     = age,
    sex                     = sex,
    chest_pain_type         = cp,
    resting_bp              = trestbps,
    cholesterol             = chol,
    fasting_bs_over_120     = fbs,
    resting_ecg             = restecg,
    max_heart_rate          = thalach,
    exercise_angina         = exang,
    st_depression           = oldpeak,
    st_slope                = slope,
    num_vessels_colored     = ca,
    thalalassemia           = thal,
    heart_disease_severity  = num
  ) %>%
  
  # change Character to factor
  mutate(
    across(where(~is.character(.x)), as.factor),
    
    # Create a new columns that is binary for heart disease of not
    
    heart_disease_binary = factor( as.character(
      if_else(heart_disease_severity == 0, 0, 1)),
      levels = c(0, 1),
      labels = c("Absent", "Present") ),
    
    # Turn Heart Disease Severity into factor an ordered factor
    heart_disease_severity = factor(
      as.character(heart_disease_severity),
      levels = c(0, 1, 2, 3, 4),
      labels = c("No Disease", "Severity 1",
                 "Severity 2", "Severity 3", "Severity 4"),
      ordered = TRUE),
    # Data had six missing values, I drops them from the dataset
  ) %>%
  na.omit()


# EXploratory Data Analysis-------------------------------------------------------------


# this chcuk code identify the proportion of people with varying heart issues
# with varying severity.. 0 means to issues 1: lowest severity to 4: highest
heart %>%
  count(sex, heart_disease_severity) %>%
  # Ensure Severity 4 shows 0% for Female instead of dropping the group
  complete(sex, heart_disease_severity, fill = list(n = 0)) %>%
  # Calculate proportion WITHIN each sex rather than across the whole dataset
  mutate(heart_prop = n / sum(n), .by = sex) %>%
  ggplot(aes(x = heart_disease_severity, y = heart_prop, fill = sex)) +
  geom_col(
    position = position_dodge(width = 0.8, preserve = "single"),
    width = 0.72
  ) +
  # Add clean percentage labels above each bar
  geom_text(
    aes(label = scales::percent(heart_prop, accuracy = 0.1)),
    position = position_dodge(width = 0.8),
    vjust = -0.4,
    size = 3.2,
    fontface = "bold",
    color = "gray25"
  ) +
  # Format y-axis as percentages and add headroom for labels
  scale_y_continuous(
    labels = scales::percent_format(),
    expand = expansion(mult = c(0, 0.12))
  ) +
  # High-contrast, colorblind-safe colors (matching your later boxplots)
  scale_fill_manual(values = c("Female" = "#D95F02", "Male" = "#1B9E77")) +
  labs(
    title = "Heart Disease Severity Distribution by Sex",
    subtitle = "Percentage of patients within each sex category (n = 297)",
    x = "Heart Disease Severity",
    y = "Percentage Within Sex",
    fill = "Sex"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray40", size = 10),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "top"
  )

# this code chunk identify the people (by sex) with varying heart severity 
# Calculate the mean blood cholesterol level
heart %>%
  group_by(sex, heart_disease_severity, .groups = "drop_last") %>%
  summarise(mean_cholest = mean(cholesterol)) %>%
  ungroup() 


# The plot Below  is an extension of boxplot with point distribution by sex of Cholesterol levels
# based on different heart severity issues
heart %>%
  ggplot(aes(
    x = heart_disease_severity, 
    y = cholesterol, 
    color = sex, 
    fill = sex
  )) +
  
  geom_boxplot(
    outlier.shape = NA, 
    alpha = 0.2, 
    width = 0.65,
    position = position_dodge(width = 0.75)
  ) +
  
  geom_jitter(
    position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.75),
    alpha = 0.45,
    size = 1.5
  ) +
  
  stat_summary(
    fun = mean,
    geom = "point",
    shape = 18,       
    size = 3.5,
    color = "black",
    position = position_dodge(width = 0.75),
    show.legend = FALSE
  ) +
  
  scale_color_manual(values = c("Female" = "#D95F02", "Male" = "#1B9E77")) +
  scale_fill_manual(values = c("Female" = "#D95F02", "Male" = "#1B9E77")) +
  
  labs(
    title = "Blood Serum Cholesterol by Heart Disease Severity and Sex",
    subtitle = "Boxes show median and IQR; black diamonds indicate group means",
    x = "Patient Heart Disease Severity",
    y = "Blood Serum Cholesterol (mg/dL)",
    color = "Sex",
    fill = "Sex"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray40", size = 10),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "top"
  )


# The plots below shows the distribution of blood serum on patients based on whether they
# have heart disease or no heart disease


heart %>%
  ggplot(aes(heart_disease_binary,cholesterol, color = sex, fill = sex)) +
  geom_boxplot(outlier.shape = NA,
               position = position_dodge(width = 0.75)) +
  geom_point(position = position_jitterdodge(jitter.width = 0.75, dodge.width = 0.75), alpha = 0.75) +
  stat_summary(
    geom = "point",
    shape = 18,
    size = 3.5,
    position = position_dodge(width = 0.75),
    fun = mean,
    size = 2.5,
    color ="red",
    show.legend = FALSE
  ) +
  scale_color_manual(values = c("Female" = "#D95F02", "Male" = "#1B9E77")) +
  scale_fill_manual(values = c("Female" = "#D95F02", "Male" = "#1B9E77")) +
  labs(
    title = "Blood Serum Cholesterol by Absence/Presence of Heart Disease and Sex",
    subtitle = "Boxes show median and IQR; black diamonds indicate group means",
    x = "Patient Heart Disease Severity",
    y = "Blood Serum Cholesterol (mg/dL)",
    color = "Sex",
    fill = "Sex"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray40", size = 10),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    legend.position = "top"
  )


# The plot belows shoes the distribution of blood serum cholesterol by heart disease severity  

heart %>%
  ggplot(aes(
    x = cholesterol, 
    color = heart_disease_severity, 
    fill = heart_disease_severity
  )) +
  
  geom_density(linewidth = 1.1, alpha = 0.12) +
  
  geom_rug(alpha = 0.5, length = unit(0.03, "npc")) +
  
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  
  scale_color_viridis_d(option = "D", end = 0.9) +
  scale_fill_viridis_d(option = "D", end = 0.9) +
  
  labs(
    title = "Distribution of Blood Serum Cholesterol by Heart Disease Severity",
    subtitle = "Kernel density estimates with individual patient observations along the axis",
    x = "Blood Serum Cholesterol (mg/dL)",
    y = "Density",
    color = "Disease Severity",
    fill = "Disease Severity"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    plot.subtitle = element_text(color = "gray40", size = 10),
    panel.grid.minor = element_blank(),
    legend.position = "top"
  )



# This code chunk display fasting blood sugar level by status of disease present

heart %>%
  count(heart_disease_binary, fasting_bs_over_120) %>%
  group_by(heart_disease_binary) %>%
  mutate(
    # add a percent column
    pct   = n / sum(n),
    # add column for sample size and percentage labels
    label = paste0(scales::percent(pct, accuracy = 0.1), "\n(n = ", n, ")")
  ) %>%
  ungroup() %>%
  ggplot(aes(
    x    = heart_disease_binary, 
    y    = pct, 
    fill = fasting_bs_over_120
  )) +
  
  geom_col(width = 0.55, color = "white", linewidth = 0.8) +
  # Direct percentage and sample size labels centered in each bar
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5),
    color    = "white",
    fontface = "bold",
    size     = 3.8
  ) +
  # Format y-axis as percentages and remove bottom gap
  scale_y_continuous(
    labels = scales::percent_format(),
    expand = expansion(mult = c(0, 0.05))
  ) +
  
  scale_fill_manual(
    values = c("<= 120 mg/dl" = "#7F8C8D", "> 120 mg/dl" = "#0072B2")
  ) +
  
  labs(
    title    = "Fasting Blood Sugar Status by Heart Disease Presence",
    subtitle = "Percentage and patient count within each heart disease group",
    x        = "Heart Disease Status",
    y        = "Proportion of Patients",
    fill     = "Fasting Blood Sugar"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title         = element_text(face = "bold"),
    plot.subtitle      = element_text(color = "gray40", size = 10),
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    legend.position    = "top"
  )




# This Plot below is trying to trying to find correlation between cholesterol  and
# blood pressure across heart condition severity


heart %>%
  ggplot(aes(x = resting_bp, 
             y = cholesterol, 
             fill = heart_disease_severity,
             size = max_heart_rate)) +
  geom_point(shape = 21,
             color = "black",
             stroke = 0.4,
             alpha = 0.75,
             position = position_jitter(width = 1.5, height = 1.5, seed = 123)) +
  scale_size(range = c(1, 5.5)) +
  scale_fill_brewer(palette = "YlOrRd") +
  labs(
    title = "Cholesterol and Resting Blood Pressure Across Heart Disease Severity",
    subtitle = "Point color indicates disease severity (yellow = none to dark red = severe); point size scales with max heart rate",
    x = "Resting Blood Pressure (mm Hg)",
    y = "Serum Cholesterol (mg/dL)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


#  End of Exploratory Analysis------------------------------------------------------------------------







# Code for the Shiny App --------------------------------------------------------------------------


# Create this variable to allow users to select categorical variables in the UI
cat_vars <- heart %>%
  select(where(~ is.factor(.x) || is.character(.x))) %>%
  names()


# Code for the UI
ui <- page_sidebar(
  
  # Main Title of the app
  title = " Heart Disease Exploration",
  
  # Contents of the sidebar
  sidebar = sidebar(
    #sidebar title
    title = "Explore the Dataset",
    
    # Input to allow users to select x variable
    varSelectInput(
      "var_x",
      "Select Explanatory Variable",
      select_if(heart, is.numeric)
    ),
    
    # Input to allow users to select y variable
    varSelectInput(
      "var_y",
      "Select Reponse Variable",
      select_if(heart, is.numeric)
    ),
    # Input to allow user to select range for age
    
    sliderInput(
      "age",
      "Age Range",
      min = 29,
      max = 77,
      value = c(30, 40),
      step = 5
    ),
    
    # Input to allow Users to stratify data
    
    selectizeInput(
      inputId = "vars",
      label = "Select any two categorical variables:",
      choices = cat_vars,
      selected = NULL,
      multiple = TRUE,
      options = list(
        maxItems = 2,
        placeholder = "Click to choose 2 variables..."
      )
    )
    
  ),
  
  
  navset_card_underline(
    title = "Visualization",
    nav_panel(
      "Panel One",
      card(
        card_header("Heart Disease Distribution"),
        plotOutput("disease_distribution")
      ),
      card(
        card_header("Patient Summary Statistics"),
        tableOutput("patient_summary")
      )
    ),
    nav_panel("Panel Two", plotOutput("bill_depth")),
    nav_panel("Pannel Three", plotOutput("body_mass"))
  )
)





# Code for server below

server <- function(input, output, session) {
  
  # Filter data based on the selected age range
  filtered_data <- reactive({
    
    heart %>%
      filter(
        age >= input$age[1],
        age <= input$age[2]
      )
  })
    # Interactive scatter plot
    output$bill_depth <- renderPlot({
      
      ggplot(
        filtered_data(),
        aes(x = !!input$var_x, y = !!input$var_y) )+
        geom_point(color = "steelblue", alpha = 0.6) +
        labs(
          title = paste(
            as.character(input$var_y),
            "vs.",
            as.character(input$var_x)
          ),
          x = as.character(input$var_x),
          y = as.character(input$var_y)
        ) +
        theme_minimal()
      
    })
    # Cholesterol distribution by heart disease status
    output$body_mass <- renderPlot({
      
      ggplot(
        filtered_data(),
        aes(x = heart_disease_severity, y = cholesterol)
      ) +
        geom_boxplot(fill = "lightblue", na.rm = TRUE) +
        labs(
          title = "Cholesterol by Heart Disease Severity",
          x = "Heart Disease Severity",
          y = "Cholesterol (mg/dL)"
        ) +
        theme_minimal()
      
    })
    # Heart Disease Distribution
    output$disease_distribution <- renderPlot({
      
      ggplot(
        filtered_data(),
        aes(x = heart_disease_binary, fill = heart_disease_binary)
      ) +
        geom_bar() +
        labs(
          title = "Heart Disease Distribution",
          x = "Heart Disease Status",
          y = "Number of Patients"
        ) +
        theme_minimal() +
        theme(legend.position = "none")
      
    })
    # Interactive Patient Summary Statistics
    output$patient_summary <- renderTable({
      
      filtered_data() %>%
        group_by(heart_disease_binary) %>%
        summarise(
          Count = n(),
          Mean_Age = round(mean(age, na.rm = TRUE), 2),
          Mean_Cholesterol = round(mean(cholesterol, na.rm = TRUE), 2),
          Mean_BP = round(mean(resting_bp, na.rm = TRUE), 2),
          Mean_Heart_Rate = round(mean(max_heart_rate, na.rm = TRUE), 2),
          .groups = "drop"
        )
      
    })
} 
shinyApp(ui, server)
