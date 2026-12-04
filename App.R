library(tidyverse)
library(bslib)
library(lubridate)
library(visdat)
library(shiny)
library(janitor)
library(forcats)
library(DT)
library(plotly)

# Import data into the Shiny app
heart <- read_csv("heart_disease_cleveland_labeled.csv", show_col_types = FALSE)

# Data cleaning by renaming variables to be more human-readable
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
  mutate(
    # Change character columns to factors
    across(where(is.character), as.factor),
    
    # Create binary factor for heart disease presence
    heart_disease_binary = factor(
      as.character(if_else(heart_disease_severity == 0, 0, 1)),
      levels = c(0, 1),
      labels = c("Absent", "Present")
    ),
    
    # Turn heart disease severity into an ordered factor
    heart_disease_severity = factor(
      as.character(heart_disease_severity),
      levels = c(0, 1, 2, 3, 4),
      labels = c("No Disease", "Severity 1", "Severity 2", "Severity 3", "Severity 4"),
      ordered = TRUE
    )
  ) %>%
  # Drop the six rows with missing values
  na.omit()


# Exploratory Data Analysis -------------------------------------------------------------

plot_one <- heart %>%
  count(sex, heart_disease_severity) %>% 
  complete(sex, heart_disease_severity, fill = list(n = 0)) %>%
  mutate(heart_prop = n / sum(n), .by = sex) %>%
  ggplot(aes(x = heart_disease_severity, y = heart_prop, fill = sex)) +
  geom_col(
    position = position_dodge(width = 0.8, preserve = "single"),
    width = 0.72
  ) +
  geom_text(
    aes(label = scales::percent(heart_prop, accuracy = 0.1)),
    position = position_dodge(width = 0.8),
    vjust = -0.4,
    size = 3.2,
    fontface = "bold",
    color = "gray25"
  ) +
  scale_y_continuous(
    labels = scales::percent_format(),
    expand = expansion(mult = c(0, 0.12))
  ) +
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

# Mean blood cholesterol level by sex and severity
heart %>%
  group_by(sex, heart_disease_severity) %>%
  summarise(mean_cholest = mean(cholesterol), .groups = "drop")

# Boxplot with point distribution by sex and severity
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

# Boxplot by binary heart disease status and sex
heart %>%
  ggplot(aes(heart_disease_binary, cholesterol, color = sex, fill = sex)) +
  geom_boxplot(
    outlier.shape = NA,
    position = position_dodge(width = 0.75)
  ) +
  geom_point(
    position = position_jitterdodge(jitter.width = 0.75, dodge.width = 0.75),
    alpha = 0.75
  ) +
  stat_summary(
    geom = "point",
    shape = 18,
    size = 3.5,
    position = position_dodge(width = 0.75),
    fun = mean,
    color = "red",
    show.legend = FALSE
  ) +
  scale_color_manual(values = c("Female" = "#D95F02", "Male" = "#1B9E77")) +
  scale_fill_manual(values = c("Female" = "#D95F02", "Male" = "#1B9E77")) +
  labs(
    title = "Blood Serum Cholesterol by Absence/Presence of Heart Disease and Sex",
    subtitle = "Boxes show median and IQR; red diamonds indicate group means",
    x = "Patient Heart Disease Status",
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

# Kernel density distribution of cholesterol by severity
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

# Fasting blood sugar status by heart disease presence
heart %>%
  count(heart_disease_binary, fasting_bs_over_120) %>%
  group_by(heart_disease_binary) %>%
  mutate(
    pct   = n / sum(n),
    label = paste0(scales::percent(pct, accuracy = 0.1), "\n(n = ", n, ")")
  ) %>%
  ungroup() %>%
  ggplot(aes(
    x    = heart_disease_binary, 
    y    = pct, 
    fill = fasting_bs_over_120
  )) +
  geom_col(width = 0.55, color = "white", linewidth = 0.8) +
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5),
    color    = "white",
    fontface = "bold",
    size     = 3.8
  ) +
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

# Correlation between cholesterol and blood pressure across severity
heart %>%
  ggplot(aes(
    x = resting_bp, 
    y = cholesterol, 
    fill = heart_disease_severity,
    size = max_heart_rate
  )) +
  geom_point(
    shape = 21,
    color = "black",
    stroke = 0.4,
    alpha = 0.75,
    position = position_jitter(width = 1.5, height = 1.5, seed = 123)
  ) +
  scale_size(range = c(1, 5.5)) +
  scale_fill_brewer(palette = "YlOrRd") +
  labs(
    title = "Cholesterol and Resting Blood Pressure Across Heart Disease Severity",
    subtitle = "Point color indicates disease severity; point size scales with max heart rate",
    x = "Resting Blood Pressure (mm Hg)",
    y = "Serum Cholesterol (mg/dL)"
  ) +
  theme_minimal() +
  theme(legend.position = "none")


# Shiny App Section ---------------------------------------------------------------------

# Identify numeric and categorical column names cleanly
num_data <- heart %>% select(where(is.numeric))
cat_vars <- heart %>% select(where(is.factor)) %>% names()


# Enable thematic
thematic::thematic_shiny(font = "auto")

# Change ggplot2's default "gray" theme
theme_set(theme_bw(base_size = 16))

# UI code ---------------------------------------------------------------------------------

ui <- page_sidebar(
  title = "Heart Disease Clinical Exploration",
  theme = bs_theme(bootswatch = "flatly"),
  
  # 1. GLOBAL LEFT SIDEBAR (Applies across all tabs)
  sidebar = sidebar(
    title = "Global Cohort Filter",
    width = 280,
    sliderInput(
      "age",
      "Patient Age Range:",
      min = min(heart$age),
      max = max(heart$age),
      value = c(min(heart$age), max(heart$age)),
      step = 1
    ),
    hr(),
    helpText("Adjusting the age range updates all charts and tables across every tab."),
    hr(),
    downloadButton(
      "download_report",
      "Download Report (HTML)",
      class = "btn-success"
    )
  ),
  
  hr(),
  
  # Author attribution pushed to the bottom of the sidebar
  div(
    class = "mt-auto pt-3 border-top small text-muted",
    "Created by Wilex & Asma"
  ),
  
  # Global Dark Mode Toggle
  div(
    class = "d-flex justify-content-between align-items-center",
    span("Theme Mode:"),
    input_dark_mode(id = "dark_mode", mode = "light")
  ),
  
  # 2. MAIN NAVIGATION TABS (Each tab has its own collapsible right sidebar)
  navset_card_underline(
    id = "main_tabs",
    title = "Clinical Visualizations",
    
    # TAB 1: Overview & Interactive Dataset
    nav_panel(
      title = "Overview & Data",
      value = "tab_overview",
      layout_sidebar(
        fillable = FALSE,
        sidebar = sidebar(
          title = "Overview Options",
          position = "right",
          width = 270,
          radioButtons(
            "overview_metric",
            "Bar Chart Breakdown:",
            choices = c(
              "Disease Severity by Sex"          = "severity_sex",
              "Fasting Blood Sugar (>120 mg/dL)" = "fbs_status"
            ),
            selected = "severity_sex"
          )
        ),
        layout_columns(
          col_widths = c(12, 12),
          card(
            full_screen = TRUE,
            card_header("Cohort Proportions"),
            plotlyOutput("overview_plot", height = "380px")
          ),
          card(
            full_screen = TRUE,
            card_header(
              "Filtered Patient Dataset",
              downloadButton(
                "download_filtered_data",
                "Download CSV",
                class = "btn-sm"
              )
            ),
           
DTOutput("my_table"),
            card_footer("Source: UCI Cleveland Heart Disease Dataset (n = 297 complete cases)")
          ),
          card(
            full_screen = TRUE,
            card_header(
              "Descriptive Statistics",
              downloadButton(
                "download_summary_stats",
                "Download Statistics (CSV)",
                class = "btn-sm"
              )
            ),
            tableOutput("descriptive_stats"),
            card_footer("Statistics update based on the selected age range.")
          )
        )
      )
    ),
    
    # TAB 2: Cholesterol Distributions
    nav_panel(
      title = "Cholesterol Analysis",
      value = "tab_chol",
      layout_sidebar(
        sidebar = sidebar(
          title = "Distribution Options",
          position = "right",
          width = 270,
          radioButtons(
            "chol_group",
            "Group Cholesterol By:",
            choices = c(
              "Heart Disease Severity (5 Levels)" = "heart_disease_severity",
              "Heart Disease Status (Binary)"     = "heart_disease_binary"
            ),
            selected = "heart_disease_severity"
          ),
          radioButtons(
            "chol_geom",
            "Distribution Style:",
            choices = c(
              "Boxplot + Jittered Points (by Sex)" = "boxplot",
              "Kernel Density Curves"              = "density"
            ),
            selected = "boxplot"
          )
        ),
        card(
          full_screen = TRUE,
          card_header("Blood Serum Cholesterol Distribution"),
          plotOutput("chol_plot", height = "520px")
        )
      )
    ),
    
    # TAB 3: Custom Scatter / Bubble Explorer
    nav_panel(
      title = "Bivariate Explorer",
      value = "tab_explore",
      layout_sidebar(
        sidebar = sidebar(
          title = "Plot Options",
          position = "right",
          width = 280,
          varSelectInput(
            "var_x",
            "Explanatory Variable (X):",
            data = num_data,
            selected = "resting_bp"
          ),
          varSelectInput(
            "var_y",
            "Response Variable (Y):",
            data = num_data,
            selected = "cholesterol"
          ),
          selectizeInput(
            inputId = "vars",
            label = "Stratify by up to 2 Categories (1st = Color, 2nd = Facet):",
            choices = cat_vars,
            selected = c("heart_disease_severity"),
            multiple = TRUE,
            options = list(
              maxItems = 2,
              placeholder = "Choose up to 2 categorical variables..."
            )
          ),
          checkboxInput("add_trend", "Show Linear Trend Line", value = FALSE)
        ),
        card(
          full_screen = TRUE,
          height = "600px",
          fill = FALSE,
          card_header("Interactive Clinical Variable Explorer"),
          plotlyOutput("explore_plot", height = "520px")
        ),
        card(
          full_screen = TRUE,
          height = "280px",
          fill = FALSE,
          card_header("Pearson Correlation Analysis"),
          tableOutput("correlation_results"),
          textOutput("correlation_interpretation")
        )
      )
    )
  )
)







## Server code--------------------------------------------

server <- function(input, output, session) {
  
  # 1. Reactive filtered dataset driven by global Age slider
  filtered_heart <- reactive({
    req(input$age)
    heart %>%
      filter(age >= input$age[1], age <= input$age[2])
  })
  
  # 2. Prevent var_x and var_y from selecting the exact same variable
  observeEvent(input$var_x, {
    available_y <- num_data %>%
      select(-all_of(as.character(input$var_x)))
    
    current_y <- if (!is.null(input$var_y) && as.character(input$var_y) != as.character(input$var_x)) {
      as.character(input$var_y)
    } else {
      names(available_y)[1]
    }
    
    updateVarSelectInput(
      session = session,
      inputId = "var_y",
      data = available_y,
      selected = current_y
    )
  })
  
  # 3. TAB 1: Interactive Data Table
  output$my_table <- renderDT({
    datatable(
      filtered_heart(),
      options = list(pageLength = 5, scrollX = TRUE),
      rownames = FALSE
    )
  })
  # Descriptive Statistics
  summary_stats <- reactive({
    
    df <- filtered_heart()
    req(nrow(df) > 0)
    
    variables <- c(
      "age",
      "cholesterol",
      "resting_bp",
      "max_heart_rate",
      "st_depression"
    )
    
    data.frame(
      Variable = c(
        "Age",
        "Cholesterol",
        "Resting Blood Pressure",
        "Maximum Heart Rate",
        "ST Depression"
      ),
      N = sapply(df[variables], function(x) sum(!is.na(x))),
      Mean = sapply(df[variables], mean, na.rm = TRUE),
      SD = sapply(df[variables], sd, na.rm = TRUE),
      Median = sapply(df[variables], median, na.rm = TRUE),
      IQR = sapply(df[variables], IQR, na.rm = TRUE)
    )
    
  })
  
  # Display descriptive statistics
  output$descriptive_stats <- renderTable({
    summary_stats()
  }, digits = 2, rownames = FALSE)
  
  
  # 4. TAB 1: Overview Plotly Chart
  output$overview_plot <- renderPlotly({
    df <- filtered_heart()
    req(nrow(df) > 0)
    
    if (input$overview_metric == "severity_sex") {
      p <- df %>%
        count(sex, heart_disease_severity) %>%
        complete(sex, heart_disease_severity, fill = list(n = 0)) %>%
        mutate(heart_prop = n / sum(n), .by = sex) %>%
        ggplot(aes(
          x = heart_disease_severity,
          y = heart_prop,
          fill = sex,
          text = paste0(
            "Sex: ", sex, "<br>",
            "Severity: ", heart_disease_severity, "<br>",
            "Share: ", scales::percent(heart_prop, accuracy = 0.1), " (n = ", n, ")"
          )
        )) +
        geom_col(position = position_dodge(width = 0.8, preserve = "single"), width = 0.72) +
        scale_y_continuous(labels = scales::percent_format()) +
        scale_fill_manual(values = c("Female" = "#D95F02", "Male" = "#1B9E77")) +
        labs(
          title = "Heart Disease Severity by Sex (Within-Sex %)",
          x = "Heart Disease Severity",
          y = "Percentage Within Sex",
          fill = "Sex"
        ) 
      
      legend_title <- "<b>Sex:</b> "
    } else {
      p <- df %>%
        count(heart_disease_binary, fasting_bs_over_120) %>%
        group_by(heart_disease_binary) %>%
        mutate(pct = n / sum(n)) %>%
        ungroup() %>%
        ggplot(aes(
          x = heart_disease_binary,
          y = pct,
          fill = fasting_bs_over_120,
          text = paste0(
            "Heart Disease: ", heart_disease_binary, "<br>",
            "Fasting Blood Sugar: ", fasting_bs_over_120, "<br>",
            "Share: ", scales::percent(pct, accuracy = 0.1), " (n = ", n, ")"
          )
        )) +
        geom_col(width = 0.5, color = "white") +
        scale_y_continuous(labels = scales::percent_format()) +
        scale_fill_manual(values = c("<= 120 mg/dl" = "#7F8C8D", "> 120 mg/dl" = "#0072B2")) +
        labs(
          title = "Fasting Blood Sugar (>120 mg/dL) by Disease Status",
          x = "Heart Disease Status",
          y = "Proportion of Patients",
          fill = "Fasting Blood Sugar"
        ) 
      
      legend_title <- "<b>Fasting Blood Sugar:</b> "
    }
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        margin = list(t = 80),
        title = list(y = 0.95, x = 0.01),
        legend = list(
          orientation = "h",
          x = 0,
          y = 1.08,
          title = list(text = legend_title)
        )
      )
  })
  
  
  # 5. TAB 2: Cholesterol Boxplot vs Density Plot
  output$chol_plot <- renderPlot({
    df <- filtered_heart()
    req(nrow(df) > 0, input$chol_group, input$chol_geom)
    
    group_sym <- sym(input$chol_group)
    x_label <- if (input$chol_group == "heart_disease_severity") {
      "Patient Heart Disease Severity"
    } else {
      "Heart Disease Status"
    }
    
    if (input$chol_geom == "boxplot") {
      ggplot(df, aes(x = !!group_sym, y = cholesterol, color = sex, fill = sex)) +
        geom_boxplot(outlier.shape = NA, alpha = 0.2, width = 0.65, position = position_dodge(0.75)) +
        geom_jitter(position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.75), alpha = 0.45, size = 1.8) +
        stat_summary(
          fun = mean, geom = "point", shape = 18, size = 3.8, color = "black",
          position = position_dodge(0.75), show.legend = FALSE
        ) +
        scale_color_manual(values = c("Female" = "#D95F02", "Male" = "#1B9E77")) +
        scale_fill_manual(values = c("Female" = "#D95F02", "Male" = "#1B9E77")) +
        labs(
          title = paste("Serum Cholesterol by", x_label, "and Sex"),
          subtitle = "Boxes show median and IQR; black diamonds indicate group means",
          x = x_label,
          y = "Blood Serum Cholesterol (mg/dL)",
          color = "Sex",
          fill = "Sex"
        ) +
        
        theme(plot.title = element_text(face = "bold"), legend.position = "top")
    } else {
      ggplot(df, aes(x = cholesterol, color = !!group_sym, fill = !!group_sym)) +
        geom_density(linewidth = 1.1, alpha = 0.15) +
        geom_rug(alpha = 0.5, length = unit(0.03, "npc")) +
        scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
        scale_color_viridis_d(option = "D", end = 0.9) +
        scale_fill_viridis_d(option = "D", end = 0.9) +
        labs(
          title = paste("Cholesterol Kernel Density by", x_label),
          subtitle = "Curves show smoothed distributions; bottom ticks indicate individual patients",
          x = "Blood Serum Cholesterol (mg/dL)",
          y = "Density",
          color = x_label,
          fill = x_label
        ) +
        theme(plot.title = element_text(face = "bold"), legend.position = "top")
    }
  })
  
  # 6. TAB 3: Dynamic Bivariate Explorer
  bivariate_plot <- reactive({
    df <- filtered_heart()
    req(nrow(df) > 0, input$var_x, input$var_y, input$var_x != input$var_y)
    
    # Helper to turn "resting_bp" into "Resting Bp"
    clean_label <- function(x) {
      stringr::str_to_title(gsub("_", " ", x))
    }
    
    x_name <- rlang::as_name(input$var_x)
    y_name <- rlang::as_name(input$var_y)
    cats   <- input$vars
    
    # Build base plot with light jitter to reduce overlapping points
    if (length(cats) >= 1) {
      color_sym <- sym(cats[1])
      p <- ggplot(df, aes(x = !!input$var_x, y = !!input$var_y, color = !!color_sym)) +
        geom_jitter(width = 0.4, height = 0.4, size = 2.6, alpha = 0.75) +
        scale_color_viridis_d(option = "D", end = 0.9) +
        labs(color = clean_label(cats[1]))
    } else {
      p <- ggplot(df, aes(x = !!input$var_x, y = !!input$var_y)) +
        geom_jitter(width = 0.4, height = 0.4, size = 2.6, alpha = 0.75, color = "#0072B2")
    }
    
    # Add faceting if a 2nd categorical variable is chosen
    if (length(cats) == 2) {
      facet_sym <- sym(cats[2])
      p <- p + facet_wrap(vars(!!facet_sym))
    }
    
    # Optional linear regression trend line
    if (isTRUE(input$add_trend)) {
      p <- p + geom_smooth(method = "lm", se = FALSE, linewidth = 0.9)
    }
    
    p <- p +
      labs(
        title = paste(clean_label(y_name), "vs.", clean_label(x_name)),
        x = clean_label(x_name),
        y = clean_label(y_name)
      ) 
    
    p
  })
  
  # Display the interactive bivariate plot
  output$explore_plot <- renderPlotly({
    p <- bivariate_plot()
    cats <- input$vars
    
    clean_label <- function(x) {
      stringr::str_to_title(gsub("_", " ", x))
    }
    
    ggplotly(p) %>%
      layout(
        # Add top margin so title and horizontal legend never collide
        margin = list(t = 85, b = 70, l = 80, r = 200),
        title = list(y = 0.96, x = 0.01),
        legend = list(
          font = list(size = 12),
          orientation = "v",
          x = 1.02,
          y = 1,
          xanchor = "left",
          yanchor = "top",
          title = list(
            text = ifelse(length(cats) >= 1,
                          clean_label(cats[1]), ""),
            font = list(size = 13)
      )))
  })
  # Interactive Pearson Correlation Analysis
  correlation_test <- reactive({
    
    df <- filtered_heart()
    req(input$var_x, input$var_y)
    
    x <- df[[input$var_x]]
    y <- df[[input$var_y]]
    
    validate(
      need(is.numeric(x) && is.numeric(y),
           "Please select two numeric variables."),
      need(input$var_x != input$var_y,
           "Please select two different variables.")
    )
    
    valid <- is.finite(x) & is.finite(y)
    x <- x[valid]
    y <- y[valid]
    
    validate(
      need(length(x) >= 4,
           "At least four complete observations are required."),
      need(sd(x) > 0 && sd(y) > 0,
           "Both variables must have nonzero variability.")
    )
    
    list(
      n = length(x),
      test = cor.test(x, y, method = "pearson")
    )
  })
  
  output$correlation_results <- renderTable({
    
    result <- correlation_test()
    test <- result$test
    
    data.frame(
      N = result$n,
      Pearson_r = round(unname(test$estimate), 3),
      P_value = format.pval(test$p.value, digits = 3, eps = 0.001),
      CI_Lower = round(test$conf.int[1], 3),
      CI_Upper = round(test$conf.int[2], 3)
    )
    
  }, digits = 3, rownames = FALSE)
  
  output$correlation_interpretation <- renderText({
    
    result <- correlation_test()
    r <- unname(result$test$estimate)
    
    direction <- if (r > 0) {
      "positive"
    } else if (r < 0) {
      "negative"
    } else {
      "zero"
    }
    
    paste0(
      "Pearson's r = ", round(r, 3),
      " indicates a ", direction,
      " linear correlation. ",
      "Results are based on all complete observations ",
      "within the selected age range, regardless of ",
      "plot grouping. Correlation does not imply causation."
    )
  })
  # Download filtered patient data
  # Download dynamic R Markdown report
  output$download_report <- downloadHandler(
    filename = function() {
      paste0("Heart_Disease_Report_", Sys.Date(), ".html")
    },
    content = function(file) {
      
      # Create a temporary copy of the report
      report_dir <- tempfile("heart_report_")
      dir.create(report_dir)
      
      on.exit(
        unlink(report_dir, recursive = TRUE),
        add = TRUE
      )
      
      temp_report <- file.path(report_dir, "report.Rmd")
      
      file.copy("report.Rmd", temp_report, overwrite = TRUE)
      
      # Get Pearson correlation results
      result <- correlation_test()
      test <- result$test
      
      correlation_table <- data.frame(
        N = result$n,
        Pearson_r = round(unname(test$estimate), 3),
        P_value = format.pval(
          test$p.value, digits = 3, eps = 0.001
        ),
        CI_Lower = round(test$conf.int[1], 3),
        CI_Upper = round(test$conf.int[2], 3)
      )
      
      # Pass reactive results to R Markdown
      params <- list(
        age_range = input$age,
        sample_size = nrow(filtered_heart()),
        summary_table = summary_stats(),
        x_variable = as.character(input$var_x),
        y_variable = as.character(input$var_y),
        correlation_table = correlation_table,
        scatter_plot = bivariate_plot()
      )
      
      # Generate the downloadable report
      rmarkdown::render(
        input = temp_report,
        output_file = file,
        output_format = "html_document",
        params = params,
        envir = new.env(parent = globalenv()),
        quiet = TRUE
      )
    },
    contentType = "text/html"
  )
  output$download_filtered_data <- downloadHandler(
    filename = function() {
      paste0("filtered_heart_data_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(
        filtered_heart(),
        file,
        row.names = FALSE
      )
    }
  )
  # Download descriptive statistics
  output$download_summary_stats <- downloadHandler(
    filename = function() {
      paste0("summary_statistics_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(
        summary_stats(),
        file,
        row.names = FALSE
      )
    }
  )
}

shinyApp(ui, server)


