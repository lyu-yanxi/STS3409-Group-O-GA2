# ============================================================
# STS3409 GROUP ASSIGNMENT 2
# ADVANCED STATISTICAL INFERENCE AND ANOMALY DETECTION
# DILI CLIMATE DATA
# ============================================================
# 1. LOAD REQUIRED PACKAGES

library(shiny)
library(bslib)
library(dplyr)
library(ggplot2)
library(plotly)
library(DT)
library(viridis)
library(MASS)
library(tidyr)

# 2. LOAD CLIMATE DATA

climate <- read.csv(
  "dili_daily_clean.csv",
  stringsAsFactors = FALSE,
  check.names = FALSE
)

names(climate) <- tolower(trimws(names(climate)))

print(names(climate))

# 3. DATA PREPROCESSING

climate$date <- as.Date(climate$date)

climate_vars <- c("tmax", "tmin", "prcp", "wind", "srad")

for (v in intersect(climate_vars, names(climate))) {
  climate[[v]] <- as.numeric(climate[[v]])
}

if (!"year" %in% names(climate)) {
  climate$year <- as.numeric(format(climate$date, "%Y"))
}

# Create season if it does not exist

if (!"season" %in% names(climate)) {
  climate$season <- ifelse(
    format(climate$date, "%m") %in%
      c("12", "01", "02", "03", "04"),
    "Wet", "Dry"
  )
}

climate$season <- as.factor(climate$season)

# Create decade

climate$decade <- paste0(
  floor(climate$year / 10) * 10,
  "s"
)

# Climate variables

climate_vars <- intersect(
  climate_vars,
  names(climate)
)

if (length(climate_vars) < 3) {
  stop("At least 3 climate variables are required.")
}


# ============================================================
# 2. USER INTERFACE
# ============================================================

ui <- page_navbar(
  title = "STS3409 | Climate Statistical Dashboard",
  theme = bs_theme(
    version = 5,
    bootswatch = "flatly"
  ),
  
  # ----------------------------------------------------------
  # TAB 1: DATA EXPLORER
  # ----------------------------------------------------------
  
  nav_panel(
    "Data Explorer",
    
    sidebarLayout(
      sidebarPanel(
        selectInput(
          "data_var",
          "Select Climate Variable:",
          choices = climate_vars
        )
      ),
      
      mainPanel(
        h4("Climate Data Summary"),
        DTOutput("data_table"),
        
        h4("Descriptive Statistics"),
        tableOutput("descriptive"),
        
        h4("Climate Distribution"),
        plotlyOutput("data_plot")
      )
    )
  ),
  
  # ----------------------------------------------------------
  # TAB 2: HYPOTHESIS TESTING & ANOVA
  # ----------------------------------------------------------
  
  nav_panel(
    "Hypothesis Testing & ANOVA",
    
    sidebarLayout(
      sidebarPanel(
        selectInput(
          "anova_var",
          "Response Variable:",
          choices = climate_vars
        ),
        
        selectInput(
          "group_var",
          "Grouping Variable:",
          choices = c("season", "decade")
        ),
        
        actionButton(
          "run_anova",
          "Run ANOVA",
          class = "btn-primary"
        )
      ),
      
      mainPanel(
        h4("ANOVA Results"),
        verbatimTextOutput("anova_result"),
        
        h4("Group Comparison"),
        plotlyOutput("anova_plot"),
        
        h4("Interpretation"),
        textOutput("anova_interpretation")
      )
    )
  ),
  
  # ----------------------------------------------------------
  # TAB 3: GENERALIZED LINEAR MODEL
  # ----------------------------------------------------------
  
  nav_panel(
    "GLM Analysis",
    
    sidebarLayout(
      sidebarPanel(
        selectInput(
          "glm_response",
          "Response Variable:",
          choices = climate_vars
        ),
        
        selectInput(
          "glm_predictors",
          "Predictor Variables:",
          choices = climate_vars,
          selected = setdiff(climate_vars, "tmax")[1],
          multiple = TRUE
        ),
        
        selectInput(
          "glm_family",
          "Distribution:",
          choices = c(
            "Normal" = "gaussian",
            "Gamma" = "Gamma",
            "Poisson" = "poisson"
          )
        ),
        
        actionButton(
          "run_glm",
          "Fit GLM",
          class = "btn-primary"
        )
      ),
      
      mainPanel(
        h4("GLM Model Summary"),
        verbatimTextOutput("glm_result"),
        
        h4("Coefficient Estimates"),
        tableOutput("glm_coefficients"),
        
        h4("Model Diagnostics"),
        plotOutput("glm_diagnostic"),
        
        h4("Model Interpretation"),
        textOutput("glm_interpretation")
      )
    )
  ),
  
  # ----------------------------------------------------------
  # TAB 4: OUTLIER DETECTION
  # ----------------------------------------------------------
  
  nav_panel(
    "Outlier Detection",
    
    sidebarLayout(
      sidebarPanel(
        selectInput(
          "outlier_var",
          "Select Climate Variable:",
          choices = climate_vars
        ),
        
        selectInput(
          "outlier_method",
          "Detection Method:",
          choices = c(
            "Z-score",
            "IQR",
            "Mahalanobis Distance"
          )
        ),
        
        actionButton(
          "detect_outliers",
          "Detect Outliers",
          class = "btn-primary"
        )
      ),
      
      mainPanel(
        h4("Outlier Detection Results"),
        verbatimTextOutput("outlier_result"),
        
        h4("Outlier Visualisation"),
        plotlyOutput("outlier_plot"),
        
        h4("Detected Observations"),
        DTOutput("outlier_table")
      )
    )
  ),
  
  # ----------------------------------------------------------
  # TAB 5: ADVANCED VISUALISATION
  # ----------------------------------------------------------
  
  nav_panel(
    "Advanced Visualisation",
    
    sidebarLayout(
      sidebarPanel(
        selectInput(
          "visual_x",
          "X-axis:",
          choices = climate_vars
        ),
        
        selectInput(
          "visual_y",
          "Y-axis:",
          choices = climate_vars,
          selected = climate_vars[2]
        )
      ),
      
      mainPanel(
        h4("Climate Relationship"),
        plotlyOutput("scatter_plot"),
        
        h4("Climate Boxplot"),
        plotlyOutput("box_plot")
      )
    )
  )
)

# ============================================================
# 3. SERVER
# ============================================================

server <- function(input, output, session) {
  
  # ----------------------------------------------------------
  # DATA EXPLORER
  # ----------------------------------------------------------
  
  output$data_table <- renderDT({
    datatable(
      head(climate, 100),
      options = list(
        scrollX = TRUE,
        pageLength = 10
      )
    )
  })
  
  output$descriptive <- renderTable({
    
    x <- climate[[input$data_var]]
    x <- x[is.finite(x)]
    
    data.frame(
      Statistic = c(
        "Mean",
        "Standard Deviation",
        "Minimum",
        "Maximum",
        "Median"
      ),
      Value = c(
        mean(x),
        sd(x),
        min(x),
        max(x),
        median(x)
      )
    )
  })
  
  output$data_plot <- renderPlotly({
    
    p <- ggplot(
      climate,
      aes(x = .data[[input$data_var]])
    ) +
      geom_histogram(
        aes(y = after_stat(density)),
        bins = 30,
        fill = "#2878B5",
        color = "white"
      ) +
      labs(
        x = input$data_var,
        y = "Density",
        title = "Climate Variable Distribution"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  # ----------------------------------------------------------
  # HYPOTHESIS TESTING & ANOVA
  # ----------------------------------------------------------
  
  anova_data <- eventReactive(input$run_anova, {
    
    climate %>%
      dplyr::select(
        dplyr::all_of(input$anova_var),
        dplyr::all_of(input$group_var)
      ) %>%
      tidyr::drop_na()
  })
  
  anova_model <- eventReactive(input$run_anova, {
    
    df <- anova_data()
    
    validate(
      need(
        nlevels(droplevels(
          as.factor(df[[input$group_var]])
        )) >= 2,
        "At least two groups are required."
      )
    )
    
    df[[input$group_var]] <-
      droplevels(as.factor(df[[input$group_var]]))
    
    formula <- as.formula(
      paste(
        input$anova_var,
        "~",
        input$group_var
      )
    )
    
    aov(formula, data = df)
  })
  
  output$anova_result <- renderPrint({
    summary(anova_model())
  })
  
  output$anova_plot <- renderPlotly({
    
    df <- anova_data()
    
    p <- ggplot(
      df,
      aes(
        x = .data[[input$group_var]],
        y = .data[[input$anova_var]],
        fill = .data[[input$group_var]]
      )
    ) +
      geom_boxplot(alpha = 0.8) +
      scale_fill_viridis_d() +
      labs(
        x = input$group_var,
        y = input$anova_var,
        title = "Comparison of Climate Variables"
      ) +
      theme_minimal() +
      theme(legend.position = "none")
    
    ggplotly(p)
  })
  
  output$anova_interpretation <- renderText({
    
    result <- summary(anova_model())[[1]]
    
    p_value <- result[["Pr(>F)"]][1]
    
    if (p_value < 0.05) {
      paste(
        "The p-value is", signif(p_value, 4),
        ". Reject H0. There is significant evidence",
        "of a difference in mean climate values",
        "between the groups."
      )
    } else {
      paste(
        "The p-value is", signif(p_value, 4),
        ". Fail to reject H0. There is insufficient",
        "evidence of a difference in mean climate values",
        "between the groups."
      )
    }
  })
  
  # ----------------------------------------------------------
  # GENERALIZED LINEAR MODEL
  # ----------------------------------------------------------
  
  glm_model <- eventReactive(input$run_glm, {
    
    validate(
      need(
        length(input$glm_predictors) >= 1,
        "Select at least one predictor."
      ),
      need(
        !input$glm_response %in% input$glm_predictors,
        "Response and predictor must be different."
      )
    )
    
    vars <- c(
      input$glm_response,
      input$glm_predictors
    )
    
    df <- climate %>%
      dplyr::select(dplyr::all_of(vars)) %>%
      tidyr::drop_na()
    
    df <- df[
      complete.cases(df) &
        apply(df, 1, function(z) all(is.finite(z))),
    ]
    
    validate(
      need(nrow(df) > length(vars) + 2,
           "Not enough complete observations.")
    )
    
    if (input$glm_family == "Gamma") {
      validate(
        need(
          all(df[[input$glm_response]] > 0),
          "Gamma GLM requires strictly positive response values."
        )
      )
    }
    
    if (input$glm_family == "poisson") {
      validate(
        need(
          all(df[[input$glm_response]] >= 0) &&
            all(abs(
              df[[input$glm_response]] -
                round(df[[input$glm_response]])
            ) < 1e-8),
          "Poisson GLM requires non-negative integer response values."
        )
      )
    }
    
    formula <- reformulate(
      input$glm_predictors,
      response = input$glm_response
    )
    
    family <- switch(
      input$glm_family,
      "gaussian" = gaussian(link = "identity"),
      "Gamma" = Gamma(link = "log"),
      "poisson" = poisson(link = "log")
    )
    
    glm(
      formula,
      data = df,
      family = family
    )
  })
  
  output$glm_result <- renderPrint({
    summary(glm_model())
  })
  
  output$glm_coefficients <- renderTable({
    coef(summary(glm_model()))
  }, rownames = TRUE)
  
  output$glm_diagnostic <- renderPlot({
    
    par(mfrow = c(2, 2))
    plot(glm_model())
    par(mfrow = c(1, 1))
    
  })
  
  output$glm_interpretation <- renderText({
    
    model <- glm_model()
    
    paste(
      "The GLM was fitted using the",
      input$glm_family,
      "distribution. The estimated coefficients",
      "describe the relationship between the",
      "selected climate response and predictors."
    )
  })
  
  # ----------------------------------------------------------
  # OUTLIER DETECTION
  # ----------------------------------------------------------
  
  
  outlier_data <- eventReactive(input$detect_outliers, {
    
    df <- climate %>%
      dplyr::mutate(row_id = dplyr::row_number())
    
    x <- df[[input$outlier_var]]
    
    valid <- is.finite(x)
    
    # Z-SCORE METHOD
    if (input$outlier_method == "Z-score") {
      
      validate(
        need(sd(x[valid]) > 0,
             "Variable has zero variation.")
      )
      
      z <- rep(NA_real_, length(x))
      
      z[valid] <- as.numeric(scale(x[valid]))
      
      df$score <- z
      
      df$is_outlier <- !is.na(z) & abs(z) > 3
      
      # IQR METHOD
    } else if (input$outlier_method == "IQR") {
      
      Q1 <- quantile(x[valid], 0.25)
      Q3 <- quantile(x[valid], 0.75)
      
      IQR_value <- IQR(x[valid])
      
      lower <- Q1 - 1.5 * IQR_value
      upper <- Q3 + 1.5 * IQR_value
      
      df$score <- x
      
      df$is_outlier <- valid &
        (x < lower | x > upper)
      
      # MAHALANOBIS METHOD
    } else {
      
      vars <- climate_vars[1:2]
      
      complete <- complete.cases(df[, vars]) &
        apply(df[, vars], 1, function(z) all(is.finite(z)))
      
      X <- as.matrix(df[complete, vars])
      
      validate(
        need(nrow(X) > ncol(X),
             "Insufficient complete observations."),
        need(qr(cov(X))$rank == ncol(X),
             "Covariance matrix is singular.")
      )
      
      distance <- rep(NA_real_, nrow(df))
      
      distance[complete] <- mahalanobis(
        X,
        center = colMeans(X),
        cov = cov(X)
      )
      
      cutoff <- qchisq(0.975, df = length(vars))
      
      df$score <- distance
      
      df$is_outlier <- !is.na(distance) &
        distance > cutoff
    }
    
    return(df)
  })
  output$outlier_result <- renderPrint({
    
    df <- outlier_data()
    
    cat("Detection Method:", input$outlier_method, "\n")
    cat("Total Observations:", nrow(df), "\n")
    
    cat(
      "Number of Outliers:",
      sum(df$is_outlier),
      "\n"
    )
    
    cat(
      "Percentage of Outliers:",
      round(mean(df$is_outlier) * 100, 2),
      "%\n"
    )
  })
  output$outlier_plot <- renderPlotly({
    
    df <- outlier_data()
    
    p <- ggplot(
      df,
      aes(
        x = row_id,
        y = .data[[input$outlier_var]],
        color = is_outlier
      )
    ) +
      geom_point(alpha = 0.7) +
      scale_color_manual(
        values = c(
          "FALSE" = "#2878B5",
          "TRUE" = "#D73027"
        ),
        labels = c("Normal", "Outlier")
      ) +
      labs(
        x = "Observation",
        y = input$outlier_var,
        color = "Classification",
        title = "Climate Outlier Detection"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  output$outlier_table <- renderDT({
    
    df <- outlier_data()
    
    datatable(
      df %>%
        dplyr::filter(is_outlier) %>%
        dplyr::select(
          dplyr::any_of(c("date", "row_id")),
          dplyr::all_of(input$outlier_var),
          score
        ),
      options = list(
        pageLength = 10,
        scrollX = TRUE
      )
    )
  })
  # ----------------------------------------------------------
  # ADVANCED VISUALISATION
  # ----------------------------------------------------------
  
  output$scatter_plot <- renderPlotly({
    
    p <- ggplot(
      climate,
      aes(
        x = .data[[input$visual_x]],
        y = .data[[input$visual_y]]
      )
    ) +
      geom_point(
        alpha = 0.5,
        color = "#2878B5"
      ) +
      geom_smooth(
        method = "lm",
        se = TRUE,
        color = "#D73027"
      ) +
      labs(
        x = input$visual_x,
        y = input$visual_y,
        title = "Relationship Between Climate Variables"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
  
  output$box_plot <- renderPlotly({
    
    p <- ggplot(
      climate,
      aes(
        x = season,
        y = .data[[input$data_var]],
        fill = season
      )
    ) +
      geom_boxplot() +
      scale_fill_viridis_d() +
      labs(
        x = "Season",
        y = input$data_var,
        title = "Climate Distribution by Season"
      ) +
      theme_minimal()
    
    ggplotly(p)
  })
}

# ============================================================
# 4. RUN APPLICATION
# ============================================================
shinyApp(ui = ui, server = server)