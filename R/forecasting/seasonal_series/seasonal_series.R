# R/forecasting/seasonal_series/seasonal_series.R
# Seasonal Time Series Forecasting Module (Nahmias & Olsen, Chapter 2, Section 2.9)

library(shiny)
library(ggplot2)
library(readxl)

# ==============================================================================
# HELPER FUNCTIONS: DATA LOADING, METRICS, PLOT, & TEXTBOOK EXAMPLES
# ==============================================================================

read_uploaded_series <- function(file_input) {
  req(file_input)
  ext <- tools::file_ext(file_input$datapath)
  if (tolower(ext) %in% c("xlsx", "xls")) {
    as.data.frame(readxl::read_excel(file_input$datapath))
  } else {
    read.csv(file_input$datapath, stringsAsFactors = FALSE)
  }
}

calc_accuracy_metrics <- function(actual, forecast) {
  valid <- !is.na(actual) & !is.na(forecast)
  a <- actual[valid]
  f <- forecast[valid]
  err <- a - f
  abs_err <- abs(err)
  sq_err <- err^2
  ape <- ifelse(a != 0, (abs_err / abs(a)) * 100, NA)
  
  data.frame(
    Metric = c("MAD", "MSE", "MAPE (%)"),
    Value = sprintf("%.2f", c(mean(abs_err), mean(sq_err), mean(ape, na.rm = TRUE))),
    stringsAsFactors = FALSE
  )
}

build_forecast_plot <- function(df_plot, title_text) {
  ggplot(df_plot, aes(x = Period)) +
    geom_line(aes(y = Actual, color = "Actual"), linewidth = 0.8, na.rm = TRUE) +
    geom_point(aes(y = Actual, color = "Actual"), size = 2, na.rm = TRUE) +
    geom_line(aes(y = Forecast, color = "Forecast"), linetype = "dashed", linewidth = 0.8, na.rm = TRUE) +
    geom_point(aes(y = Forecast, color = "Forecast"), size = 2, na.rm = TRUE) +
    scale_color_manual(name = "Series", values = c("Actual" = "#17284B", "Forecast" = "#e74c3c")) +
    labs(title = title_text, x = "Period (t)", y = "Value") +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "bottom",
      plot.title = element_text(face = "bold", size = 12, color = "#17284B"),
      panel.grid.minor = element_blank()
    )
}

# Textbook Example Datasets (Nahmias & Olsen, Section 2.9)
get_example_2_6 <- function() {
  # Example 2.6: Quarterly Bridge Traffic (stationary seasonal series)
  data.frame(
    Period = 1:12,
    Bridge_Traffic = c(14.5, 16.8, 19.2, 15.1,
                       14.9, 17.2, 19.8, 15.5,
                       15.2, 17.5, 20.1, 15.8)
  )
}

get_example_2_7 <- function() {
  # Example 2.7: Quarterly Retail Sales (trend + seasonality)
  data.frame(
    Period = 1:12,
    Quarterly_Sales = c(48, 41, 60, 65,
                        58, 52, 68, 74,
                        66, 59, 77, 83)
  )
}

get_example_2_8 <- function() {
  # Example 2.8: Quarterly Demand for Winters' Method
  data.frame(
    Period = 1:8,
    Quarterly_Demand = c(10, 35, 38, 17,
                         12, 42, 45, 21)
  )
}

# ==============================================================================
# 1. SEASONAL FACTORS (QUICK & DIRTY - STATIONARY SERIES)
# ==============================================================================

seasonal_quick_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Data Input"),
      fileInput(ns("file"), "Upload Excel or CSV File", accept = c(".csv", ".xlsx", ".xls")),
      selectInput(ns("target_col"), "Select Target Series:", choices = c("Bridge_Traffic")),
      actionButton(ns("load_ex"), "Load Textbook Example 2.6", class = "btn-primary w-100"),
      hr(),
      h4("Seasonality Parameters"),
      numericInput(ns("N"), "Season Length (N):", value = 4, min = 2, max = 52, step = 1),
      numericInput(ns("horizon"), "Forecast Horizon (Periods):", value = 4, min = 1, max = 24, step = 1)
    ),
    mainPanel(
      width = 9,
      h3("Seasonal Factors (Quick & Dirty Method)"),
      fluidRow(
        column(6,
               h4("Performance Metrics"),
               tableOutput(ns("metrics_tbl"))
        ),
        column(6,
               h4("Normalized Seasonal Factors (Sum = N)"),
               verbatimTextOutput(ns("params_txt"))
        )
      ),
      hr(),
      h4("Actual vs. Forecast Plot"),
      plotOutput(ns("forecast_plot"), height = "340px"),
      hr(),
      h4("Detailed Forecast & Seasonal Factor Table"),
      div(style = "overflow-x: auto;", tableOutput(ns("detail_tbl")))
    )
  )
}

seasonal_quick_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    rv <- reactiveValues(data = get_example_2_6())
    
    observeEvent(input$file, {
      df <- read_uploaded_series(input$file)
      num_cols <- names(df)[sapply(df, is.numeric)]
      num_cols <- setdiff(num_cols, c("Period", "period", "t", "Time"))
      if (length(num_cols) == 0) num_cols <- names(df)[sapply(df, is.numeric)]
      rv$data <- df
      updateSelectInput(session, "target_col", choices = num_cols, selected = num_cols[1])
    })
    
    observeEvent(input$load_ex, {
      rv$data <- get_example_2_6()
      updateSelectInput(session, "target_col", choices = c("Bridge_Traffic"), selected = "Bridge_Traffic")
      updateNumericInput(session, "N", value = 4)
      updateNumericInput(session, "horizon", value = 4)
    })
    
    results <- reactive({
      req(rv$data, input$target_col, input$N >= 2, input$horizon >= 1)
      y <- as.numeric(rv$data[[input$target_col]])
      y <- y[!is.na(y)]
      T_len <- length(y)
      N <- as.integer(input$N)
      h <- as.integer(input$horizon)
      req(T_len >= N)
      
      overall_mean <- mean(y)
      ratios <- y / overall_mean
      season_idx <- ((seq_len(T_len) - 1) %% N) + 1
      
      raw_c <- tapply(ratios, season_idx, mean)
      c_factors <- as.numeric(raw_c) * (N / sum(raw_c))
      
      fitted_vals <- overall_mean * c_factors[season_idx]
      
      future_t <- (T_len + 1):(T_len + h)
      future_season <- ((future_t - 1) %% N) + 1
      future_fcst <- overall_mean * c_factors[future_season]
      
      all_t <- 1:(T_len + h)
      all_actual <- c(y, rep(NA, h))
      all_season <- c(season_idx, future_season)
      all_c <- c_factors[all_season]
      all_fcst <- c(fitted_vals, future_fcst)
      
      err <- all_actual - all_fcst
      abs_err <- abs(err)
      sq_err <- err^2
      ape <- ifelse(!is.na(all_actual) & all_actual != 0, (abs_err / abs(all_actual)) * 100, NA)
      
      detail_df <- data.frame(
        Period = all_t,
        Season = all_season,
        Actual = all_actual,
        Seasonal_Factor = all_c,
        Forecast = all_fcst,
        Error = err,
        Abs_Error = abs_err,
        Sq_Error = sq_err,
        APE_Pct = ape
      )
      
      list(
        overall_mean = overall_mean,
        c_factors = c_factors,
        detail = detail_df,
        metrics = calc_accuracy_metrics(y, fitted_vals)
      )
    })
    
    output$metrics_tbl <- renderTable({
      results()$metrics
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    output$params_txt <- renderText({
      res <- results()
      c_lines <- paste0(sprintf("Season c%-2d : %.4f", seq_along(res$c_factors), res$c_factors), collapse = "\n")
      paste0(
        sprintf("Sample Mean (D_bar) : %.4f\n", res$overall_mean),
        sprintf("Sum of Factors      : %.4f\n", sum(res$c_factors)),
        "-----------------------------\n",
        c_lines
      )
    })
    
    output$forecast_plot <- renderPlot({
      build_forecast_plot(results()$detail, "Seasonal Factors (Quick & Dirty): Actual vs. Forecast")
    })
    
    output$detail_tbl <- renderTable({
      df <- results()$detail
      num_cols <- c("Actual", "Seasonal_Factor", "Forecast", "Error", "Abs_Error", "Sq_Error", "APE_Pct")
      df[num_cols] <- lapply(df[num_cols], function(x) ifelse(is.na(x), "", sprintf("%.2f", x)))
      df
    }, striped = TRUE, hover = TRUE, width = "100%")
  })
}

# ==============================================================================
# 2. SEASONAL DECOMPOSITION WITH MOVING AVERAGES
# ==============================================================================

seasonal_decomp_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Data Input"),
      fileInput(ns("file"), "Upload Excel or CSV File", accept = c(".csv", ".xlsx", ".xls")),
      selectInput(ns("target_col"), "Select Target Series:", choices = c("Quarterly_Sales")),
      actionButton(ns("load_ex"), "Load Textbook Example 2.7", class = "btn-primary w-100"),
      hr(),
      h4("Decomposition Settings"),
      numericInput(ns("N"), "Season Length (N):", value = 4, min = 2, max = 52, step = 1),
      radioButtons(ns("trend_method"), "Deseasonalized Trend Model:",
                   choices = c("Linear Regression" = "lm",
                               "Moving Average on Deseasonalized" = "ma")),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'ma'", ns("trend_method")),
        numericInput(ns("ma_k"), "Deseasonalized MA Window (k):", value = 3, min = 1, max = 20, step = 1)
      ),
      numericInput(ns("horizon"), "Forecast Horizon (Periods):", value = 4, min = 1, max = 24, step = 1)
    ),
    mainPanel(
      width = 9,
      h3("Seasonal Decomposition with Moving Averages"),
      fluidRow(
        column(6,
               h4("Performance Metrics"),
               tableOutput(ns("metrics_tbl"))
        ),
        column(6,
               h4("Decomposition & Trend Parameters"),
               verbatimTextOutput(ns("params_txt"))
        )
      ),
      hr(),
      h4("Actual vs. Forecast Plot"),
      plotOutput(ns("forecast_plot"), height = "340px"),
      hr(),
      h4("Detailed Decomposition & Forecast Table"),
      div(style = "overflow-x: auto;", tableOutput(ns("detail_tbl")))
    )
  )
}

seasonal_decomp_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    rv <- reactiveValues(data = get_example_2_7())
    
    observeEvent(input$file, {
      df <- read_uploaded_series(input$file)
      num_cols <- names(df)[sapply(df, is.numeric)]
      num_cols <- setdiff(num_cols, c("Period", "period", "t", "Time"))
      if (length(num_cols) == 0) num_cols <- names(df)[sapply(df, is.numeric)]
      rv$data <- df
      updateSelectInput(session, "target_col", choices = num_cols, selected = num_cols[1])
    })
    
    observeEvent(input$load_ex, {
      rv$data <- get_example_2_7()
      updateSelectInput(session, "target_col", choices = c("Quarterly_Sales"), selected = "Quarterly_Sales")
      updateNumericInput(session, "N", value = 4)
      updateRadioButtons(session, "trend_method", selected = "lm")
      updateNumericInput(session, "horizon", value = 4)
    })
    
    results <- reactive({
      req(rv$data, input$target_col, input$N >= 2, input$horizon >= 1)
      y <- as.numeric(rv$data[[input$target_col]])
      y <- y[!is.na(y)]
      T_len <- length(y)
      N <- as.integer(input$N)
      h <- as.integer(input$horizon)
      req(T_len >= N + 1)
      
      # Step 1: N-period Moving Average (centered if N is even)
      cma <- rep(NA_real_, T_len)
      if (N %% 2 == 1) {
        half <- (N - 1) / 2
        for (t in (half + 1):(T_len - half)) {
          cma[t] <- mean(y[(t - half):(t + half)])
        }
      } else {
        half <- N / 2
        ma_raw <- rep(NA_real_, T_len)
        for (t in half:(T_len - half)) {
          ma_raw[t] <- mean(y[(t - half + 1):(t + half)])
        }
        for (t in (half + 1):(T_len - half)) {
          cma[t] <- mean(c(ma_raw[t - 1], ma_raw[t]))
        }
      }
      
      # Step 2: Ratios and Normalized Seasonal Factors
      ratios <- y / cma
      season_idx <- ((seq_len(T_len) - 1) %% N) + 1
      raw_c <- numeric(N)
      for (s in 1:N) {
        vals <- ratios[season_idx == s & !is.na(ratios)]
        raw_c[s] <- if (length(vals) > 0) mean(vals) else 1
      }
      c_factors <- raw_c * (N / sum(raw_c))
      
      # Step 3: Deseasonalized Series
      deseas <- y / c_factors[season_idx]
      
      # Step 4: Trend Model on Deseasonalized Series
      t_vec <- seq_len(T_len)
      future_t <- (T_len + 1):(T_len + h)
      future_season <- ((future_t - 1) %% N) + 1
      
      if (input$trend_method == "lm") {
        fit <- lm(deseas ~ t_vec)
        intercept_a <- coef(fit)[1]
        slope_b <- coef(fit)[2]
        trend_in <- intercept_a + slope_b * t_vec
        trend_fut <- intercept_a + slope_b * future_t
        param_summary <- sprintf("Trend Intercept (a) : %.4f\nTrend Slope (b)     : %.4f\n", intercept_a, slope_b)
      } else {
        k <- max(1, min(as.integer(input$ma_k), T_len))
        trend_in <- rep(NA_real_, T_len)
        if (T_len > k) {
          for (t in (k + 1):T_len) {
            trend_in[t] <- mean(deseas[(t - k):(t - 1)])
          }
        }
        last_ma <- mean(tail(deseas, k))
        trend_fut <- rep(last_ma, h)
        param_summary <- sprintf("Deseasonalized MA(k): k = %d\nLast Deseas. MA     : %.4f\n", k, last_ma)
      }
      
      fitted_vals <- trend_in * c_factors[season_idx]
      future_fcst <- trend_fut * c_factors[future_season]
      
      all_t <- 1:(T_len + h)
      all_actual <- c(y, rep(NA, h))
      all_season <- c(season_idx, future_season)
      all_cma <- c(cma, rep(NA, h))
      all_deseas <- c(deseas, rep(NA, h))
      all_trend <- c(trend_in, trend_fut)
      all_c <- c_factors[all_season]
      all_fcst <- c(fitted_vals, future_fcst)
      
      err <- all_actual - all_fcst
      abs_err <- abs(err)
      sq_err <- err^2
      ape <- ifelse(!is.na(all_actual) & all_actual != 0, (abs_err / abs(all_actual)) * 100, NA)
      
      detail_df <- data.frame(
        Period = all_t,
        Season = all_season,
        Actual = all_actual,
        Centered_MA = all_cma,
        Seasonal_Factor = all_c,
        Deseasonalized = all_deseas,
        Trend_Est = all_trend,
        Forecast = all_fcst,
        Error = err,
        Abs_Error = abs_err,
        Sq_Error = sq_err,
        APE_Pct = ape
      )
      
      list(
        c_factors = c_factors,
        param_summary = param_summary,
        detail = detail_df,
        metrics = calc_accuracy_metrics(y, fitted_vals)
      )
    })
    
    output$metrics_tbl <- renderTable({
      results()$metrics
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    output$params_txt <- renderText({
      res <- results()
      c_lines <- paste0(sprintf("Season c%-2d : %.4f", seq_along(res$c_factors), res$c_factors), collapse = "\n")
      paste0(
        res$param_summary,
        sprintf("Sum of Factors      : %.4f\n", sum(res$c_factors)),
        "-----------------------------\n",
        c_lines
      )
    })
    
    output$forecast_plot <- renderPlot({
      build_forecast_plot(results()$detail, "Seasonal Decomposition (MA): Actual vs. Forecast")
    })
    
    output$detail_tbl <- renderTable({
      df <- results()$detail
      num_cols <- c("Actual", "Centered_MA", "Seasonal_Factor", "Deseasonalized", "Trend_Est", "Forecast", "Error", "Abs_Error", "Sq_Error", "APE_Pct")
      df[num_cols] <- lapply(df[num_cols], function(x) ifelse(is.na(x), "", sprintf("%.2f", x)))
      df
    }, striped = TRUE, hover = TRUE, width = "100%")
  })
}

# ==============================================================================
# 3. WINTERS' METHOD (TRIPLE EXPONENTIAL SMOOTHING)
# ==============================================================================

run_winters_core <- function(y, N, h, alpha, beta, gamma, init_method = "textbook", manual_S0 = NULL, manual_G0 = NULL) {
  T_len <- length(y)
  
  # Initialization (Nahmias & Olsen, Section 2.9, pp. 87-88)
  if (init_method == "regression" && T_len >= N) {
    season_idx <- ((seq_len(T_len) - 1) %% N) + 1
    raw_c <- tapply(y / mean(y), season_idx, mean)
    c_init <- as.numeric(raw_c) * (N / sum(raw_c))
    deseas <- y / c_init[season_idx]
    fit <- lm(deseas ~ seq_len(T_len))
    S0 <- as.numeric(coef(fit)[1])
    G0 <- as.numeric(coef(fit)[2])
  } else {
    if (T_len >= 2 * N) {
      V1 <- mean(y[1:N])
      V2 <- mean(y[(N + 1):(2 * N)])
      G0_auto <- (V2 - V1) / N
      S0_auto <- V1 - G0_auto * ((N - 1) / 2)
      
      c_mat <- matrix(0, nrow = 2, ncol = N)
      for (j in 1:N) {
        c_mat[1, j] <- y[j] / (V1 + G0_auto * (j - (N + 1) / 2))
        c_mat[2, j] <- y[N + j] / (V2 + G0_auto * (j - (N + 1) / 2))
      }
      raw_c <- colMeans(c_mat)
      c_init <- raw_c * (N / sum(raw_c))
    } else {
      V1 <- mean(y[1:min(N, T_len)])
      G0_auto <- 0
      S0_auto <- V1
      raw_c <- y[1:N] / V1
      c_init <- raw_c * (N / sum(raw_c))
    }
    
    if (init_method == "manual" && !is.null(manual_S0) && !is.null(manual_G0)) {
      S0 <- manual_S0
      G0 <- manual_G0
    } else {
      S0 <- S0_auto
      G0 <- G0_auto
    }
  }
  
  # Recursive Winters' Updates (Equations 2.13 - 2.16)
  S <- numeric(T_len)
  G <- numeric(T_len)
  c_hist <- c(c_init, rep(NA_real_, T_len))
  fcst_in <- numeric(T_len)
  
  for (t in 1:T_len) {
    S_prev <- if (t == 1) S0 else S[t - 1]
    G_prev <- if (t == 1) G0 else G[t - 1]
    c_prev_N <- c_hist[t]
    
    fcst_in[t] <- (S_prev + G_prev) * c_prev_N
    
    S[t] <- alpha * (y[t] / c_prev_N) + (1 - alpha) * (S_prev + G_prev)
    G[t] <- beta * (S[t] - S_prev) + (1 - beta) * G_prev
    c_hist[N + t] <- gamma * (y[t] / S[t]) + (1 - gamma) * c_prev_N
  }
  
  fcst_fut <- numeric(h)
  c_fut <- numeric(h)
  for (tau in 1:h) {
    lag_idx <- N + T_len + tau - N
    while (lag_idx > N + T_len) {
      lag_idx <- lag_idx - N
    }
    c_tau <- c_hist[lag_idx]
    c_fut[tau] <- c_tau
    fcst_fut[tau] <- (S[T_len] + tau * G[T_len]) * c_tau
  }
  
  list(
    S0 = S0,
    G0 = G0,
    c_init = c_init,
    S = S,
    G = G,
    c_updated = c_hist[(N + 1):(N + T_len)],
    c_fut = c_fut,
    fcst_in = fcst_in,
    fcst_fut = fcst_fut,
    mse = mean((y - fcst_in)^2, na.rm = TRUE)
  )
}

winters_method_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Data Input"),
      fileInput(ns("file"), "Upload Excel or CSV File", accept = c(".csv", ".xlsx", ".xls")),
      selectInput(ns("target_col"), "Select Target Series:", choices = c("Quarterly_Demand")),
      actionButton(ns("load_ex"), "Load Textbook Example 2.8", class = "btn-primary w-100"),
      hr(),
      h4("Season & Horizon"),
      numericInput(ns("N"), "Season Length (N):", value = 4, min = 2, max = 52, step = 1),
      numericInput(ns("horizon"), "Forecast Horizon (Periods):", value = 4, min = 1, max = 24, step = 1),
      hr(),
      h4("Initial Values (S0, G0 & c)"),
      radioButtons(ns("init_method"), "Initialization Method:",
                   choices = c("Textbook Two-Season Method" = "textbook",
                               "Deseasonalized Linear Regression" = "regression",
                               "Manual Entry (S0 & G0)" = "manual")),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'manual'", ns("init_method")),
        numericInput(ns("S0_manual"), "Initial Intercept (S0):", value = 25),
        numericInput(ns("G0_manual"), "Initial Slope (G0):", value = 1.25)
      ),
      hr(),
      h4("Smoothing Parameters (Alpha, Beta, Gamma)"),
      radioButtons(ns("param_mode"), "Parameter Selection:",
                   choices = c("Manual Entry" = "manual",
                               "Auto-Search Best (Optimize MSE)" = "auto")),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'manual'", ns("param_mode")),
        sliderInput(ns("alpha"), "Alpha (Level Weight):", min = 0.01, max = 0.99, value = 0.20, step = 0.01),
        sliderInput(ns("beta"), "Beta (Trend Weight):", min = 0.01, max = 0.99, value = 0.10, step = 0.01),
        sliderInput(ns("gamma"), "Gamma (Seasonal Weight):", min = 0.01, max = 0.99, value = 0.10, step = 0.01)
      )
    ),
    mainPanel(
      width = 9,
      h3("Winters' Trend & Seasonality Exponential Smoothing"),
      fluidRow(
        column(6,
               h4("Performance Metrics"),
               tableOutput(ns("metrics_tbl"))
        ),
        column(6,
               h4("Model Parameters"),
               verbatimTextOutput(ns("params_txt"))
        )
      ),
      hr(),
      h4("Actual vs. Forecast Plot"),
      plotOutput(ns("forecast_plot"), height = "340px"),
      hr(),
      h4("Detailed Forecast & Smoothing Table"),
      div(style = "overflow-x: auto;", tableOutput(ns("detail_tbl")))
    )
  )
}

winters_method_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    rv <- reactiveValues(data = get_example_2_8())
    
    observeEvent(input$file, {
      df <- read_uploaded_series(input$file)
      num_cols <- names(df)[sapply(df, is.numeric)]
      num_cols <- setdiff(num_cols, c("Period", "period", "t", "Time"))
      if (length(num_cols) == 0) num_cols <- names(df)[sapply(df, is.numeric)]
      rv$data <- df
      updateSelectInput(session, "target_col", choices = num_cols, selected = num_cols[1])
    })
    
    observeEvent(input$load_ex, {
      rv$data <- get_example_2_8()
      updateSelectInput(session, "target_col", choices = c("Quarterly_Demand"), selected = "Quarterly_Demand")
      updateNumericInput(session, "N", value = 4)
      updateNumericInput(session, "horizon", value = 4)
      updateRadioButtons(session, "init_method", selected = "textbook")
      updateRadioButtons(session, "param_mode", selected = "manual")
      updateSliderInput(session, "alpha", value = 0.20)
      updateSliderInput(session, "beta", value = 0.10)
      updateSliderInput(session, "gamma", value = 0.10)
    })
    
    results <- reactive({
      req(rv$data, input$target_col, input$N >= 2, input$horizon >= 1)
      y <- as.numeric(rv$data[[input$target_col]])
      y <- y[!is.na(y)]
      T_len <- length(y)
      N <- as.integer(input$N)
      h <- as.integer(input$horizon)
      req(T_len >= N)
      
      if (input$param_mode == "auto") {
        obj_fn <- function(par) {
          res <- run_winters_core(
            y = y, N = N, h = h,
            alpha = par[1], beta = par[2], gamma = par[3],
            init_method = input$init_method,
            manual_S0 = input$S0_manual, manual_G0 = input$G0_manual
          )
          res$mse
        }
        opt <- optim(
          par = c(0.2, 0.1, 0.1),
          fn = obj_fn,
          method = "L-BFGS-B",
          lower = c(0.01, 0.01, 0.01),
          upper = c(0.99, 0.99, 0.99)
        )
        alpha_val <- opt$par[1]
        beta_val <- opt$par[2]
        gamma_val <- opt$par[3]
      } else {
        alpha_val <- input$alpha
        beta_val <- input$beta
        gamma_val <- input$gamma
      }
      
      fit <- run_winters_core(
        y = y, N = N, h = h,
        alpha = alpha_val, beta = beta_val, gamma = gamma_val,
        init_method = input$init_method,
        manual_S0 = input$S0_manual, manual_G0 = input$G0_manual
      )
      
      all_t <- 1:(T_len + h)
      all_actual <- c(y, rep(NA, h))
      all_S <- c(fit$S, rep(NA, h))
      all_G <- c(fit$G, rep(NA, h))
      all_c <- c(fit$c_updated, fit$c_fut)
      all_fcst <- c(fit$fcst_in, fit$fcst_fut)
      
      err <- all_actual - all_fcst
      abs_err <- abs(err)
      sq_err <- err^2
      ape <- ifelse(!is.na(all_actual) & all_actual != 0, (abs_err / abs(all_actual)) * 100, NA)
      
      detail_df <- data.frame(
        Period = all_t,
        Actual = all_actual,
        Intercept_S = all_S,
        Slope_G = all_G,
        Seasonal_c = all_c,
        Forecast = all_fcst,
        Error = err,
        Abs_Error = abs_err,
        Sq_Error = sq_err,
        APE_Pct = ape
      )
      
      list(
        alpha = alpha_val,
        beta = beta_val,
        gamma = gamma_val,
        S0 = fit$S0,
        G0 = fit$G0,
        c_init = fit$c_init,
        detail = detail_df,
        metrics = calc_accuracy_metrics(y, fit$fcst_in)
      )
    })
    
    output$metrics_tbl <- renderTable({
      results()$metrics
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    output$params_txt <- renderText({
      res <- results()
      c_init_str <- paste0(sprintf("c%-2d: %.4f", seq_along(res$c_init) - length(res$c_init), res$c_init), collapse = " | ")
      paste0(
        sprintf("Alpha (Level)     : %.4f\n", res$alpha),
        sprintf("Beta  (Trend)     : %.4f\n", res$beta),
        sprintf("Gamma (Seasonal)  : %.4f\n", res$gamma),
        sprintf("Initial S0        : %.4f\n", res$S0),
        sprintf("Initial G0        : %.4f\n", res$G0),
        "Initial Factors   : ", c_init_str
      )
    })
    
    output$forecast_plot <- renderPlot({
      build_forecast_plot(results()$detail, "Winters' Method: Actual vs. Forecast")
    })
    
    output$detail_tbl <- renderTable({
      df <- results()$detail
      num_cols <- c("Actual", "Intercept_S", "Slope_G", "Seasonal_c", "Forecast", "Error", "Abs_Error", "Sq_Error", "APE_Pct")
      df[num_cols] <- lapply(df[num_cols], function(x) ifelse(is.na(x), "", sprintf("%.2f", x)))
      df
    }, striped = TRUE, hover = TRUE, width = "100%")
  })
}
