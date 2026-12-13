# R/aggregate_planning/disaggregation.R
# Aggregate Plan Disaggregation via the Square-Root Rule (Nahmias & Olsen, Section 3.6)

library(shiny)
library(ggplot2)
library(readxl)

# ==============================================================================
# HELPER FUNCTIONS: DATA LOADING, TEXTBOOK DEFAULT, & SQUARE-ROOT SOLVER
# ==============================================================================

read_disagg_file <- function(file_input) {
  req(file_input)
  ext <- tools::file_ext(file_input$datapath)
  if (tolower(ext) %in% c("xlsx", "xls")) {
    as.data.frame(readxl::read_excel(file_input$datapath))
  } else {
    read.csv(file_input$datapath, stringsAsFactors = FALSE)
  }
}

get_disagg_example <- function() {
  # Textbook-style 4-product-family disaggregation dataset (Nahmias & Olsen, Sec. 3.6)
  data.frame(
    Family = c("Family A (Standard)", "Family B (Deluxe)", "Family C (Compact)", "Family D (Industrial)"),
    Setup_Cost_K = c(450, 800, 300, 1200),
    Annual_Demand_Lambda = c(6000, 4500, 8000, 2500),
    Lower_Bound_a = c(180, 150, 350, 100),
    Upper_Bound_b = c(400, 320, 420, 260),
    stringsAsFactors = FALSE
  )
}

# Exact Iterative Square-Root Disaggregation Solver (with optional bounds a_j <= Y_j <= b_j)
solve_sqrt_disaggregation <- function(K, lambda, X_star, use_bounds = TRUE, a = NULL, b = NULL) {
  J <- length(K)
  weights <- sqrt(K * lambda)
  
  if (sum(weights) <= 0) {
    return(list(feasible = FALSE, message = "Sum of sqrt(K * lambda) must be positive."))
  }
  
  # Unconstrained Square-Root Rule: Y_j = X* * sqrt(K_j * lambda_j) / sum(sqrt(K_i * lambda_i))
  Y_unconstrained <- X_star * (weights / sum(weights))
  
  if (!use_bounds || is.null(a) || is.null(b)) {
    return(list(
      feasible = TRUE,
      message = "Unconstrained Square-Root Rule applied.",
      weights = weights,
      Y = Y_unconstrained,
      status = rep("Free (Unconstrained)", J)
    ))
  }
  
  if (any(a > b)) {
    return(list(feasible = FALSE, message = "Infeasible bounds: at least one Lower Bound (a_j) exceeds Upper Bound (b_j)."))
  }
  if (X_star < sum(a) - 1e-6) {
    return(list(
      feasible = FALSE,
      message = sprintf("Infeasible: Aggregate Plan X* (%.2f) is less than the sum of Lower Bounds (%.2f).", X_star, sum(a))
    ))
  }
  if (X_star > sum(b) + 1e-6) {
    return(list(
      feasible = FALSE,
      message = sprintf("Infeasible: Aggregate Plan X* (%.2f) exceeds the sum of Upper Bounds (%.2f).", X_star, sum(b))
    ))
  }
  
  # Iterative bound-fixing algorithm (Nahmias & Olsen, Section 3.6)
  Y <- rep(NA_real_, J)
  status <- rep("Free", J)
  free_idx <- seq_len(J)
  X_rem <- X_star
  
  repeat {
    if (length(free_idx) == 0) break
    w_free <- weights[free_idx]
    Y_cand <- X_rem * (w_free / sum(w_free))
    
    below <- free_idx[Y_cand < a[free_idx] - 1e-9]
    above <- free_idx[Y_cand > b[free_idx] + 1e-9]
    
    if (length(below) == 0 && length(above) == 0) {
      Y[free_idx] <- Y_cand
      break
    }
    
    if (length(below) > 0) {
      Y[below] <- a[below]
      status[below] <- "At Lower Bound (a_j)"
    }
    if (length(above) > 0) {
      Y[above] <- b[above]
      status[above] <- "At Upper Bound (b_j)"
    }
    
    fixed_now <- union(below, above)
    free_idx <- setdiff(free_idx, fixed_now)
    X_rem <- X_star - sum(Y[!is.na(Y)])
  }
  
  list(
    feasible = TRUE,
    message = "Optimal bounded Square-Root disaggregation found.",
    weights = weights,
    Y = Y,
    status = status
  )
}

# Largest-remainder integer rounding preserving sum(Y_int) == round(X_star)
round_preserving_sum <- function(y_vec) {
  target_sum <- round(sum(y_vec))
  floors <- floor(y_vec)
  rem <- target_sum - sum(floors)
  if (rem > 0) {
    fracs <- y_vec - floors
    idx <- order(fracs, decreasing = TRUE)[seq_len(rem)]
    floors[idx] <- floors[idx] + 1
  }
  floors
}

# ==============================================================================
# MODULE UI
# ==============================================================================

disaggregation_ui <- function(id) {
  ns <- NS(id)
  
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("1. Product Family Data"),
      fileInput(ns("file"), "Upload Excel (.xlsx/.xls) or CSV (.csv)", accept = c(".csv", ".xlsx", ".xls")),
      actionButton(ns("load_ex"), "Load Sample Data (Nahmias Ch. 3)", class = "btn-primary w-100"),
      hr(),
      selectInput(ns("col_family"), "Product Family Column:", choices = "Family"),
      selectInput(ns("col_K"), "Setup Cost (K_j) Column:", choices = "Setup_Cost_K"),
      selectInput(ns("col_lambda"), "Annual Demand (lambda_j) Column:", choices = "Annual_Demand_Lambda"),
      selectInput(ns("col_a"), "Lower Bound (a_j) Column:", choices = "Lower_Bound_a"),
      selectInput(ns("col_b"), "Upper Bound (b_j) Column:", choices = "Upper_Bound_b"),
      
      hr(),
      h4("2. Aggregate Plan & Bounds"),
      numericInput(ns("X_star"), "Total Aggregate Quantity (X*):", value = 1000, min = 1, step = 10),
      checkboxInput(ns("use_bounds"), "Enforce Family Bounds (a_j <= Y_j <= b_j)", value = TRUE),
      checkboxInput(ns("show_rounded"), "Show Integer-Rounded Allocation Table", value = TRUE)
    ),
    
    mainPanel(
      width = 9,
      h3("Aggregate Planning: Disaggregation (Square-Root Rule)"),
      tabsetPanel(
        id = ns("tabs"),
        
        # TAB 1: INPUT DATA & EDITABLE FAMILY NAMES
        tabPanel(
          "Data & Family Names",
          br(),
          h4("Current Product Family Parameters"),
          div(style = "overflow-x: auto;", tableOutput(ns("input_preview_tbl"))),
          hr(),
          h4("Edit Product Family Names"),
          p(class = "text-muted", "Modify any product family label below. Changes update all tables and plots immediately."),
          uiOutput(ns("edit_names_ui"))
        ),
        
        # TAB 2: DISAGGREGATION PLAN & COST COMPARISON
        tabPanel(
          "Square-Root Disaggregation Plan",
          br(),
          uiOutput(ns("status_banner")),
          fluidRow(
            column(6,
                   h4("Unconstrained Square-Root Plan"),
                   div(style = "overflow-x: auto;", tableOutput(ns("unconstrained_tbl")))
            ),
            column(6,
                   h4("Bounded Square-Root Plan (a_j <= Y_j <= b_j)"),
                   div(style = "overflow-x: auto;", tableOutput(ns("bounded_tbl")))
            )
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == true", ns("show_rounded")),
            hr(),
            h4("Whole-Unit (Integer Rounded) Disaggregation Plan"),
            div(style = "overflow-x: auto;", tableOutput(ns("rounded_tbl")))
          ),
          hr(),
          h4("Annual Setup Cost Breakdown & Comparison"),
          div(style = "overflow-x: auto;", tableOutput(ns("cost_summary_tbl")))
        ),
        
        # TAB 3: PLOTS
        tabPanel(
          "Visual Analysis",
          br(),
          h4("Allocated Production Quantities (Y_j) by Product Family"),
          plotOutput(ns("alloc_plot"), height = "350px"),
          hr(),
          h4("Annual Setup Cost (K_j * lambda_j / Y_j) by Product Family"),
          plotOutput(ns("cost_plot"), height = "350px")
        )
      )
    )
  )
}

# ==============================================================================
# MODULE SERVER
# ==============================================================================

disaggregation_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rv <- reactiveValues(raw_df = get_disagg_example())
    
    # File upload handler
    observeEvent(input$file, {
      df <- read_disagg_file(input$file)
      rv$raw_df <- df
      cols <- names(df)
      num_cols <- cols[sapply(df, is.numeric)]
      
      fam_guess <- cols[grep("fam|prod|item|name", cols, ignore.case = TRUE)][1]
      if (is.na(fam_guess)) fam_guess <- cols[1]
      
      k_guess <- num_cols[grep("setup|^k$|cost", num_cols, ignore.case = TRUE)][1]
      if (is.na(k_guess)) k_guess <- num_cols[min(1, length(num_cols))]
      
      lam_guess <- num_cols[grep("demand|lambda|usage|rate", num_cols, ignore.case = TRUE)][1]
      if (is.na(lam_guess)) lam_guess <- num_cols[min(2, length(num_cols))]
      
      a_guess <- num_cols[grep("lower|min|^a$", num_cols, ignore.case = TRUE)][1]
      if (is.na(a_guess)) a_guess <- num_cols[min(3, length(num_cols))]
      
      b_guess <- num_cols[grep("upper|max|^b$", num_cols, ignore.case = TRUE)][1]
      if (is.na(b_guess)) b_guess <- num_cols[min(4, length(num_cols))]
      
      updateSelectInput(session, "col_family", choices = cols, selected = fam_guess)
      updateSelectInput(session, "col_K", choices = num_cols, selected = k_guess)
      updateSelectInput(session, "col_lambda", choices = num_cols, selected = lam_guess)
      updateSelectInput(session, "col_a", choices = c("None" = "", num_cols), selected = a_guess)
      updateSelectInput(session, "col_b", choices = c("None" = "", num_cols), selected = b_guess)
    })
    
    # Reload textbook sample data
    observeEvent(input$load_ex, {
      df <- get_disagg_example()
      rv$raw_df <- df
      updateSelectInput(session, "col_family", choices = names(df), selected = "Family")
      updateSelectInput(session, "col_K", choices = names(df), selected = "Setup_Cost_K")
      updateSelectInput(session, "col_lambda", choices = names(df), selected = "Annual_Demand_Lambda")
      updateSelectInput(session, "col_a", choices = c("None" = "", names(df)), selected = "Lower_Bound_a")
      updateSelectInput(session, "col_b", choices = c("None" = "", names(df)), selected = "Upper_Bound_b")
      updateNumericInput(session, "X_star", value = 1000)
      updateCheckboxInput(session, "use_bounds", value = TRUE)
    })
    
    # Dynamic text inputs for editing family names
    output$edit_names_ui <- renderUI({
      req(rv$raw_df, input$col_family)
      base_names <- as.character(rv$raw_df[[input$col_family]])
      cols_ui <- lapply(seq_along(base_names), function(i) {
        column(
          width = 3,
          textInput(ns(paste0("fam_name_", i)), label = paste("Family", i), value = base_names[i])
        )
      })
      fluidRow(cols_ui)
    })
    
    # Clean structured dataset combining uploaded values and live-edited names
    clean_data <- reactive({
      req(rv$raw_df, input$col_family, input$col_K, input$col_lambda)
      df <- rv$raw_df
      n <- nrow(df)
      
      fam_names <- sapply(seq_len(n), function(i) {
        val <- input[[paste0("fam_name_", i)]]
        if (!is.null(val) && nzchar(trimws(val))) trimws(val) else as.character(df[[input$col_family]][i])
      })
      
      K_vals <- as.numeric(df[[input$col_K]])
      lam_vals <- as.numeric(df[[input$col_lambda]])
      
      a_vals <- if (!is.null(input$col_a) && nzchar(input$col_a) && input$col_a %in% names(df)) {
        as.numeric(df[[input$col_a]])
      } else {
        rep(0, n)
      }
      
      b_vals <- if (!is.null(input$col_b) && nzchar(input$col_b) && input$col_b %in% names(df)) {
        as.numeric(df[[input$col_b]])
      } else {
        rep(Inf, n)
      }
      
      valid <- !is.na(K_vals) & !is.na(lam_vals) & K_vals > 0 & lam_vals > 0
      data.frame(
        Family = fam_names[valid],
        K = K_vals[valid],
        Lambda = lam_vals[valid],
        a = ifelse(is.na(a_vals[valid]), 0, a_vals[valid]),
        b = ifelse(is.na(b_vals[valid]), Inf, b_vals[valid]),
        stringsAsFactors = FALSE
      )
    })
    
    # Core disaggregation calculation
    disagg_results <- reactive({
      dat <- clean_data()
      req(nrow(dat) >= 1, !is.na(input$X_star), input$X_star > 0)
      X_star <- as.numeric(input$X_star)
      
      uncon <- solve_sqrt_disaggregation(dat$K, dat$Lambda, X_star, use_bounds = FALSE)
      bound <- solve_sqrt_disaggregation(
        dat$K, dat$Lambda, X_star,
        use_bounds = isTRUE(input$use_bounds),
        a = dat$a, b = dat$b
      )
      
      list(dat = dat, X_star = X_star, uncon = uncon, bound = bound)
    })
    
    # Tab 1 Table: Input summary + Square-Root Weights
    output$input_preview_tbl <- renderTable({
      dat <- clean_data()
      w <- sqrt(dat$K * dat$Lambda)
      share_pct <- (w / sum(w)) * 100
      
      df_out <- data.frame(
        Product_Family = dat$Family,
        Setup_Cost_K = sprintf("$%.2f", dat$K),
        Annual_Demand_Lambda = sprintf("%.0f", dat$Lambda),
        Sqrt_K_Lambda = sprintf("%.2f", w),
        Sqrt_Share_Pct = sprintf("%.2f%%", share_pct),
        Lower_Bound_a = sprintf("%.0f", dat$a),
        Upper_Bound_b = ifelse(is.finite(dat$b), sprintf("%.0f", dat$b), "None"),
        stringsAsFactors = FALSE
      )
      
      tot_row <- data.frame(
        Product_Family = "Total",
        Setup_Cost_K = "",
        Annual_Demand_Lambda = sprintf("%.0f", sum(dat$Lambda)),
        Sqrt_K_Lambda = sprintf("%.2f", sum(w)),
        Sqrt_Share_Pct = "100.00%",
        Lower_Bound_a = sprintf("%.0f", sum(dat$a)),
        Upper_Bound_b = ifelse(all(is.finite(dat$b)), sprintf("%.0f", sum(dat$b)), "Unbounded"),
        stringsAsFactors = FALSE
      )
      rbind(df_out, tot_row)
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # Tab 2 Status Banner
    output$status_banner <- renderUI({
      res <- disagg_results()
      if (!res$bound$feasible) {
        div(
          class = "alert alert-danger",
          strong("Feasibility Warning: "), res$bound$message
        )
      } else {
        div(
          class = "alert alert-info",
          strong("Solution Status: "), res$bound$message,
          sprintf(" (Aggregate Quantity X* = %.2f units)", res$X_star)
        )
      }
    })
    
    # Tab 2 Left Table: Unconstrained Square-Root Plan
    output$unconstrained_tbl <- renderTable({
      res <- disagg_results()
      dat <- res$dat
      Y_u <- res$uncon$Y
      setups <- dat$Lambda / Y_u
      cost_u <- dat$K * setups
      
      df <- data.frame(
        Family = dat$Family,
        Allocated_Y = sprintf("%.2f", Y_u),
        Share_Pct = sprintf("%.2f%%", (Y_u / res$X_star) * 100),
        Setups_Per_Yr = sprintf("%.2f", setups),
        Annual_Setup_Cost = sprintf("$%.2f", cost_u),
        stringsAsFactors = FALSE
      )
      tot <- data.frame(
        Family = "Total",
        Allocated_Y = sprintf("%.2f", sum(Y_u)),
        Share_Pct = "100.00%",
        Setups_Per_Yr = sprintf("%.2f", sum(setups)),
        Annual_Setup_Cost = sprintf("$%.2f", sum(cost_u)),
        stringsAsFactors = FALSE
      )
      rbind(df, tot)
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # Tab 2 Right Table: Bounded Square-Root Plan
    output$bounded_tbl <- renderTable({
      res <- disagg_results()
      req(res$bound$feasible)
      dat <- res$dat
      Y_b <- res$bound$Y
      setups <- dat$Lambda / Y_b
      cost_b <- dat$K * setups
      
      df <- data.frame(
        Family = dat$Family,
        Allocated_Y = sprintf("%.2f", Y_b),
        Bound_Status = res$bound$status,
        Setups_Per_Yr = sprintf("%.2f", setups),
        Annual_Setup_Cost = sprintf("$%.2f", cost_b),
        stringsAsFactors = FALSE
      )
      tot <- data.frame(
        Family = "Total",
        Allocated_Y = sprintf("%.2f", sum(Y_b)),
        Bound_Status = "",
        Setups_Per_Yr = sprintf("%.2f", sum(setups)),
        Annual_Setup_Cost = sprintf("$%.2f", sum(cost_b)),
        stringsAsFactors = FALSE
      )
      rbind(df, tot)
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # Tab 2 Whole-Unit Rounded Table
    output$rounded_tbl <- renderTable({
      res <- disagg_results()
      req(res$bound$feasible)
      dat <- res$dat
      Y_int <- round_preserving_sum(res$bound$Y)
      setups <- dat$Lambda / Y_int
      cost_int <- dat$K * setups
      
      df <- data.frame(
        Family = dat$Family,
        Exact_Y = sprintf("%.2f", res$bound$Y),
        Rounded_Whole_Y = sprintf("%d", as.integer(Y_int)),
        Setups_Per_Yr = sprintf("%.2f", setups),
        Annual_Setup_Cost = sprintf("$%.2f", cost_int),
        stringsAsFactors = FALSE
      )
      tot <- data.frame(
        Family = "Total",
        Exact_Y = sprintf("%.2f", sum(res$bound$Y)),
        Rounded_Whole_Y = sprintf("%d", as.integer(sum(Y_int))),
        Setups_Per_Yr = sprintf("%.2f", sum(setups)),
        Annual_Setup_Cost = sprintf("$%.2f", sum(cost_int)),
        stringsAsFactors = FALSE
      )
      rbind(df, tot)
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # Tab 2 Cost Comparison Table
    output$cost_summary_tbl <- renderTable({
      res <- disagg_results()
      dat <- res$dat
      cost_u <- sum(dat$K * (dat$Lambda / res$uncon$Y))
      
      if (res$bound$feasible) {
        cost_b <- sum(dat$K * (dat$Lambda / res$bound$Y))
        diff_val <- cost_b - cost_u
        data.frame(
          Plan_Type = c("Unconstrained Square-Root Plan", "Bounded Square-Root Plan", "Cost Impact of Bounds (Bounded - Unconstrained)"),
          Total_Units_Allocated = c(sprintf("%.2f", res$X_star), sprintf("%.2f", res$X_star), "0.00"),
          Total_Annual_Setup_Cost = c(sprintf("$%.2f", cost_u), sprintf("$%.2f", cost_b), sprintf("$%.2f", diff_val)),
          stringsAsFactors = FALSE
        )
      } else {
        data.frame(
          Plan_Type = "Unconstrained Square-Root Plan",
          Total_Units_Allocated = sprintf("%.2f", res$X_star),
          Total_Annual_Setup_Cost = sprintf("$%.2f", cost_u),
          stringsAsFactors = FALSE
        )
      }
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # Tab 3 Plot 1: Production Allocation Comparison
    output$alloc_plot <- renderPlot({
      res <- disagg_results()
      dat <- res$dat
      
      df_u <- data.frame(Family = dat$Family, Plan = "Unconstrained", Units = res$uncon$Y)
      if (res$bound$feasible) {
        df_b <- data.frame(Family = dat$Family, Plan = "Bounded", Units = res$bound$Y)
        plot_df <- rbind(df_u, df_b)
      } else {
        plot_df <- df_u
      }
      plot_df$Family <- factor(plot_df$Family, levels = dat$Family)
      
      ggplot(plot_df, aes(x = Family, y = Units, fill = Plan)) +
        geom_col(position = position_dodge(width = 0.75), width = 0.65) +
        geom_text(aes(label = sprintf("%.1f", Units)),
                  position = position_dodge(width = 0.75), vjust = -0.4, size = 3.5) +
        scale_fill_manual(values = c("Unconstrained" = "#5B6780", "Bounded" = "#17284B")) +
        labs(x = "Product Family", y = "Allocated Production Units (Y_j)", fill = "Allocation Plan") +
        theme_minimal(base_size = 12) +
        theme(
          legend.position = "bottom",
          panel.grid.minor = element_blank()
        )
    })
    
    # Tab 3 Plot 2: Annual Setup Cost Comparison
    output$cost_plot <- renderPlot({
      res <- disagg_results()
      dat <- res$dat
      
      cost_u <- dat$K * (dat$Lambda / res$uncon$Y)
      df_u <- data.frame(Family = dat$Family, Plan = "Unconstrained", Cost = cost_u)
      if (res$bound$feasible) {
        cost_b <- dat$K * (dat$Lambda / res$bound$Y)
        df_b <- data.frame(Family = dat$Family, Plan = "Bounded", Cost = cost_b)
        plot_df <- rbind(df_u, df_b)
      } else {
        plot_df <- df_u
      }
      plot_df$Family <- factor(plot_df$Family, levels = dat$Family)
      
      ggplot(plot_df, aes(x = Family, y = Cost, fill = Plan)) +
        geom_col(position = position_dodge(width = 0.75), width = 0.65) +
        geom_text(aes(label = sprintf("$%.0f", Cost)),
                  position = position_dodge(width = 0.75), vjust = -0.4, size = 3.5) +
        scale_fill_manual(values = c("Unconstrained" = "#2F6FED", "Bounded" = "#17284B")) +
        labs(x = "Product Family", y = "Annual Setup Cost ($)", fill = "Allocation Plan") +
        theme_minimal(base_size = 12) +
        theme(
          legend.position = "bottom",
          panel.grid.minor = element_blank()
        )
    })
  })
}
