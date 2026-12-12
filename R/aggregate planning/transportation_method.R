# R/transportation.R
# Aggregate Planning - Transportation Method Module

# ---- Helper Functions ----

compute_net_demand <- function(demand, i0, it) {
  n <- length(demand)
  nd <- numeric(n)
  rem_inv <- max(0, i0)
  for (t in seq_len(n)) {
    used <- min(demand[t], rem_inv)
    nd[t] <- demand[t] - used
    rem_inv <- rem_inv - used
  }
  nd[n] <- nd[n] + max(0, it - rem_inv)
  nd
}

solve_nw_corner <- function(supply, demand_tab, src_period) {
  n_rows <- length(supply)
  n_cols <- length(demand_tab) # last column is Unused Capacity
  alloc <- matrix(0, nrow = n_rows, ncol = n_cols)
  rem_s <- as.numeric(supply)
  rem_d <- as.numeric(demand_tab)
  r <- 1
  c <- 1
  eps <- 1e-9
  
  while (r <= n_rows && c <= n_cols) {
    if (rem_s[r] <= eps) {
      r <- r + 1
      next
    }
    if (rem_d[c] <= eps) {
      c <- c + 1
      next
    }
    # No backorders allowed: source period cannot exceed destination period
    if (c < n_cols && src_period[r] > c) {
      return(list(feasible = FALSE, alloc = alloc))
    }
    qty <- min(rem_s[r], rem_d[c])
    alloc[r, c] <- qty
    rem_s[r] <- rem_s[r] - qty
    rem_d[c] <- rem_d[c] - qty
    
    if (rem_s[r] <= eps) r <- r + 1
    if (rem_d[c] <= eps) c <- c + 1
  }
  
  list(feasible = TRUE, alloc = alloc)
}

solve_cheapest_cell <- function(supply, demand_tab, cost_mat, src_period) {
  n_rows <- length(supply)
  n_cols <- length(demand_tab)
  n_per <- n_cols - 1
  alloc <- matrix(0, nrow = n_rows, ncol = n_cols)
  rem_s <- as.numeric(supply)
  rem_d <- as.numeric(demand_tab)
  eps <- 1e-9
  
  # Column-by-column cheapest available cell (globally optimal without backorders)
  for (j in seq_len(n_per)) {
    if (rem_d[j] <= eps) next
    avail <- which(src_period <= j & rem_s > eps & is.finite(cost_mat[, j]))
    if (length(avail) == 0 && rem_d[j] > eps) {
      return(list(feasible = FALSE, alloc = alloc))
    }
    ord <- avail[order(cost_mat[avail, j], seq_along(avail))]
    for (r in ord) {
      if (rem_d[j] <= eps) break
      qty <- min(rem_s[r], rem_d[j])
      alloc[r, j] <- qty
      rem_s[r] <- rem_s[r] - qty
      rem_d[j] <- rem_d[j] - qty
    }
    if (rem_d[j] > 1e-6) {
      return(list(feasible = FALSE, alloc = alloc))
    }
  }
  
  # Remaining capacities go to Unused Capacity column
  alloc[, n_cols] <- pmax(0, rem_s)
  list(feasible = TRUE, alloc = alloc)
}

build_solution_summary <- function(alloc, periods, demand, net_demand, days,
                                   W, W0, I0, costs, src_period) {
  n_per <- length(periods)
  prod_reg <- numeric(n_per)
  prod_ot  <- numeric(n_per)
  prod_sub <- numeric(n_per)
  
  for (t in seq_len(n_per)) {
    r_reg <- 3 * (t - 1) + 1
    r_ot  <- 3 * (t - 1) + 2
    r_sub <- 3 * (t - 1) + 3
    prod_reg[t] <- sum(alloc[r_reg, seq_len(n_per), drop = FALSE])
    prod_ot[t]  <- sum(alloc[r_ot,  seq_len(n_per), drop = FALSE])
    prod_sub[t] <- sum(alloc[r_sub, seq_len(n_per), drop = FALSE])
  }
  
  prod_tot <- prod_reg + prod_ot + prod_sub
  hired <- c(max(0, W - W0), rep(0, n_per - 1))
  fired <- c(max(0, W0 - W), rep(0, n_per - 1))
  
  end_inv <- numeric(n_per)
  for (t in seq_len(n_per)) {
    prev_inv <- if (t == 1) I0 else end_inv[t - 1]
    end_inv[t] <- prev_inv + prod_tot[t] - demand[t]
  }
  
  # Holding cost directly from transportation tableau cells
  hold_mat <- matrix(0, nrow = 3 * n_per, ncol = n_per)
  for (r in seq_len(3 * n_per)) {
    for (j in seq_len(n_per)) {
      if (j >= src_period[r]) {
        hold_mat[r, j] <- (j - src_period[r]) * costs$hold
      }
    }
  }
  cost_hold <- sum(alloc[, seq_len(n_per), drop = FALSE] * hold_mat)
  
  cost_hire <- sum(hired) * costs$hire
  cost_fire <- sum(fired) * costs$fire
  cost_reg  <- sum(prod_reg) * costs$reg
  cost_ot   <- sum(prod_ot)  * costs$ot
  cost_sub  <- sum(prod_sub) * costs$sub
  cost_tot  <- cost_hire + cost_fire + cost_reg + cost_ot + cost_sub + cost_hold
  
  plan_df <- data.frame(
    Period            = periods,
    `Working Days`    = round(days, 2),
    `Gross Demand`    = round(demand, 2),
    `Net Demand`      = round(net_demand, 2),
    Workers           = round(rep(W, n_per), 2),
    Hired             = round(hired, 2),
    Fired             = round(fired, 2),
    `Regular Prod.`   = round(prod_reg, 2),
    `Overtime Prod.`  = round(prod_ot, 2),
    `Subcontracting`  = round(prod_sub, 2),
    `Total Prod.`     = round(prod_tot, 2),
    `Ending Inventory` = round(end_inv, 2),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  
  cost_vec <- c(
    Hiring          = cost_hire,
    Firing          = cost_fire,
    `Regular Time`  = cost_reg,
    Overtime        = cost_ot,
    Subcontracting  = cost_sub,
    `Inventory Holding` = cost_hold,
    `Total Cost`    = cost_tot
  )
  
  list(
    plan = plan_df,
    costs = cost_vec,
    cum_prod = cumsum(prod_tot),
    cum_nd = cumsum(net_demand)
  )
}

format_tableau_df <- function(alloc, row_labels, periods, supply, demand_tab) {
  df <- as.data.frame(round(alloc, 2), stringsAsFactors = FALSE)
  colnames(df) <- c(periods, "Unused Capacity")
  df$`Total Supply` <- round(supply, 2)
  df <- cbind(Source = row_labels, df, stringsAsFactors = FALSE)
  
  dem_row <- as.list(c("Demand", round(demand_tab, 2), round(sum(supply), 2)))
  names(dem_row) <- colnames(df)
  rbind(df, as.data.frame(dem_row, check.names = FALSE, stringsAsFactors = FALSE))
}

solve_transportation_full <- function(periods, demand, days, K, W, W0, I0, IT,
                                      ot_mode, ot_val, sub_cap, costs) {
  n_per <- length(periods)
  net_demand <- compute_net_demand(demand, I0, IT)
  
  cap_reg <- W * K * days
  cap_ot  <- if (ot_mode == "pct") cap_reg * (ot_val / 100) else rep(ot_val, n_per)
  cap_sub <- rep(sub_cap, n_per)
  
  # Feasibility check (no backorders)
  cum_cap <- cumsum(cap_reg + cap_ot + cap_sub)
  cum_nd  <- cumsum(net_demand)
  infeas_idx <- which(cum_cap + 1e-6 < cum_nd)
  if (length(infeas_idx) > 0) {
    p_idx <- infeas_idx[1]
    shortfall <- round(cum_nd[p_idx] - cum_cap[p_idx], 2)
    return(list(
      feasible = FALSE,
      message = paste0(
        "Infeasible plan at period '", periods[p_idx],
        "': cumulative capacity (", round(cum_cap[p_idx], 2),
        ") is less than cumulative net demand (", round(cum_nd[p_idx], 2),
        ") by ", shortfall, " units. Increase workforce, overtime, or subcontracting capacity."
      )
    ))
  }
  
  # Sources: Regular, Overtime, Subcontracting for each period
  supply <- as.numeric(rbind(cap_reg, cap_ot, cap_sub))
  src_period <- rep(seq_len(n_per), each = 3)
  src_type   <- rep(c("Regular", "Overtime", "Subcontract"), times = n_per)
  row_labels <- paste0(periods[src_period], " - ", src_type)
  
  # Cost matrix (3T x (T + 1))
  cost_mat <- matrix(Inf, nrow = 3 * n_per, ncol = n_per + 1)
  base_costs <- c(Regular = costs$reg, Overtime = costs$ot, Subcontract = costs$sub)
  for (r in seq_len(3 * n_per)) {
    i <- src_period[r]
    bc <- unname(base_costs[src_type[r]])
    for (j in i:n_per) {
      cost_mat[r, j] <- bc + (j - i) * costs$hold
    }
    cost_mat[r, n_per + 1] <- 0 # Unused Capacity
  }
  
  unused_cap <- max(0, sum(supply) - sum(net_demand))
  demand_tab <- c(net_demand, unused_cap)
  
  nw_res  <- solve_nw_corner(supply, demand_tab, src_period)
  opt_res <- solve_cheapest_cell(supply, demand_tab, cost_mat, src_period)
  
  if (!nw_res$feasible || !opt_res$feasible) {
    return(list(
      feasible = FALSE,
      message = "No feasible solution found under current capacity constraints."
    ))
  }
  
  nw_sum  <- build_solution_summary(
    nw_res$alloc, periods, demand, net_demand, days, W, W0, I0, costs, src_period
  )
  opt_sum <- build_solution_summary(
    opt_res$alloc, periods, demand, net_demand, days, W, W0, I0, costs, src_period
  )
  
  # Format unit cost display matrix
  uc_disp <- matrix("--", nrow = 3 * n_per, ncol = n_per + 1)
  finite_mask <- is.finite(cost_mat)
  uc_disp[finite_mask] <- as.character(round(cost_mat[finite_mask], 2))
  uc_df <- as.data.frame(uc_disp, stringsAsFactors = FALSE)
  colnames(uc_df) <- c(periods, "Unused Capacity")
  uc_df <- cbind(Source = row_labels, uc_df, stringsAsFactors = FALSE)
  
  list(
    feasible = TRUE,
    W = W,
    nw = nw_sum,
    opt = opt_sum,
    nw_tableau = format_tableau_df(nw_res$alloc, row_labels, periods, supply, demand_tab),
    opt_tableau = format_tableau_df(opt_res$alloc, row_labels, periods, supply, demand_tab),
    unit_cost_tbl = uc_df
  )
}


# ---- Module UI ----

transportation_ui <- function(id) {
  ns <- NS(id)
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      h4("1. Data Input"),
      fileInput(
        ns("file"),
        "Upload Excel (.xlsx/.xls) or CSV (.csv)",
        accept = c(".xlsx", ".xls", ".csv")
      ),
      checkboxInput(ns("use_sample"), "Use sample dataset (if no file uploaded)", value = TRUE),
      uiOutput(ns("col_selectors")),
      
      tags$hr(),
      h4("2. Edit Period Names"),
      uiOutput(ns("edit_periods_ui")),
      
      tags$hr(),
      h4("3. Productivity (K: units / worker / day)"),
      radioButtons(
        ns("k_mode"),
        label = NULL,
        choices = c(
          "Enter K directly" = "direct",
          "Compute K from past data" = "past"
        ),
        selected = "direct"
      ),
      conditionalPanel(
        condition = "input.k_mode == 'direct'",
        ns = ns,
        numericInput(ns("k_direct"), "Productivity K", value = 5, min = 0.01, step = 0.5)
      ),
      conditionalPanel(
        condition = "input.k_mode == 'past'",
        ns = ns,
        numericInput(ns("past_units"), "Past Units Produced", value = 10000, min = 1),
        numericInput(ns("past_workers"), "Past Number of Workers", value = 100, min = 1),
        numericInput(ns("past_days"), "Past Working Days", value = 20, min = 1)
      ),
      verbatimTextOutput(ns("k_display")),
      
      tags$hr(),
      h4("4. Plant & Capacity Data"),
      numericInput(ns("w0"), "Starting Workforce (workers)", value = 20, min = 0, step = 1),
      numericInput(ns("i0"), "Starting Inventory (units)", value = 200, min = 0, step = 10),
      numericInput(ns("it"), "Ending Inventory (units)", value = 150, min = 0, step = 10),
      
      radioButtons(
        ns("wf_mode"),
        "Workforce for Regular Capacity:",
        choices = c(
          "Level workforce (from total net demand)" = "level",
          "Use starting workforce" = "starting",
          "Enter custom workforce" = "custom"
        ),
        selected = "level"
      ),
      conditionalPanel(
        condition = "input.wf_mode == 'custom'",
        ns = ns,
        numericInput(ns("w_custom"), "Custom Workforce (workers)", value = 20, min = 0.01, step = 0.5)
      ),
      
      radioButtons(
        ns("ot_mode"),
        "Overtime Capacity Limit:",
        choices = c(
          "% of Regular Time Capacity" = "pct",
          "Fixed Units per Period" = "fixed"
        ),
        selected = "pct",
        inline = TRUE
      ),
      conditionalPanel(
        condition = "input.ot_mode == 'pct'",
        ns = ns,
        numericInput(ns("ot_pct"), "Max Overtime (% of Regular)", value = 25, min = 0, max = 200, step = 5)
      ),
      conditionalPanel(
        condition = "input.ot_mode == 'fixed'",
        ns = ns,
        numericInput(ns("ot_fixed"), "Max Overtime (units/period)", value = 500, min = 0, step = 50)
      ),
      numericInput(ns("sub_cap"), "Max Subcontracting (units/period)", value = 1000, min = 0, step = 50),
      
      tags$hr(),
      h4("5. Unit Costs"),
      fluidRow(
        column(6, numericInput(ns("c_reg"),  "Regular Time ($/unit)",  value = 20, min = 0)),
        column(6, numericInput(ns("c_ot"),   "Overtime ($/unit)",      value = 30, min = 0))
      ),
      fluidRow(
        column(6, numericInput(ns("c_sub"),  "Subcontract ($/unit)",   value = 35, min = 0)),
        column(6, numericInput(ns("c_hold"), "Holding ($/unit/per.)",  value = 3,  min = 0))
      ),
      fluidRow(
        column(6, numericInput(ns("c_hire"), "Hiring ($/worker)",      value = 400, min = 0)),
        column(6, numericInput(ns("c_fire"), "Firing ($/worker)",      value = 600, min = 0))
      )
    ),
    
    mainPanel(
      width = 8,
      h3("Aggregate Planning — Transportation Method"),
      uiOutput(ns("status_ui")),
      tabsetPanel(
        id = ns("results_tabs"),
        tabPanel(
          "Plan & Cost Summary",
          br(),
          h4("Cumulative Production vs. Cumulative Net Demand"),
          plotOutput(ns("cum_plot"), height = "340px"),
          h4("Cost Comparison: North-West Corner vs. Optimal (Cheapest Cell First)"),
          tableOutput(ns("cost_comparison_tbl")),
          h4("Optimal Aggregate Plan (Cheapest Cell First)"),
          div(style = "overflow-x: auto;", tableOutput(ns("plan_opt_tbl"))),
          h4("North-West Corner Starting Plan"),
          div(style = "overflow-x: auto;", tableOutput(ns("plan_nw_tbl")))
        ),
        tabPanel(
          "Transportation Tableaus",
          br(),
          h4("Optimal Solution Tableau (Cheapest Cell First)"),
          div(style = "overflow-x: auto;", tableOutput(ns("tableau_opt_tbl"))),
          h4("North-West Corner Starting Solution Tableau"),
          div(style = "overflow-x: auto;", tableOutput(ns("tableau_nw_tbl"))),
          h4("Unit Cost Matrix ($/unit)"),
          div(style = "overflow-x: auto;", tableOutput(ns("unit_cost_tbl")))
        ),
        tabPanel(
          "Whole Workers Comparison",
          br(),
          uiOutput(ns("whole_workers_ui"))
        )
      )
    )
  )
}


# ---- Module Server ----

transportation_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # 1. Load uploaded file or sample dataset
    raw_data <- reactive({
      if (!is.null(input$file)) {
        ext <- tolower(tools::file_ext(input$file$name))
        df <- if (ext == "csv") {
          tmp <- utils::read.csv(input$file$datapath, stringsAsFactors = FALSE, check.names = FALSE)
          if (ncol(tmp) == 1) {
            tmp <- utils::read.csv2(input$file$datapath, stringsAsFactors = FALSE, check.names = FALSE)
          }
          tmp
        } else if (ext %in% c("xlsx", "xls")) {
          as.data.frame(readxl::read_excel(input$file$datapath), stringsAsFactors = FALSE)
        } else {
          validate("Unsupported file type. Please upload an .xlsx, .xls, or .csv file.")
        }
        validate(need(nrow(df) >= 1 && ncol(df) >= 3,
                      "Uploaded file must have at least 1 row and 3 columns (Period, Demand, Working Days)."))
        df
      } else if (isTRUE(input$use_sample)) {
        data.frame(
          Period = c("Jan", "Feb", "Mar", "Apr", "May", "Jun"),
          Demand = c(1800, 1500, 2200, 2600, 2400, 1900),
          `Working Days` = c(22, 19, 21, 21, 22, 20),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
      } else {
        validate("Please upload an Excel/CSV file or enable the sample dataset.")
      }
    })
    
    # 2. Column selectors
    output$col_selectors <- renderUI({
      df <- raw_data()
      cols <- names(df)
      guess_col <- function(pattern, fallback_idx) {
        hit <- grep(pattern, cols, ignore.case = TRUE)
        if (length(hit) > 0) cols[hit[1]] else cols[min(fallback_idx, length(cols))]
      }
      tagList(
        selectInput(ns("col_period"), "Period Name Column", choices = cols,
                    selected = guess_col("period|month|week|time|donem", 1)),
        selectInput(ns("col_demand"), "Demand Forecast Column", choices = cols,
                    selected = guess_col("demand|forecast|talep", 2)),
        selectInput(ns("col_days"), "Working Days Column", choices = cols,
                    selected = guess_col("day|work|gun", 3))
      )
    })
    
    # 3. Editable period names UI
    output$edit_periods_ui <- renderUI({
      df <- raw_data()
      req(input$col_period)
      base_names <- as.character(df[[input$col_period]])
      n <- length(base_names)
      inputs <- lapply(seq_len(n), function(i) {
        column(
          width = 6,
          textInput(ns(paste0("pname_", i)), label = paste("Period", i), value = base_names[i])
        )
      })
      div(style = "max-height: 220px; overflow-y: auto; padding-right: 4px;", fluidRow(inputs))
    })
    
    # 4. Cleaned inputs reactive
    clean_inputs <- reactive({
      df <- raw_data()
      req(input$col_period, input$col_demand, input$col_days)
      
      base_names <- as.character(df[[input$col_period]])
      n <- length(base_names)
      periods <- vapply(seq_len(n), function(i) {
        val <- input[[paste0("pname_", i)]]
        if (is.null(val) || !nzchar(trimws(val))) base_names[i] else trimws(val)
      }, character(1))
      
      demand <- suppressWarnings(as.numeric(df[[input$col_demand]]))
      days   <- suppressWarnings(as.numeric(df[[input$col_days]]))
      
      validate(
        need(!any(is.na(demand)) && all(demand >= 0),
             "Demand column must contain valid non-negative numbers."),
        need(!any(is.na(days)) && all(days > 0),
             "Working Days column must contain valid positive numbers.")
      )
      
      list(periods = periods, demand = demand, days = days)
    })
    
    # 5. Productivity K
    K_val <- reactive({
      if (input$k_mode == "direct") {
        validate(need(!is.na(input$k_direct) && input$k_direct > 0, "K must be positive."))
        input$k_direct
      } else {
        validate(
          need(!is.na(input$past_units) && input$past_units > 0, "Past units must be positive."),
          need(!is.na(input$past_workers) && input$past_workers > 0, "Past workers must be positive."),
          need(!is.na(input$past_days) && input$past_days > 0, "Past working days must be positive.")
        )
        input$past_units / (input$past_workers * input$past_days)
      }
    })
    
    output$k_display <- renderText({
      paste0("Active Productivity K = ", round(K_val(), 4), " units / worker / day")
    })
    
    # 6. Workforce selection (Original W)
    W_orig <- reactive({
      ci <- clean_inputs()
      K  <- K_val()
      i0 <- if (is.na(input$i0)) 0 else input$i0
      it <- if (is.na(input$it)) 0 else input$it
      
      if (input$wf_mode == "level") {
        nd <- compute_net_demand(ci$demand, i0, it)
        sum(nd) / (K * sum(ci$days))
      } else if (input$wf_mode == "starting") {
        validate(need(!is.na(input$w0) && input$w0 >= 0, "Starting workforce must be non-negative."))
        input$w0
      } else {
        validate(need(!is.na(input$w_custom) && input$w_custom >= 0, "Custom workforce must be non-negative."))
        input$w_custom
      }
    })
    
    # 7. Solve original and (if fractional) rounded-up plans
    all_results <- reactive({
      ci <- clean_inputs()
      K  <- K_val()
      W  <- W_orig()
      W0 <- if (is.na(input$w0)) 0 else input$w0
      I0 <- if (is.na(input$i0)) 0 else input$i0
      IT <- if (is.na(input$it)) 0 else input$it
      
      ot_val  <- if (input$ot_mode == "pct") input$ot_pct else input$ot_fixed
      sub_cap <- if (is.na(input$sub_cap)) 0 else input$sub_cap
      
      costs <- list(
        hire = input$c_hire,
        fire = input$c_fire,
        hold = input$c_hold,
        reg  = input$c_reg,
        ot   = input$c_ot,
        sub  = input$c_sub
      )
      
      orig_sol <- solve_transportation_full(
        ci$periods, ci$demand, ci$days, K, W, W0, I0, IT,
        input$ot_mode, ot_val, sub_cap, costs
      )
      
      W_round <- ceiling(W - 1e-9)
      is_fractional <- abs(W - W_round) > 1e-6
      
      round_sol <- if (is_fractional) {
        solve_transportation_full(
          ci$periods, ci$demand, ci$days, K, W_round, W0, I0, IT,
          input$ot_mode, ot_val, sub_cap, costs
        )
      } else {
        NULL
      }
      
      list(
        orig = orig_sol,
        round = round_sol,
        is_fractional = is_fractional,
        W_orig = W,
        W_round = W_round
      )
    })
    
    # 8. Status & Highlights Banner
    output$status_ui <- renderUI({
      res <- all_results()
      if (!res$orig$feasible) {
        return(div(class = "alert alert-danger", strong("Infeasible: "), res$orig$message))
      }
      c_nw  <- res$orig$nw$costs[["Total Cost"]]
      c_opt <- res$orig$opt$costs[["Total Cost"]]
      savings <- c_nw - c_opt
      
      msg_ww <- if (res$is_fractional) {
        paste0(" | Workforce is fractional (", round(res$W_orig, 2),
               ") — rounded-up plan (", res$W_round, " workers) is available in 'Whole Workers Comparison'.")
      } else {
        paste0(" | Workforce: ", res$W_orig, " workers (whole number).")
      }
      
      div(
        class = "alert alert-info",
        strong("Optimal Total Cost: "), format(round(c_opt, 2), big.mark = ","),
        " | ",
        strong("North-West Corner Total Cost: "), format(round(c_nw, 2), big.mark = ","),
        " | ",
        strong("Cost Reduction: "), format(round(savings, 2), big.mark = ","),
        msg_ww
      )
    })
    
    # 9. Cumulative Production vs. Cumulative Net Demand Plot
    output$cum_plot <- renderPlot({
      res <- all_results()
      validate(need(res$orig$feasible, res$orig$message))
      
      opt <- res$orig$opt
      nw  <- res$orig$nw
      periods <- opt$plan$Period
      x <- seq_along(periods)
      
      y_max <- max(c(opt$cum_nd, opt$cum_prod, nw$cum_prod), na.rm = TRUE) * 1.12
      y_min <- 0
      
      plot(
        x, opt$cum_nd,
        type = "o", pch = 16, lwd = 2.5, col = "#1F2937",
        xaxt = "n", ylim = c(y_min, y_max),
        xlab = "Period", ylab = "Cumulative Units",
        main = "Cumulative Production vs. Cumulative Net Demand"
      )
      axis(1, at = x, labels = periods)
      grid(col = "gray85", lty = "dotted")
      
      lines(x, opt$cum_prod, type = "o", pch = 17, lwd = 2.2, lty = 2, col = "#2563EB")
      lines(x, nw$cum_prod,  type = "o", pch = 15, lwd = 2.0, lty = 3, col = "#D97706")
      
      legend(
        "topleft",
        legend = c(
          "Cumulative Net Demand",
          "Cumulative Production (Optimal - Cheapest Cell)",
          "Cumulative Production (North-West Corner)"
        ),
        col = c("#1F2937", "#2563EB", "#D97706"),
        lty = c(1, 2, 3),
        pch = c(16, 17, 15),
        lwd = c(2.5, 2.2, 2.0),
        bty = "n"
      )
    })
    
    # 10. Cost Comparison Table
    output$cost_comparison_tbl <- renderTable({
      res <- all_results()
      validate(need(res$orig$feasible, res$orig$message))
      nw_c  <- res$orig$nw$costs
      opt_c <- res$orig$opt$costs
      data.frame(
        `Cost Item` = names(opt_c),
        `North-West Corner ($)` = round(as.numeric(nw_c), 2),
        `Optimal - Cheapest Cell ($)` = round(as.numeric(opt_c), 2),
        `Difference (NW - Opt) ($)` = round(as.numeric(nw_c - opt_c), 2),
        check.names = FALSE
      )
    }, striped = TRUE, bordered = TRUE, hover = TRUE)
    
    # 11. Plan Tables
    output$plan_opt_tbl <- renderTable({
      res <- all_results()
      validate(need(res$orig$feasible, res$orig$message))
      res$orig$opt$plan
    }, striped = TRUE, bordered = TRUE, hover = TRUE)
    
    output$plan_nw_tbl <- renderTable({
      res <- all_results()
      validate(need(res$orig$feasible, res$orig$message))
      res$orig$nw$plan
    }, striped = TRUE, bordered = TRUE, hover = TRUE)
    
    # 12. Transportation Tableaus
    output$tableau_opt_tbl <- renderTable({
      res <- all_results()
      validate(need(res$orig$feasible, res$orig$message))
      res$orig$opt_tableau
    }, striped = TRUE, bordered = TRUE, hover = TRUE)
    
    output$tableau_nw_tbl <- renderTable({
      res <- all_results()
      validate(need(res$orig$feasible, res$orig$message))
      res$orig$nw_tableau
    }, striped = TRUE, bordered = TRUE, hover = TRUE)
    
    output$unit_cost_tbl <- renderTable({
      res <- all_results()
      validate(need(res$orig$feasible, res$orig$message))
      res$orig$unit_cost_tbl
    }, striped = TRUE, bordered = TRUE, hover = TRUE)
    
    # 13. Whole Workers Side-by-Side Comparison
    output$whole_workers_ui <- renderUI({
      res <- all_results()
      validate(need(res$orig$feasible, res$orig$message))
      
      if (!res$is_fractional) {
        return(div(
          class = "alert alert-success",
          paste0("The workforce (", res$W_orig, " workers) is already a whole number. No rounding up is required.")
        ))
      }
      
      tagList(
        div(
          class = "alert alert-warning",
          paste0(
            "Original workforce is fractional (W = ", round(res$W_orig, 4),
            "). Below is the side-by-side comparison with the rounded-up whole workforce (W = ",
            res$W_round, " workers) using the Optimal (Cheapest Cell First) solution."
          )
        ),
        fluidRow(
          column(
            width = 6,
            h4(paste0("Original Plan (W = ", round(res$W_orig, 2), ")")),
            tableOutput(ns("ww_cost_orig")),
            div(style = "overflow-x: auto;", tableOutput(ns("ww_plan_orig")))
          ),
          column(
            width = 6,
            h4(paste0("Rounded-Up Plan (W = ", res$W_round, ")")),
            tableOutput(ns("ww_cost_round")),
            div(style = "overflow-x: auto;", tableOutput(ns("ww_plan_round")))
          )
        )
      )
    })
    
    output$ww_cost_orig <- renderTable({
      res <- all_results()
      req(res$orig$feasible, res$is_fractional)
      c_vec <- res$orig$opt$costs
      data.frame(`Cost Item` = names(c_vec), `Cost ($)` = round(as.numeric(c_vec), 2), check.names = FALSE)
    }, striped = TRUE, bordered = TRUE)
    
    output$ww_cost_round <- renderTable({
      res <- all_results()
      req(res$is_fractional, res$round$feasible)
      c_vec <- res$round$opt$costs
      data.frame(`Cost Item` = names(c_vec), `Cost ($)` = round(as.numeric(c_vec), 2), check.names = FALSE)
    }, striped = TRUE, bordered = TRUE)
    
    output$ww_plan_orig <- renderTable({
      res <- all_results()
      req(res$orig$feasible, res$is_fractional)
      res$orig$opt$plan
    }, striped = TRUE, bordered = TRUE)
    
    output$ww_plan_round <- renderTable({
      res <- all_results()
      req(res$is_fractional, res$round$feasible)
      res$round$opt$plan
    }, striped = TRUE, bordered = TRUE)
  })
}