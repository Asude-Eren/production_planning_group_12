# R/inventory planning/eoq_reorder_point.R
# Inventory Planning: EOQ and Reorder Point Model (Nahmias & Olsen, Ch. 4)
#   - Supports manual input and Excel (.xlsx/.xls) or CSV item file upload
#   - Holding cost entered directly as h OR as I * c (interest rate * unit cost)
#   - Flexible demand & lead time units (day, week, month, year) + working days/year
#   - Handles lead time longer than cycle time (shows orders on the way)
#   - Rounds Q* and R up to whole units and reports the rounded policy cost
#   - Clear input validation warnings and CSV download for the policy table

library(shiny)
library(ggplot2)
library(readxl)

# ==============================================================================
# HELPER FUNCTIONS: TIME CONVERSION, FILE READER, & EOQ SOLVER
# ==============================================================================

unit_to_per_year <- function(unit, working_days) {
  switch(
    unit,
    "year"  = 1,
    "month" = 12,
    "week"  = 52,
    "day"   = working_days,
    1
  )
}

read_eoq_file <- function(file_input) {
  req(file_input)
  ext <- tolower(tools::file_ext(file_input$datapath))
  if (ext %in% c("xlsx", "xls")) {
    as.data.frame(readxl::read_excel(file_input$datapath))
  } else {
    read.csv(file_input$datapath, stringsAsFactors = FALSE)
  }
}

format_cycle_time <- function(t_years, working_days) {
  t_days <- t_years * working_days
  t_weeks <- t_years * 52
  t_months <- t_years * 12
  if (t_years >= 1) {
    sprintf("%.2f years (%.1f months)", t_years, t_months)
  } else if (t_months >= 2) {
    sprintf("%.2f months (%.1f weeks)", t_months, t_weeks)
  } else if (t_weeks >= 2) {
    sprintf("%.2f weeks (%.1f working days)", t_weeks, t_days)
  } else {
    sprintf("%.1f working days", t_days)
  }
}

compute_eoq_policy <- function(demand_raw, demand_unit, order_cost_K,
                               h_mode, h_direct, interest_pct, unit_cost_c,
                               lead_time_raw, lt_unit, working_days) {
  # Validate working days
  if (is.null(working_days) || is.na(working_days) || working_days <= 0) {
    return(list(valid = FALSE, msg = "Working days per year must be a positive number."))
  }
  if (is.null(demand_raw) || is.na(demand_raw) || demand_raw <= 0) {
    return(list(valid = FALSE, msg = "Demand rate must be provided and greater than 0."))
  }
  if (is.null(order_cost_K) || is.na(order_cost_K) || order_cost_K <= 0) {
    return(list(valid = FALSE, msg = "Ordering / setup cost (K) must be provided and greater than 0."))
  }
  if (is.null(lead_time_raw) || is.na(lead_time_raw) || lead_time_raw < 0) {
    return(list(valid = FALSE, msg = "Lead time (tau) cannot be missing or negative."))
  }
  
  # Compute annual holding cost h
  if (h_mode == "direct") {
    if (is.null(h_direct) || is.na(h_direct) || h_direct <= 0) {
      return(list(valid = FALSE, msg = "Direct annual holding cost (h) must be greater than 0."))
    }
    h_annual <- h_direct
    c_val <- if (!is.null(unit_cost_c) && !is.na(unit_cost_c) && unit_cost_c >= 0) unit_cost_c else 0
  } else {
    if (is.null(interest_pct) || is.na(interest_pct) || interest_pct <= 0) {
      return(list(valid = FALSE, msg = "Annual holding interest rate (I %) must be greater than 0."))
    }
    if (is.null(unit_cost_c) || is.na(unit_cost_c) || unit_cost_c <= 0) {
      return(list(valid = FALSE, msg = "Unit cost (c) must be greater than 0 when computing h = I * c."))
    }
    h_annual <- (interest_pct / 100) * unit_cost_c
    c_val <- unit_cost_c
  }
  
  # Convert demand and lead time to annual basis
  lambda_yr <- demand_raw * unit_to_per_year(demand_unit, working_days)
  tau_yr <- lead_time_raw / unit_to_per_year(lt_unit, working_days)
  
  # Exact (continuous) EOQ policy
  q_exact <- sqrt((2 * order_cost_K * lambda_yr) / h_annual)
  n_exact <- lambda_yr / q_exact
  t_exact <- q_exact / lambda_yr
  ord_cost_exact <- (order_cost_K * lambda_yr) / q_exact
  hold_cost_exact <- (h_annual * q_exact) / 2
  rel_cost_exact <- ord_cost_exact + hold_cost_exact
  purch_cost <- c_val * lambda_yr
  tot_cost_exact <- rel_cost_exact + purch_cost
  
  r_pos_exact <- lambda_yr * tau_yr
  m_exact <- floor(tau_yr / t_exact)
  r_eff_exact <- r_pos_exact - m_exact * q_exact
  if (r_eff_exact < 0) r_eff_exact <- 0
  
  # Rounded-up (whole unit) policy
  q_round <- ceiling(q_exact)
  n_round <- lambda_yr / q_round
  t_round <- q_round / lambda_yr
  ord_cost_round <- (order_cost_K * lambda_yr) / q_round
  hold_cost_round <- (h_annual * q_round) / 2
  rel_cost_round <- ord_cost_round + hold_cost_round
  tot_cost_round <- rel_cost_round + purch_cost
  
  r_pos_round <- ceiling(r_pos_exact)
  m_round <- floor(tau_yr / t_round)
  r_eff_raw <- r_pos_exact - m_round * q_round
  if (abs(r_eff_raw) < 1e-9) r_eff_raw <- 0
  r_eff_round <- ceiling(r_eff_raw)
  if (r_eff_round >= q_round) {
    m_round <- m_round + 1L
    r_eff_round <- 0L
  }
  
  # Cycle time in user's demand unit for friendly summary
  t_round_in_wd <- t_round * working_days
  t_round_in_wk <- t_round * 52
  t_round_in_mo <- t_round * 12
  
  list(
    valid = TRUE,
    lambda_yr = lambda_yr,
    tau_yr = tau_yr,
    K = order_cost_K,
    h = h_annual,
    c = c_val,
    purch_cost = purch_cost,
    working_days = working_days,
    # Exact
    q_exact = q_exact,
    n_exact = n_exact,
    t_exact = t_exact,
    ord_cost_exact = ord_cost_exact,
    hold_cost_exact = hold_cost_exact,
    rel_cost_exact = rel_cost_exact,
    tot_cost_exact = tot_cost_exact,
    r_pos_exact = r_pos_exact,
    m_exact = m_exact,
    r_eff_exact = r_eff_exact,
    # Rounded
    q_round = q_round,
    n_round = n_round,
    t_round = t_round,
    t_round_wd = t_round_in_wd,
    t_round_wk = t_round_in_wk,
    t_round_mo = t_round_in_mo,
    ord_cost_round = ord_cost_round,
    hold_cost_round = hold_cost_round,
    rel_cost_round = rel_cost_round,
    tot_cost_round = tot_cost_round,
    r_pos_round = r_pos_round,
    m_round = m_round,
    r_eff_round = r_eff_round
  )
}

# ==============================================================================
# MODULE UI
# ==============================================================================

eoq_reorder_point_ui <- function(id) {
  ns <- NS(id)
  
  local_css <- sprintf("
    #%1$s .eoq-callout {
      background: #FFFFFF;
      border: 1px solid #C9D1E0;
      border-left: 4px solid #E06D53;
      padding: 12px 16px;
      margin-bottom: 14px;
      border-radius: 2px;
      color: #17284B;
      font-weight: 600;
      font-size: 1.00rem;
    }
    #%1$s .eoq-warning {
      background: #FFF4F1;
      border: 1px solid #E06D53;
      border-left: 4px solid #C0392B;
      padding: 12px 16px;
      margin-bottom: 14px;
      border-radius: 2px;
      color: #8B1E14;
      font-weight: 600;
      font-size: 0.96rem;
    }
    #%1$s .eoq-sec-hdr {
      color: #17284B;
      font-weight: 600;
      font-size: 0.98rem;
      display: inline-block;
      border-bottom: 2px solid #E06D53;
      padding-bottom: 2px;
      margin-top: 10px;
      margin-bottom: 10px;
    }
    #%1$s table.table thead th {
      background-color: #17284B !important;
      color: #FFFFFF !important;
      font-weight: 600;
      border-bottom: 2px solid #17284B;
    }
    #%1$s .sidebar-subhdr {
      color: #17284B;
      font-weight: 600;
      font-size: 0.92rem;
      display: inline-block;
      border-bottom: 2px solid #E06D53;
      padding-bottom: 2px;
      margin-top: 8px;
      margin-bottom: 8px;
    }
  ", ns("wrap"))
  
  div(
    id = ns("wrap"),
    tags$head(tags$style(HTML(local_css))),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        radioButtons(
          ns("data_source"),
          "Input source",
          choices = c(
            "Example item (standard)" = "ex1",
            "Example item (long lead time)" = "ex2",
            "Enter manually" = "manual",
            "Upload a file (.xlsx, .csv)" = "upload"
          ),
          selected = "ex1"
        ),
        
        # File upload controls
        conditionalPanel(
          condition = sprintf("input['%s'] == 'upload'", ns("data_source")),
          fileInput(ns("file_item"), "Upload Item Data (.xlsx, .csv)", accept = c(".csv", ".xlsx", ".xls")),
          selectInput(ns("sel_item_row"), "Select item row:", choices = "1"),
          selectInput(ns("col_item"), "Item Name Column:", choices = character(0)),
          selectInput(ns("col_demand"), "Demand Column:", choices = character(0)),
          selectInput(ns("col_K"), "Order Cost (K) Column:", choices = character(0)),
          selectInput(ns("col_hc"), "Holding Cost (h) or Unit Cost (c) Column:", choices = character(0)),
          selectInput(ns("col_lt"), "Lead Time (tau) Column:", choices = character(0)),
          actionButton(ns("apply_row"), "Load Selected Item", class = "btn-outline-primary btn-sm"),
          hr()
        ),
        
        div(class = "sidebar-subhdr", "Item & cost inputs"),
        textInput(ns("item_name"), "Item name", value = "Standard Widget"),
        fluidRow(
          column(7, numericInput(ns("demand"), "Demand rate", value = 1200, min = 0)),
          column(5, selectInput(ns("demand_unit"), "Unit",
                                choices = c("Year" = "year", "Month" = "month", "Week" = "week", "Day" = "day"),
                                selected = "year"))
        ),
        numericInput(ns("order_cost_K"), "Ordering / setup cost (K)", value = 50, min = 0),
        
        radioButtons(
          ns("h_mode"),
          "Holding cost method",
          choices = c(
            "Direct holding cost (h)" = "direct",
            "Interest rate x unit cost (I * c)" = "ic"
          ),
          selected = "ic"
        ),
        
        conditionalPanel(
          condition = sprintf("input['%s'] == 'direct'", ns("h_mode")),
          numericInput(ns("h_direct"), "Annual holding cost per unit (h)", value = 2.5, min = 0, step = 0.1)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'ic'", ns("h_mode")),
          numericInput(ns("interest_pct"), "Annual holding rate I (%)", value = 25, min = 0, step = 1),
          numericInput(ns("unit_cost_c"), "Unit purchase cost (c)", value = 10, min = 0, step = 0.5)
        ),
        
        div(class = "sidebar-subhdr", "Lead time & calendar"),
        fluidRow(
          column(7, numericInput(ns("lead_time"), "Lead time (tau)", value = 2, min = 0, step = 0.5)),
          column(5, selectInput(ns("lt_unit"), "Unit",
                                choices = c("Year" = "year", "Month" = "month", "Week" = "week", "Day" = "day"),
                                selected = "week"))
        ),
        numericInput(ns("working_days"), "Working days per year", value = 250, min = 1, max = 366, step = 1),
        
        br(),
        downloadButton(ns("dl_policy"), "Download Policy Table (.csv)", class = "btn-outline-primary btn-sm")
      ),
      
      mainPanel(
        width = 9,
        uiOutput(ns("top_callout")),
        
        tabsetPanel(
          id = ns("tabs"),
          
          # TAB 1: POLICY RESULTS TABLE
          tabPanel(
            "Results & Policy Summary",
            br(),
            div(class = "eoq-sec-hdr", "EOQ & reorder point policy table (exact vs. rounded)"),
            div(style = "overflow-x: auto;", tableOutput(ns("policy_tbl"))),
            div(class = "eoq-sec-hdr", "Annual cost breakdown"),
            div(style = "overflow-x: auto;", tableOutput(ns("cost_tbl"))),
            div(class = "eoq-sec-hdr", "Reorder point & pipeline orders detail"),
            uiOutput(ns("rop_detail"))
          ),
          
          # TAB 2: INVENTORY LEVEL OVER TIME
          tabPanel(
            "Inventory Plot",
            br(),
            div(class = "eoq-sec-hdr", "Inventory level over time (sawtooth diagram)"),
            plotOutput(ns("inv_plot"), height = "420px"),
            p(
              class = "text-muted",
              style = "font-size: 0.88rem;",
              "On-hand inventory drops linearly at slope -lambda and jumps by Q* when each order arrives. The dashed orange line marks the effective on-hand reorder point R."
            )
          ),
          
          # TAB 3: TOTAL COST CURVE
          tabPanel(
            "Cost Curve",
            br(),
            div(class = "eoq-sec-hdr", "Annual relevant cost vs. order quantity"),
            plotOutput(ns("cost_plot"), height = "400px"),
            p(
              class = "text-muted",
              style = "font-size: 0.88rem;",
              "The total relevant cost curve G(Q) = K*lambda/Q + h*Q/2 reaches its minimum where annual ordering cost equals annual holding cost."
            )
          )
        )
      )
    )
  )
}

# ==============================================================================
# MODULE SERVER
# ==============================================================================

eoq_reorder_point_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # Example presets
    observeEvent(input$data_source, {
      if (input$data_source == "ex1") {
        updateTextInput(session, "item_name", value = "Standard Widget")
        updateNumericInput(session, "demand", value = 1200)
        updateSelectInput(session, "demand_unit", selected = "year")
        updateNumericInput(session, "order_cost_K", value = 50)
        updateRadioButtons(session, "h_mode", selected = "ic")
        updateNumericInput(session, "interest_pct", value = 25)
        updateNumericInput(session, "unit_cost_c", value = 10)
        updateNumericInput(session, "lead_time", value = 2)
        updateSelectInput(session, "lt_unit", selected = "week")
        updateNumericInput(session, "working_days", value = 250)
      } else if (input$data_source == "ex2") {
        updateTextInput(session, "item_name", value = "Imported Bearing")
        updateNumericInput(session, "demand", value = 2400)
        updateSelectInput(session, "demand_unit", selected = "year")
        updateNumericInput(session, "order_cost_K", value = 40)
        updateRadioButtons(session, "h_mode", selected = "direct")
        updateNumericInput(session, "h_direct", value = 3)
        updateNumericInput(session, "lead_time", value = 10)
        updateSelectInput(session, "lt_unit", selected = "week")
        updateNumericInput(session, "working_days", value = 250)
      }
    }, ignoreInit = TRUE)
    
    # Uploaded data storage
    uploaded_df <- reactiveVal(NULL)
    
    observeEvent(input$file_item, {
      df <- tryCatch(read_eoq_file(input$file_item), error = function(e) NULL)
      req(!is.null(df), nrow(df) >= 1)
      uploaded_df(df)
      cols <- names(df)
      num_cols <- cols[sapply(df, is.numeric)]
      
      item_g <- cols[grep("item|code|name|sku|part", cols, ignore.case = TRUE)][1]
      if (is.na(item_g)) item_g <- cols[1]
      dem_g <- num_cols[grep("demand|lambda|annual|qty", num_cols, ignore.case = TRUE)][1]
      if (is.na(dem_g)) dem_g <- num_cols[min(1, length(num_cols))]
      k_g <- num_cols[grep("^k$|order.*cost|setup", num_cols, ignore.case = TRUE)][1]
      if (is.na(k_g)) k_g <- num_cols[min(2, length(num_cols))]
      hc_g <- num_cols[grep("^h$|^c$|hold|unit.*cost|price", num_cols, ignore.case = TRUE)][1]
      if (is.na(hc_g)) hc_g <- num_cols[min(3, length(num_cols))]
      lt_g <- num_cols[grep("lead|tau|^lt$", num_cols, ignore.case = TRUE)][1]
      if (is.na(lt_g)) lt_g <- num_cols[min(4, length(num_cols))]
      
      updateSelectInput(session, "sel_item_row", choices = seq_len(nrow(df)), selected = "1")
      updateSelectInput(session, "col_item", choices = cols, selected = item_g)
      updateSelectInput(session, "col_demand", choices = num_cols, selected = dem_g)
      updateSelectInput(session, "col_K", choices = num_cols, selected = k_g)
      updateSelectInput(session, "col_hc", choices = num_cols, selected = hc_g)
      updateSelectInput(session, "col_lt", choices = num_cols, selected = lt_g)
    })
    
    observeEvent(input$apply_row, {
      df <- uploaded_df()
      req(!is.null(df), nrow(df) >= 1)
      idx <- as.integer(input$sel_item_row)
      req(!is.na(idx), idx >= 1, idx <= nrow(df))
      
      if (nzchar(input$col_item) && input$col_item %in% names(df)) {
        updateTextInput(session, "item_name", value = as.character(df[[input$col_item]][idx]))
      }
      if (nzchar(input$col_demand) && input$col_demand %in% names(df)) {
        updateNumericInput(session, "demand", value = as.numeric(df[[input$col_demand]][idx]))
      }
      if (nzchar(input$col_K) && input$col_K %in% names(df)) {
        updateNumericInput(session, "order_cost_K", value = as.numeric(df[[input$col_K]][idx]))
      }
      if (nzchar(input$col_hc) && input$col_hc %in% names(df)) {
        if (input$h_mode == "direct") {
          updateNumericInput(session, "h_direct", value = as.numeric(df[[input$col_hc]][idx]))
        } else {
          updateNumericInput(session, "unit_cost_c", value = as.numeric(df[[input$col_hc]][idx]))
        }
      }
      if (nzchar(input$col_lt) && input$col_lt %in% names(df)) {
        updateNumericInput(session, "lead_time", value = as.numeric(df[[input$col_lt]][idx]))
      }
    })
    
    # Core reactive EOQ calculation
    res <- reactive({
      compute_eoq_policy(
        demand_raw = input$demand,
        demand_unit = input$demand_unit,
        order_cost_K = input$order_cost_K,
        h_mode = input$h_mode,
        h_direct = input$h_direct,
        interest_pct = input$interest_pct,
        unit_cost_c = input$unit_cost_c,
        lead_time_raw = input$lead_time,
        lt_unit = input$lt_unit,
        working_days = input$working_days
      )
    })
    
    # One-sentence policy summary callout or warning banner
    output$top_callout <- renderUI({
      r <- res()
      if (!r$valid) {
        return(div(class = "eoq-warning", paste("Input warning:", r$msg)))
      }
      
      cycle_txt <- format_cycle_time(r$t_round, r$working_days)
      summary_txt <- if (r$m_round > 0) {
        sprintf(
          "Order %.0f units when on-hand stock falls to %.0f units (%d order(s) already on the way; inventory position = %.0f units); this happens about every %s.",
          r$q_round, r$r_eff_round, r$m_round, r$r_pos_round, cycle_txt
        )
      } else {
        sprintf(
          "Order %.0f units when the stock falls to %.0f units; this happens about every %s.",
          r$q_round, r$r_eff_round, cycle_txt
        )
      }
      
      tagList(
        div(class = "eoq-callout", summary_txt),
        p(
          class = "text-muted",
          style = "font-size: 0.88rem; margin-top: -8px; margin-bottom: 10px;",
          sprintf(
            "Item: %s | Annual demand lambda = %.2f units/year | h = %.4f /unit-year | Lead time tau = %.4f years (%.1f working days)",
            input$item_name, r$lambda_yr, r$h, r$tau_yr, r$tau_yr * r$working_days
          )
        )
      )
    })
    
    # Policy summary data frame (reused for table + CSV download)
    policy_df <- reactive({
      r <- res()
      req(r$valid)
      data.frame(
        Metric = c(
          "Order quantity (Q*)",
          "Orders per year (lambda / Q)",
          "Time between orders (T, years)",
          "Time between orders (T, working days)",
          "Time between orders (T, weeks)",
          "Inventory-position reorder point (R = lambda * tau)",
          "Orders already on the way (floor(tau / T))",
          "Effective on-hand reorder point (R_eff)"
        ),
        Exact = c(
          sprintf("%.2f units", r$q_exact),
          sprintf("%.2f orders/yr", r$n_exact),
          sprintf("%.4f yr", r$t_exact),
          sprintf("%.2f days", r$t_exact * r$working_days),
          sprintf("%.2f weeks", r$t_exact * 52),
          sprintf("%.2f units", r$r_pos_exact),
          sprintf("%d order(s)", r$m_exact),
          sprintf("%.2f units", r$r_eff_exact)
        ),
        Rounded_Policy = c(
          sprintf("%.0f units", r$q_round),
          sprintf("%.2f orders/yr", r$n_round),
          sprintf("%.4f yr", r$t_round),
          sprintf("%.2f days", r$t_round_wd),
          sprintf("%.2f weeks", r$t_round_wk),
          sprintf("%.0f units", r$r_pos_round),
          sprintf("%d order(s)", r$m_round),
          sprintf("%.0f units", r$r_eff_round)
        ),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    })
    
    output$policy_tbl <- renderTable({
      req(res()$valid)
      df <- policy_df()
      names(df) <- c("Metric", "Exact (unrounded)", "Rounded-up policy")
      df
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    output$cost_tbl <- renderTable({
      r <- res()
      req(r$valid)
      df <- data.frame(
        Cost_Component = c(
          "Annual ordering cost (K * lambda / Q)",
          "Annual holding cost (h * Q / 2)",
          "Total relevant annual cost (ordering + holding)"
        ),
        Exact = sprintf("%.2f", c(r$ord_cost_exact, r$hold_cost_exact, r$rel_cost_exact)),
        Rounded_Policy = sprintf("%.2f", c(r$ord_cost_round, r$hold_cost_round, r$rel_cost_round)),
        Difference = sprintf("%+.2f", c(
          r$ord_cost_round - r$ord_cost_exact,
          r$hold_cost_round - r$hold_cost_exact,
          r$rel_cost_round - r$rel_cost_exact
        )),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      if (r$c > 0) {
        purch_row <- data.frame(
          Cost_Component = c("Annual purchase cost (c * lambda)", "Grand total annual cost"),
          Exact = sprintf("%.2f", c(r$purch_cost, r$tot_cost_exact)),
          Rounded_Policy = sprintf("%.2f", c(r$purch_cost, r$tot_cost_round)),
          Difference = sprintf("%+.2f", c(0, r$tot_cost_round - r$tot_cost_exact)),
          check.names = FALSE,
          stringsAsFactors = FALSE
        )
        df <- rbind(df, purch_row)
      }
      names(df) <- c("Cost component", "Exact policy", "Rounded policy", "Difference")
      df
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    output$rop_detail <- renderUI({
      r <- res()
      req(r$valid)
      if (r$m_round > 0) {
        p(
          sprintf(
            "Lead time (%.2f working days) is longer than the cycle time (%.2f working days). Therefore, %d order(s) are already on the way when a new order is triggered. Total demand during lead time is %.2f units (rounded up to %.0f units). Subtracting %d x %.0f = %.0f units in transit leaves an effective on-hand reorder point of %.0f units.",
            r$tau_yr * r$working_days, r$t_round_wd, r$m_round,
            r$r_pos_exact, r$r_pos_round,
            r$m_round, r$q_round, r$m_round * r$q_round, r$r_eff_round
          )
        )
      } else {
        p(
          sprintf(
            "Lead time (%.2f working days) is shorter than or equal to the cycle time (%.2f working days), so no orders are already on the way (0 in transit). Trigger a new order of %.0f units whenever on-hand inventory reaches %.0f units.",
            r$tau_yr * r$working_days, r$t_round_wd, r$q_round, r$r_eff_round
          )
        )
      }
    })
    
    # TAB 2: INVENTORY LEVEL OVER TIME (SAWTOOTH PLOT)
    output$inv_plot <- renderPlot({
      r <- res()
      req(r$valid)
      
      t_cyc_wd <- r$t_round_wd
      lt_wd <- r$tau_yr * r$working_days
      n_cycles <- max(4, ceiling(lt_wd / t_cyc_wd) + 2)
      n_cycles <- min(n_cycles, 10)
      
      xs <- numeric(0)
      ys <- numeric(0)
      for (k in 0:(n_cycles - 1)) {
        t_start <- k * t_cyc_wd
        t_end <- (k + 1) * t_cyc_wd
        xs <- c(xs, t_start, t_end, t_end)
        ys <- c(ys, r$q_round, 0, r$q_round)
      }
      saw_df <- data.frame(t = xs, I = ys)
      
      # Trigger point before the final arrival shown
      t_arrive <- n_cycles * t_cyc_wd
      t_order <- t_arrive - lt_wd
      show_lt <- (lt_wd > 0 && t_order >= 0)
      
      p <- ggplot(saw_df, aes(x = t, y = I)) +
        geom_line(color = "#17284B", linewidth = 1.05) +
        geom_hline(yintercept = r$r_eff_round, color = "#E06D53", linetype = "dashed", linewidth = 0.9) +
        annotate(
          "text",
          x = 0,
          y = r$r_eff_round,
          label = sprintf("R_eff = %.0f", r$r_eff_round),
          vjust = -0.6, hjust = 0, color = "#E06D53", fontface = "bold", size = 3.5
        )
      
      if (show_lt) {
        p <- p +
          annotate(
            "segment",
            x = t_order, xend = t_arrive,
            y = r$r_eff_round, yend = r$r_eff_round,
            color = "#5B7A9D", linewidth = 1.0,
            arrow = arrow(ends = "both", length = unit(0.18, "cm"))
          ) +
          annotate(
            "text",
            x = (t_order + t_arrive) / 2,
            y = r$r_eff_round,
            label = sprintf("Lead time (%.1f d)", lt_wd),
            vjust = 1.5, color = "#5B7A9D", fontface = "bold", size = 3.3
          ) +
          annotate(
            "point",
            x = t_order, y = r$r_eff_round,
            color = "#E06D53", size = 3.2
          )
      }
      
      p +
        labs(
          title = sprintf("Inventory level over time (Q = %.0f, T = %.1f working days)", r$q_round, t_cyc_wd),
          x = "Time (working days)",
          y = "On-hand inventory (units)"
        ) +
        theme_minimal(base_size = 12) +
        theme(
          plot.title = element_text(color = "#17284B", face = "bold", hjust = 0.5),
          panel.grid.minor = element_blank()
        )
    })
    
    # TAB 3: TOTAL RELEVANT COST CURVE
    output$cost_plot <- renderPlot({
      r <- res()
      req(r$valid)
      
      q_min <- max(1, r$q_round * 0.25)
      q_max <- r$q_round * 2.5
      q_grid <- seq(q_min, q_max, length.out = 250)
      
      cost_df <- data.frame(
        Q = rep(q_grid, 3),
        Cost = c(
          (r$K * r$lambda_yr) / q_grid,
          (r$h * q_grid) / 2,
          (r$K * r$lambda_yr) / q_grid + (r$h * q_grid) / 2
        ),
        Component = factor(
          rep(c("Ordering cost", "Holding cost", "Total relevant cost"), each = length(q_grid)),
          levels = c("Total relevant cost", "Ordering cost", "Holding cost")
        )
      )
      
      ggplot(cost_df, aes(x = Q, y = Cost, color = Component, linetype = Component)) +
        geom_line(linewidth = 1.0) +
        geom_vline(xintercept = r$q_round, color = "#E06D53", linetype = "dotted", linewidth = 0.9) +
        geom_point(
          data = data.frame(Q = r$q_round, Cost = r$rel_cost_round),
          aes(x = Q, y = Cost),
          inherit.aes = FALSE,
          color = "#E06D53", size = 3.8
        ) +
        annotate(
          "text",
          x = r$q_round,
          y = r$rel_cost_round,
          label = sprintf("Q = %.0f\nCost = %.2f", r$q_round, r$rel_cost_round),
          vjust = -0.8, hjust = 0.5, color = "#17284B", fontface = "bold", size = 3.3
        ) +
        scale_color_manual(
          values = c(
            "Total relevant cost" = "#17284B",
            "Ordering cost" = "#E06D53",
            "Holding cost" = "#5B7A9D"
          )
        ) +
        scale_linetype_manual(
          values = c(
            "Total relevant cost" = "solid",
            "Ordering cost" = "dashed",
            "Holding cost" = "dashed"
          )
        ) +
        labs(
          title = "Annual ordering, holding, and total relevant cost vs. Q",
          x = "Order quantity (Q)",
          y = "Annual cost",
          color = NULL,
          linetype = NULL
        ) +
        theme_minimal(base_size = 12) +
        theme(
          plot.title = element_text(color = "#17284B", face = "bold", hjust = 0.5),
          legend.position = "top",
          panel.grid.minor = element_blank()
        )
    })
    
    # Download CSV handler
    output$dl_policy <- downloadHandler(
      filename = function() {
        clean_name <- gsub("[^A-Za-z0-9_-]", "_", input$item_name)
        paste0("EOQ_policy_", clean_name, ".csv")
      },
      content = function(file) {
        r <- res()
        req(r$valid)
        p_df <- policy_df()
        c_df <- data.frame(
          Metric = c(
            "Annual ordering cost (K*lambda/Q)",
            "Annual holding cost (h*Q/2)",
            "Total relevant annual cost",
            if (r$c > 0) "Annual purchase cost (c*lambda)" else NULL,
            if (r$c > 0) "Grand total annual cost" else NULL
          ),
          Exact = sprintf("%.2f", c(
            r$ord_cost_exact, r$hold_cost_exact, r$rel_cost_exact,
            if (r$c > 0) c(r$purch_cost, r$tot_cost_exact) else NULL
          )),
          Rounded_Policy = sprintf("%.2f", c(
            r$ord_cost_round, r$hold_cost_round, r$rel_cost_round,
            if (r$c > 0) c(r$purch_cost, r$tot_cost_round) else NULL
          )),
          stringsAsFactors = FALSE
        )
        write.csv(rbind(p_df, c_df), file, row.names = FALSE)
      }
    )
  })
}
