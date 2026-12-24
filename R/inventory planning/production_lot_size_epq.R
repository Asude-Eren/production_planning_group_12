library(shiny)
library(readxl)
library(writexl)

# ==============================================================================
# Helper Functions for Production Lot Size (EPQ) Module
# ==============================================================================

pls_epq_rate_to_annual <- function(val, unit, working_days) {
  switch(unit,
         "year"  = val,
         "month" = val * 12,
         "week"  = val * 52,
         "day"   = val * working_days,
         NA_real_
  )
}

pls_epq_time_to_years <- function(val, unit, working_days) {
  switch(unit,
         "year"  = val,
         "month" = val / 12,
         "week"  = val / 52,
         "day"   = val / working_days,
         NA_real_
  )
}

pls_epq_years_to_unit <- function(val_yr, unit, working_days) {
  switch(unit,
         "year"  = val_yr,
         "month" = val_yr * 12,
         "week"  = val_yr * 52,
         "day"   = val_yr * working_days,
         NA_real_
  )
}

pls_epq_unit_label <- function(unit) {
  switch(unit,
         "year"  = "years",
         "month" = "months",
         "week"  = "weeks",
         "day"   = "working days",
         "years"
  )
}

pls_epq_parse_num <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  if (is.numeric(x)) return(as.numeric(x))
  suppressWarnings(as.numeric(gsub(",", ".", trimws(as.character(x)))))
}

pls_epq_read_file <- function(file_path, file_name) {
  ext <- tolower(tools::file_ext(file_name))
  if (ext %in% c("xlsx", "xls")) {
    df <- as.data.frame(readxl::read_excel(file_path), stringsAsFactors = FALSE)
  } else if (ext == "csv") {
    first_line <- readLines(file_path, n = 1, warn = FALSE)
    n_semi  <- lengths(regmatches(first_line, gregexpr(";", first_line)))
    n_comma <- lengths(regmatches(first_line, gregexpr(",", first_line)))
    if (n_semi > n_comma) {
      df <- read.csv2(file_path, stringsAsFactors = FALSE, check.names = FALSE)
    } else {
      df <- read.csv(file_path, stringsAsFactors = FALSE, check.names = FALSE)
    }
  } else {
    stop("Unsupported file format. Please upload an .xlsx or .csv file.")
  }
  
  non_empty <- apply(df, 1, function(r) any(!is.na(r) & trimws(as.character(r)) != ""))
  df[non_empty, , drop = FALSE]
}

pls_epq_detect_col <- function(cols, patterns) {
  cols_low <- tolower(gsub("[^a-z0-9]", "", cols))
  for (pat in patterns) {
    idx <- grep(pat, cols_low)
    if (length(idx) > 0) return(cols[idx[1]])
  }
  cols[1]
}

pls_epq_compute_single <- function(item, demand, demand_unit, prod_rate, prod_unit,
                                   setup_cost, holding_mode, h_direct,
                                   interest_rate, unit_cost,
                                   lead_time, lead_unit, working_days,
                                   interest_is_percent = TRUE) {
  if (is.na(working_days) || working_days <= 0) {
    return(list(valid = FALSE, item = item,
                warning = "Working days per year must be a positive number."))
  }
  if (is.na(demand) || demand <= 0) {
    return(list(valid = FALSE, item = item,
                warning = "Demand rate must be provided and strictly positive (> 0)."))
  }
  if (is.na(prod_rate) || prod_rate <= 0) {
    return(list(valid = FALSE, item = item,
                warning = "Production rate (P) must be provided and strictly positive (> 0)."))
  }
  if (is.na(setup_cost) || setup_cost <= 0) {
    return(list(valid = FALSE, item = item,
                warning = "Setup cost (K) must be provided and strictly positive (> 0)."))
  }
  if (is.na(lead_time)) lead_time <- 0
  if (lead_time < 0) {
    return(list(valid = FALSE, item = item,
                warning = "Lead time cannot be negative."))
  }
  
  if (holding_mode == "direct") {
    if (is.na(h_direct) || h_direct <= 0) {
      return(list(valid = FALSE, item = item,
                  warning = "Holding cost (h) must be provided and strictly positive (> 0)."))
    }
    h <- h_direct
    c_val <- if (!is.na(unit_cost) && unit_cost >= 0) unit_cost else NA_real_
  } else {
    if (is.na(interest_rate) || interest_rate <= 0) {
      return(list(valid = FALSE, item = item,
                  warning = "Annual interest rate (I) must be provided and strictly positive (> 0)."))
    }
    if (is.na(unit_cost) || unit_cost <= 0) {
      return(list(valid = FALSE, item = item,
                  warning = "Unit cost (c) must be provided and strictly positive (> 0)."))
    }
    I_dec <- if (interest_is_percent) {
      interest_rate / 100
    } else {
      if (interest_rate > 1) interest_rate / 100 else interest_rate
    }
    c_val <- unit_cost
    h <- I_dec * c_val
  }
  
  lambda <- pls_epq_rate_to_annual(demand, demand_unit, working_days)
  P      <- pls_epq_rate_to_annual(prod_rate, prod_unit, working_days)
  tau    <- pls_epq_time_to_years(lead_time, lead_unit, working_days)
  
  if (P <= lambda) {
    return(list(
      valid = FALSE,
      item = item,
      warning = sprintf(
        "Invalid EPQ parameters: Annual production rate P (%.2f units/year) must be strictly greater than annual demand lambda (%.2f units/year). When P <= lambda, inventory cannot accumulate.",
        P, lambda
      )
    ))
  }
  
  rho       <- lambda / P
  h_prime   <- h * (1 - rho)
  Q_exact   <- sqrt((2 * setup_cost * lambda) / h_prime)
  Q_rounded <- ceiling(Q_exact)
  
  T_yr       <- Q_rounded / lambda
  T1_yr      <- Q_rounded / P
  T2_yr      <- T_yr - T1_yr
  H_max      <- Q_rounded * (1 - rho)
  avg_inv    <- H_max / 2
  runs_yr    <- lambda / Q_rounded
  setup_yr   <- (setup_cost * lambda) / Q_rounded
  holding_yr <- (h_prime * Q_rounded) / 2
  total_yr   <- setup_yr + holding_yr
  exact_cost <- sqrt(2 * setup_cost * lambda * h_prime)
  
  prod_cost_yr <- if (!is.na(c_val)) lambda * c_val else NA_real_
  grand_total  <- if (!is.na(prod_cost_yr)) total_yr + prod_cost_yr else NA_real_
  
  if (tau > 0) {
    cycles_in_lt <- tau / T_yr
    runs_on_way  <- floor(cycles_in_lt)
    eff_lt_yr    <- tau - runs_on_way * T_yr
    rop_exact    <- lambda * eff_lt_yr
    rop_rounded  <- ceiling(rop_exact)
  } else {
    runs_on_way  <- 0
    rop_rounded  <- 0
  }
  
  T_weeks <- T_yr * 52
  T1_days <- T1_yr * working_days
  T2_days <- T2_yr * working_days
  
  if (tau > 0) {
    summary_text <- sprintf(
      "For %s, produce %d units per run (every %.2f weeks) when on-hand inventory falls to %d units%s; each run lasts %.1f working days (uptime) followed by %.1f working days of downtime, reaching a maximum inventory of %.2f units at a total annual setup and holding cost of $%.2f.",
      item, Q_rounded, T_weeks, rop_rounded,
      if (runs_on_way > 0) sprintf(" (with %d run(s) already scheduled)", runs_on_way) else "",
      T1_days, T2_days, H_max, total_yr
    )
  } else {
    summary_text <- sprintf(
      "For %s, produce %d units per run about every %.2f weeks (%.2f runs/year); each production run takes %.1f working days (uptime) followed by %.1f working days of downtime, reaches a maximum inventory of %.2f units, and costs $%.2f per year.",
      item, Q_rounded, T_weeks, runs_yr, T1_days, T2_days, H_max, total_yr
    )
  }
  
  list(
    valid        = TRUE,
    warning      = "",
    item         = item,
    lambda       = lambda,
    P            = P,
    K            = setup_cost,
    h            = h,
    h_prime      = h_prime,
    c_val        = c_val,
    rho          = rho,
    Q_exact      = Q_exact,
    Q_rounded    = Q_rounded,
    T_yr         = T_yr,
    T1_yr        = T1_yr,
    T2_yr        = T2_yr,
    H_max        = H_max,
    avg_inv      = avg_inv,
    runs_yr      = runs_yr,
    setup_yr     = setup_yr,
    holding_yr   = holding_yr,
    total_yr     = total_yr,
    exact_cost   = exact_cost,
    prod_cost_yr = prod_cost_yr,
    grand_total  = grand_total,
    tau_yr       = tau,
    rop_rounded  = rop_rounded,
    runs_on_way  = runs_on_way,
    working_days = working_days,
    summary_text = summary_text
  )
}

# ==============================================================================
# UI Function
# ==============================================================================

production_lot_size_epq_ui <- function(id) {
  ns <- NS(id)
  
  fluidPage(
    titlePanel("Production Lot Size (EPQ)"),
    sidebarLayout(
      sidebarPanel(
        width = 4,
        actionButton(
          ns("load_slide_example"),
          "Load Slide Example (EPROM - Ex. 4.3)",
          class = "btn-primary",
          style = "width: 100%; margin-bottom: 14px; font-weight: 600;"
        ),
        radioButtons(
          ns("input_source"),
          "Data Input Method",
          choices = c(
            "Manual Input" = "manual",
            "Upload File (.xlsx / .csv)" = "upload"
          ),
          selected = "manual",
          inline = TRUE
        ),
        hr(),
        
        # ------------------ MANUAL INPUT PANEL ------------------
        conditionalPanel(
          condition = "input.input_source == 'manual'",
          ns = ns,
          textInput(ns("item_name"), "Item Name / Code", value = "EPROM (Slide Ex. 4.3)"),
          
          fluidRow(
            column(7, numericInput(ns("demand"), "Demand Rate", value = 2500, min = 0, step = 10)),
            column(5, selectInput(
              ns("demand_unit"), "Unit",
              choices = c("per Year" = "year", "per Month" = "month",
                          "per Week" = "week", "per Day" = "day"),
              selected = "year"
            ))
          ),
          
          fluidRow(
            column(7, numericInput(ns("prod_rate"), "Production Rate (P)", value = 10000, min = 0, step = 100)),
            column(5, selectInput(
              ns("prod_unit"), "Unit",
              choices = c("per Year" = "year", "per Month" = "month",
                          "per Week" = "week", "per Day" = "day"),
              selected = "year"
            ))
          ),
          
          numericInput(ns("setup_cost"), "Fixed Setup Cost K ($ / run)", value = 50, min = 0, step = 1),
          
          radioButtons(
            ns("holding_mode"),
            "Holding Cost Input",
            choices = c(
              "Direct (h)" = "direct",
              "Interest Rate x Unit Cost (I x c)" = "ic"
            ),
            selected = "ic"
          ),
          
          conditionalPanel(
            condition = "input.holding_mode == 'direct'",
            ns = ns,
            numericInput(ns("h_direct"), "Holding Cost h ($ / unit / year)", value = 0.60, min = 0, step = 0.05)
          ),
          
          conditionalPanel(
            condition = "input.holding_mode == 'ic'",
            ns = ns,
            fluidRow(
              column(6, numericInput(ns("interest_rate"), "Interest Rate I (%)", value = 30, min = 0, step = 1)),
              column(6, numericInput(ns("unit_cost"), "Unit Cost c ($)", value = 2, min = 0, step = 0.1))
            )
          ),
          
          fluidRow(
            column(7, numericInput(ns("lead_time"), "Lead Time (optional)", value = 0, min = 0, step = 1)),
            column(5, selectInput(
              ns("lead_unit"), "Unit",
              choices = c("Days" = "day", "Weeks" = "week",
                          "Months" = "month", "Years" = "year"),
              selected = "day"
            ))
          )
        ),
        
        # ------------------ FILE UPLOAD PANEL ------------------
        conditionalPanel(
          condition = "input.input_source == 'upload'",
          ns = ns,
          fileInput(
            ns("file_upload"),
            "Upload Excel (.xlsx) or CSV (.csv)",
            accept = c(".xlsx", ".xls", ".csv")
          ),
          helpText("Download a ready-to-use sample template with the EPROM slide dataset:"),
          div(
            style = "margin-bottom: 12px;",
            downloadButton(ns("download_template_xlsx"), "Template (.xlsx)", class = "btn-sm"),
            downloadButton(ns("download_template_csv"), "Template (.csv)", class = "btn-sm")
          ),
          radioButtons(
            ns("upload_holding_mode"),
            "Holding Cost Column Mode",
            choices = c(
              "Direct (h column)" = "direct",
              "Interest Rate x Unit Cost (I and c columns)" = "ic"
            ),
            selected = "ic"
          ),
          fluidRow(
            column(4, selectInput(
              ns("upload_demand_unit"), "Demand Unit",
              choices = c("Year" = "year", "Month" = "month",
                          "Week" = "week", "Day" = "day"),
              selected = "year"
            )),
            column(4, selectInput(
              ns("upload_prod_unit"), "Prod. Unit",
              choices = c("Year" = "year", "Month" = "month",
                          "Week" = "week", "Day" = "day"),
              selected = "year"
            )),
            column(4, selectInput(
              ns("upload_lead_unit"), "Lead Unit",
              choices = c("Day" = "day", "Week" = "week",
                          "Month" = "month", "Year" = "year"),
              selected = "day"
            ))
          ),
          uiOutput(ns("col_mapping_ui"))
        ),
        
        hr(),
        numericInput(ns("working_days"), "Working Days per Year", value = 250, min = 1, max = 366, step = 1),
        selectInput(
          ns("plot_time_unit"),
          "Plot Time Axis Unit",
          choices = c(
            "Years" = "year",
            "Months" = "month",
            "Weeks" = "week",
            "Working Days" = "day"
          ),
          selected = "year"
        )
      ),
      
      # ------------------ MAIN PANEL ------------------
      mainPanel(
        width = 8,
        uiOutput(ns("item_selector_ui")),
        uiOutput(ns("warning_box")),
        uiOutput(ns("policy_summary_box")),
        
        h4("Inventory Level Over Time"),
        plotOutput(ns("inv_plot"), height = "370px"),
        
        hr(),
        fluidRow(
          column(6, h4("EPQ Policy Results")),
          column(
            6,
            div(
              style = "text-align: right; margin-top: 6px;",
              downloadButton(ns("download_policy_xlsx"), "Download Policy (.xlsx)", class = "btn-sm btn-success"),
              downloadButton(ns("download_policy_csv"), "Download Policy (.csv)", class = "btn-sm btn-default")
            )
          )
        ),
        tableOutput(ns("results_table")),
        
        uiOutput(ns("all_items_section"))
      )
    )
  )
}

# ==============================================================================
# Server Function
# ==============================================================================

production_lot_size_epq_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # 1. Load Slide Example (Book Example 4.3: EPROM Production Run)
    observeEvent(input$load_slide_example, {
      updateRadioButtons(session, "input_source", selected = "manual")
      updateTextInput(session, "item_name", value = "EPROM (Slide Ex. 4.3)")
      updateNumericInput(session, "demand", value = 2500)
      updateSelectInput(session, "demand_unit", selected = "year")
      updateNumericInput(session, "prod_rate", value = 10000)
      updateSelectInput(session, "prod_unit", selected = "year")
      updateNumericInput(session, "setup_cost", value = 50)
      updateRadioButtons(session, "holding_mode", selected = "ic")
      updateNumericInput(session, "interest_rate", value = 30)
      updateNumericInput(session, "unit_cost", value = 2)
      updateNumericInput(session, "h_direct", value = 0.60)
      updateNumericInput(session, "lead_time", value = 0)
      updateSelectInput(session, "lead_unit", selected = "day")
      updateNumericInput(session, "working_days", value = 250)
      updateSelectInput(session, "plot_time_unit", selected = "year")
    })
    
    # Sample template dataframe (includes EPROM slide example)
    sample_template_df <- reactive({
      data.frame(
        Item            = c("EPROM (Ex. 4.3)", "Valve_A", "Bracket_B"),
        Demand          = c(2500, 12000, 4800),
        Production_Rate = c(10000, 30000, 16000),
        Setup_Cost      = c(50, 180, 95),
        Holding_Cost    = c(0.60, 2.50, 1.20),
        Interest_Rate   = c(0.30, 0.25, 0.20),
        Unit_Cost       = c(2.00, 10.00, 6.00),
        Lead_Time       = c(0, 5, 3),
        stringsAsFactors = FALSE
      )
    })
    
    output$download_template_xlsx <- downloadHandler(
      filename = function() "production_lot_size_epq_template.xlsx",
      content  = function(file) writexl::write_xlsx(sample_template_df(), file)
    )
    
    output$download_template_csv <- downloadHandler(
      filename = function() "production_lot_size_epq_template.csv",
      content  = function(file) write.csv(sample_template_df(), file, row.names = FALSE)
    )
    
    # 2. Read uploaded file
    uploaded_data <- reactive({
      req(input$file_upload)
      tryCatch(
        pls_epq_read_file(input$file_upload$datapath, input$file_upload$name),
        error = function(e) {
          showNotification(paste("File read error:", e$message), type = "error")
          NULL
        }
      )
    })
    
    # Dynamic column mapping UI for uploaded file
    output$col_mapping_ui <- renderUI({
      df <- uploaded_data()
      req(df)
      cols <- names(df)
      opt_cols <- c("None (0)" = "__none__", cols)
      
      item_def <- pls_epq_detect_col(cols, c("^item", "code", "name", "product", "sku"))
      dem_def  <- pls_epq_detect_col(cols, c("demand", "lambda", "^d$"))
      prod_def <- pls_epq_detect_col(cols, c("prod", "capacity", "^p$"))
      k_def    <- pls_epq_detect_col(cols, c("setup", "ordercost", "^k$"))
      h_def    <- pls_epq_detect_col(cols, c("holding", "carrying", "^h$"))
      i_def    <- pls_epq_detect_col(cols, c("interest", "rate", "^i$"))
      c_def    <- pls_epq_detect_col(cols, c("unitcost", "cost", "price", "^c$"))
      lt_match <- grep("lead|tau|^lt$|^l$", tolower(gsub("[^a-z0-9]", "", cols)))
      lt_def   <- if (length(lt_match) > 0) cols[lt_match[1]] else "__none__"
      
      tagList(
        hr(),
        tags$b("Map Uploaded Columns"),
        selectInput(ns("col_item"), "Item Column", choices = cols, selected = item_def),
        selectInput(ns("col_demand"), "Demand Column", choices = cols, selected = dem_def),
        selectInput(ns("col_prod"), "Production Rate (P) Column", choices = cols, selected = prod_def),
        selectInput(ns("col_k"), "Setup Cost (K) Column", choices = cols, selected = k_def),
        if (input$upload_holding_mode == "direct") {
          selectInput(ns("col_h"), "Holding Cost (h) Column", choices = cols, selected = h_def)
        } else {
          tagList(
            selectInput(ns("col_i"), "Interest Rate (I) Column (0.30 or 30)", choices = cols, selected = i_def),
            selectInput(ns("col_c"), "Unit Cost (c) Column", choices = cols, selected = c_def)
          )
        },
        selectInput(ns("col_lt"), "Lead Time Column (optional)", choices = opt_cols, selected = lt_def)
      )
    })
    
    # 3. Compute EPQ results
    all_results <- reactive({
      wd <- pls_epq_parse_num(input$working_days)
      
      if (input$input_source == "manual") {
        item_lbl <- if (!is.null(input$item_name) && nzchar(trimws(input$item_name))) {
          trimws(input$item_name)
        } else {
          "Item 1"
        }
        
        res <- pls_epq_compute_single(
          item                = item_lbl,
          demand              = pls_epq_parse_num(input$demand),
          demand_unit         = input$demand_unit,
          prod_rate           = pls_epq_parse_num(input$prod_rate),
          prod_unit           = input$prod_unit,
          setup_cost          = pls_epq_parse_num(input$setup_cost),
          holding_mode        = input$holding_mode,
          h_direct            = pls_epq_parse_num(input$h_direct),
          interest_rate       = pls_epq_parse_num(input$interest_rate),
          unit_cost           = pls_epq_parse_num(input$unit_cost),
          lead_time           = pls_epq_parse_num(input$lead_time),
          lead_unit           = input$lead_unit,
          working_days        = wd,
          interest_is_percent = TRUE
        )
        return(list(res))
      }
      
      df <- uploaded_data()
      req(df, input$col_item, input$col_demand, input$col_prod, input$col_k)
      if (input$upload_holding_mode == "direct") {
        req(input$col_h)
      } else {
        req(input$col_i, input$col_c)
      }
      
      n_rows <- nrow(df)
      if (n_rows == 0) return(list())
      
      lapply(seq_len(n_rows), function(idx) {
        item_val <- as.character(df[[input$col_item]][idx])
        if (is.na(item_val) || !nzchar(trimws(item_val))) item_val <- paste("Item", idx)
        
        lt_val <- if (!is.null(input$col_lt) && input$col_lt != "__none__") {
          pls_epq_parse_num(df[[input$col_lt]][idx])
        } else {
          0
        }
        
        h_val <- if (input$upload_holding_mode == "direct") pls_epq_parse_num(df[[input$col_h]][idx]) else NA_real_
        i_val <- if (input$upload_holding_mode == "ic") pls_epq_parse_num(df[[input$col_i]][idx]) else NA_real_
        c_val <- if (input$upload_holding_mode == "ic") pls_epq_parse_num(df[[input$col_c]][idx]) else NA_real_
        
        pls_epq_compute_single(
          item                = item_val,
          demand              = pls_epq_parse_num(df[[input$col_demand]][idx]),
          demand_unit         = input$upload_demand_unit,
          prod_rate           = pls_epq_parse_num(df[[input$col_prod]][idx]),
          prod_unit           = input$upload_prod_unit,
          setup_cost          = pls_epq_parse_num(df[[input$col_k]][idx]),
          holding_mode        = input$upload_holding_mode,
          h_direct            = h_val,
          interest_rate       = i_val,
          unit_cost           = c_val,
          lead_time           = lt_val,
          lead_unit           = input$upload_lead_unit,
          working_days        = wd,
          interest_is_percent = FALSE
        )
      })
    })
    
    # Item selector dropdown when uploaded file has multiple items
    output$item_selector_ui <- renderUI({
      if (input$input_source != "upload") return(NULL)
      res_list <- all_results()
      if (length(res_list) <= 1) return(NULL)
      
      item_choices <- setNames(
        seq_along(res_list),
        vapply(res_list, function(x) x$item, character(1))
      )
      selectInput(
        ns("selected_item_idx"),
        "Select Item for Plot and Detailed Breakdown",
        choices = item_choices,
        selected = 1
      )
    })
    
    active_result <- reactive({
      res_list <- all_results()
      if (length(res_list) == 0) return(NULL)
      idx <- 1
      if (input$input_source == "upload" && length(res_list) > 1 && !is.null(input$selected_item_idx)) {
        idx <- as.integer(input$selected_item_idx)
        if (is.na(idx) || idx < 1 || idx > length(res_list)) idx <- 1
      }
      res_list[[idx]]
    })
    
    # 4. Warning box
    output$warning_box <- renderUI({
      if (input$input_source == "upload" && is.null(input$file_upload)) {
        return(div(
          class = "alert alert-info",
          "Please upload an Excel (.xlsx) or CSV (.csv) file from the left panel, or click 'Load Slide Example' to test with the EPROM dataset."
        ))
      }
      
      res <- active_result()
      req(res)
      if (!isTRUE(res$valid)) {
        return(div(
          class = "alert alert-danger",
          tags$b("Input Warning: "), res$warning
        ))
      }
      NULL
    })
    
    # 5. One-sentence policy summary box
    output$policy_summary_box <- renderUI({
      res <- active_result()
      req(res, isTRUE(res$valid))
      div(
        class = "alert alert-success",
        style = "font-size: 15px;",
        tags$b("Recommended Policy: "), res$summary_text
      )
    })
    
    # 6. Inventory Level Over Time Plot
    output$inv_plot <- renderPlot({
      res <- active_result()
      req(res, isTRUE(res$valid))
      
      u <- input$plot_time_unit
      wd <- res$working_days
      
      T_u   <- pls_epq_years_to_unit(res$T_yr, u, wd)
      T1_u  <- pls_epq_years_to_unit(res$T1_yr, u, wd)
      T2_u  <- pls_epq_years_to_unit(res$T2_yr, u, wd)
      H     <- res$H_max
      u_lbl <- pls_epq_unit_label(u)
      
      n_cycles <- 3
      x_max <- n_cycles * T_u
      y_max <- H * 1.28
      
      par(mar = c(5, 5, 4, 2))
      plot(
        NA, xlim = c(0, x_max), ylim = c(0, y_max),
        xlab = paste0("Time (", u_lbl, ")"),
        ylab = "On-Hand Inventory (units)",
        main = paste0("EPQ Inventory Level Over Time - ", res$item),
        las = 1, bty = "l"
      )
      grid(col = "gray88", lty = "dotted")
      
      for (k in 0:(n_cycles - 1)) {
        t0 <- k * T_u
        t1 <- t0 + T1_u
        t2 <- (k + 1) * T_u
        
        polygon(
          c(t0, t1, t1), c(0, H, 0),
          col = rgb(0, 0.47, 0.42, 0.12), border = NA
        )
        
        segments(t0, 0, t1, H, col = "#00796B", lwd = 2.8)
        segments(t1, H, t2, 0, col = "#1B365D", lwd = 2.8)
      }
      
      abline(h = H, col = "#B4501E", lty = 2, lwd = 1.6)
      abline(h = H / 2, col = "gray45", lty = 3, lwd = 1.4)
      
      text(
        x = x_max * 0.99, y = H * 1.04,
        labels = sprintf("Max Inventory H = %.2f", H),
        adj = c(1, 0), col = "#B4501E", cex = 0.9, font = 2
      )
      text(
        x = x_max * 0.99, y = (H / 2) * 1.05,
        labels = sprintf("Avg Inventory H/2 = %.2f", H / 2),
        adj = c(1, 0), col = "gray35", cex = 0.85
      )
      
      if (res$tau_yr > 0 && res$rop_rounded > 0 && res$rop_rounded <= H) {
        abline(h = res$rop_rounded, col = "#D97706", lty = 4, lwd = 1.6)
        text(
          x = x_max * 0.01, y = res$rop_rounded + H * 0.03,
          labels = sprintf("ROP = %d", res$rop_rounded),
          adj = c(0, 0), col = "#B45309", cex = 0.85, font = 2
        )
      }
      
      segments(T1_u, 0, T1_u, H, col = "gray60", lty = 3)
      text(
        x = T1_u / 2, y = H * 0.12,
        labels = sprintf("T1 = %.2f", T1_u),
        col = "#00796B", cex = 0.85, font = 2
      )
      text(
        x = T1_u + T2_u / 2, y = H * 0.12,
        labels = sprintf("T2 = %.2f", T2_u),
        col = "#1B365D", cex = 0.85, font = 2
      )
      
      legend(
        "topleft",
        legend = c(
          sprintf("Producing / Uptime (slope P - lambda = %.0f/yr)", res$P - res$lambda),
          sprintf("Not Producing / Downtime (slope -lambda = -%.0f/yr)", res$lambda)
        ),
        col = c("#00796B", "#1B365D"),
        lwd = 2.8,
        bty = "n",
        cex = 0.88
      )
    })
    
    # 7. Detailed Results Table for Active Item
    output$results_table <- renderTable({
      res <- active_result()
      req(res, isTRUE(res$valid))
      wd <- res$working_days
      
      metrics <- c(
        "Annual Demand (lambda)",
        "Annual Production Rate (P)",
        "Machine Utilization (lambda / P)",
        "Holding Cost (h)",
        "Modified Holding Cost h' = h (1 - lambda/P)",
        "Exact EPQ (Q*)",
        "Rounded Production Lot Size (Q, rounded up)",
        "Maximum Inventory (H)",
        "Average Inventory (H / 2)",
        "Production Runs per Year (lambda / Q)",
        "Cycle Time (T = Q / lambda)",
        "Uptime / Production Time (T1 = Q / P)",
        "Downtime (T2 = T - T1)",
        "Annual Setup Cost (K * lambda / Q)",
        "Annual Holding Cost (h' * Q / 2)",
        "Total Annual Relevant Cost (Rounded Policy)",
        "Exact Minimum Annual Cost G(Q*)"
      )
      
      values <- c(
        sprintf("%.2f units/year", res$lambda),
        sprintf("%.2f units/year", res$P),
        sprintf("%.2f%%", res$rho * 100),
        sprintf("$%.4f /unit/year", res$h),
        sprintf("$%.4f /unit/year", res$h_prime),
        sprintf("%.2f units", res$Q_exact),
        sprintf("%d units", res$Q_rounded),
        sprintf("%.2f units", res$H_max),
        sprintf("%.2f units", res$avg_inv),
        sprintf("%.2f runs/year", res$runs_yr),
        sprintf("%.4f yr  (%.2f mo | %.2f wk | %.2f working days)",
                res$T_yr, res$T_yr * 12, res$T_yr * 52, res$T_yr * wd),
        sprintf("%.4f yr  (%.2f mo | %.2f wk | %.2f working days)",
                res$T1_yr, res$T1_yr * 12, res$T1_yr * 52, res$T1_yr * wd),
        sprintf("%.4f yr  (%.2f mo | %.2f wk | %.2f working days)",
                res$T2_yr, res$T2_yr * 12, res$T2_yr * 52, res$T2_yr * wd),
        sprintf("$%.2f /year", res$setup_yr),
        sprintf("$%.2f /year", res$holding_yr),
        sprintf("$%.2f /year", res$total_yr),
        sprintf("$%.2f /year", res$exact_cost)
      )
      
      if (!is.na(res$grand_total)) {
        metrics <- c(metrics, "Total Annual Cost Including Production Cost (lambda * c + G)")
        values  <- c(values, sprintf("$%.2f /year", res$grand_total))
      }
      
      if (res$tau_yr > 0) {
        metrics <- c(metrics, "Reorder Point (R, rounded up)", "Runs Already Scheduled During Lead Time")
        values  <- c(values, sprintf("%d units", res$rop_rounded), sprintf("%d", res$runs_on_way))
      }
      
      data.frame(Metric = metrics, Value = values, stringsAsFactors = FALSE)
    }, striped = TRUE, bordered = TRUE, width = "100%")
    
    # 8. Consolidated Policy Table (for multi-item display & Excel/CSV download)
    policy_export_df <- reactive({
      res_list <- all_results()
      if (length(res_list) == 0) return(data.frame())
      
      rows <- lapply(res_list, function(r) {
        if (!isTRUE(r$valid)) {
          return(data.frame(
            Item                = r$item,
            Status              = paste("ERROR:", r$warning),
            Annual_Demand       = NA_real_,
            Annual_Prod_Rate    = NA_real_,
            Setup_Cost_K        = NA_real_,
            Holding_Cost_h      = NA_real_,
            Modified_h_prime    = NA_real_,
            Exact_EPQ           = NA_real_,
            Rounded_EPQ         = NA_integer_,
            Max_Inventory_H     = NA_real_,
            Cycle_Time_Years    = NA_real_,
            Uptime_Years        = NA_real_,
            Downtime_Years      = NA_real_,
            Runs_Per_Year       = NA_real_,
            Annual_Setup_Cost   = NA_real_,
            Annual_Holding_Cost = NA_real_,
            Total_Annual_Cost   = NA_real_,
            Reorder_Point_R     = NA_integer_,
            stringsAsFactors    = FALSE
          ))
        }
        data.frame(
          Item                = r$item,
          Status              = "OK",
          Annual_Demand       = round(r$lambda, 2),
          Annual_Prod_Rate    = round(r$P, 2),
          Setup_Cost_K        = round(r$K, 2),
          Holding_Cost_h      = round(r$h, 4),
          Modified_h_prime    = round(r$h_prime, 4),
          Exact_EPQ           = round(r$Q_exact, 2),
          Rounded_EPQ         = as.integer(r$Q_rounded),
          Max_Inventory_H     = round(r$H_max, 2),
          Cycle_Time_Years    = round(r$T_yr, 4),
          Uptime_Years        = round(r$T1_yr, 4),
          Downtime_Years      = round(r$T2_yr, 4),
          Runs_Per_Year       = round(r$runs_yr, 2),
          Annual_Setup_Cost   = round(r$setup_yr, 2),
          Annual_Holding_Cost = round(r$holding_yr, 2),
          Total_Annual_Cost   = round(r$total_yr, 2),
          Reorder_Point_R     = as.integer(r$rop_rounded),
          stringsAsFactors    = FALSE
        )
      })
      
      do.call(rbind, rows)
    })
    
    output$all_items_section <- renderUI({
      if (input$input_source != "upload") return(NULL)
      df <- policy_export_df()
      req(nrow(df) > 0)
      tagList(
        hr(),
        h4("All Uploaded Items - EPQ Policy Table"),
        div(style = "overflow-x: auto;", tableOutput(ns("all_items_table")))
      )
    })
    
    output$all_items_table <- renderTable({
      policy_export_df()
    }, striped = TRUE, bordered = TRUE)
    
    # 9. Download Handlers
    output$download_policy_xlsx <- downloadHandler(
      filename = function() paste0("production_lot_size_epq_policy_", Sys.Date(), ".xlsx"),
      content  = function(file) writexl::write_xlsx(policy_export_df(), file)
    )
    
    output$download_policy_csv <- downloadHandler(
      filename = function() paste0("production_lot_size_epq_policy_", Sys.Date(), ".csv"),
      content  = function(file) write.csv(policy_export_df(), file, row.names = FALSE)
    )
  })
}