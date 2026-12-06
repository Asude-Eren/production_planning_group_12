# ==============================================================================
# Aggregate Planning Module: Heuristic Plans
# Methods: Zero-Inventory (Chase), Constant-Workforce (Level), Mixed Plan
# Reference: Nahmias, Production and Operations Analysis, Chapter 3
# ==============================================================================

library(shiny)
library(readxl)
library(ggplot2)
library(DT)

# ------------------------------------------------------------------------------
# Helper Functions (Data Loading & Numerical Parsing)
# ------------------------------------------------------------------------------

get_default_heuristic_data <- function() {
  data.frame(
    Period = c("Jan", "Feb", "Mar", "Apr", "May", "Jun"),
    Demand = c(1280, 640, 900, 1200, 2000, 1400),
    Working_Days = c(20, 24, 18, 26, 22, 15),
    stringsAsFactors = FALSE
  )
}

parse_num_safe <- function(x) {
  if (is.numeric(x)) return(x)
  x_chr <- trimws(as.character(x))
  num <- suppressWarnings(as.numeric(x_chr))
  bad <- is.na(num) & nzchar(x_chr) & !is.na(x_chr)
  if (any(bad)) {
    num[bad] <- suppressWarnings(as.numeric(gsub(",", ".", x_chr[bad], fixed = TRUE)))
  }
  num
}

read_aggregate_file <- function(file_path, file_name) {
  ext <- tolower(tools::file_ext(file_name))
  if (ext %in% c("xlsx", "xls")) {
    df <- as.data.frame(readxl::read_excel(file_path), stringsAsFactors = FALSE)
  } else if (ext == "csv") {
    first_line <- readLines(file_path, n = 1, warn = FALSE, encoding = "UTF-8")
    n_semi <- lengths(regmatches(first_line, gregexpr(";", first_line)))
    n_comma <- lengths(regmatches(first_line, gregexpr(",", first_line)))
    sep_char <- if (n_semi > n_comma) ";" else ","
    df <- utils::read.delim(
      file_path,
      sep = sep_char,
      header = TRUE,
      stringsAsFactors = FALSE,
      check.names = FALSE,
      encoding = "UTF-8"
    )
    # Remove UTF-8 BOM if present in first column name
    if (ncol(df) > 0) {
      names(df)[1] <- sub("^\ufeff", "", names(df)[1])
    }
  } else {
    stop("Unsupported file type. Please upload an .xlsx, .xls, or .csv file.")
  }
  # Drop completely empty rows
  df <- df[rowSums(!is.na(df) & trimws(as.character(df)) != "") > 0, , drop = FALSE]
  df
}

detect_column <- function(col_names, patterns, fallback_idx) {
  lower_names <- tolower(col_names)
  for (pat in patterns) {
    hit <- grep(pat, lower_names)
    if (length(hit) > 0) return(col_names[hit[1]])
  }
  col_names[min(fallback_idx, length(col_names))]
}

# ------------------------------------------------------------------------------
# Core Nahmias Aggregate Planning Engine
# ------------------------------------------------------------------------------

compute_net_demand <- function(demand, I0, I_end) {
  T_len <- length(demand)
  net_d <- numeric(T_len)
  rem_inv <- I0
  for (t in seq_len(T_len)) {
    req_t <- demand[t] + if (t == T_len) I_end else 0
    if (rem_inv >= req_t) {
      net_d[t] <- 0
      rem_inv <- rem_inv - req_t
    } else {
      net_d[t] <- req_t - rem_inv
      rem_inv <- 0
    }
  }
  net_d
}

#' Unified solver for Chase, Level, and Mixed heuristic plans (Nahmias Ch. 3)
#' - Level plan: change_periods = c(1)
#' - Chase plan: change_periods = 1:T
#' - Mixed plan: change_periods = c(1, user_selected_periods)
solve_heuristic_plan <- function(df, K, W0, I0, I_end, change_periods, costs, round_up = FALSE) {
  T_len <- nrow(df)
  periods <- as.character(df$Period)
  demand <- as.numeric(df$Demand)
  days <- as.numeric(df$Days)
  
  net_d <- compute_net_demand(demand, I0, I_end)
  cum_net_d <- cumsum(net_d)
  cum_days <- cumsum(days)
  
  starts <- sort(unique(c(1L, as.integer(change_periods))))
  starts <- starts[starts >= 1L & starts <= T_len]
  ends <- c(starts[-1] - 1L, T_len)
  
  workers <- numeric(T_len)
  hired <- numeric(T_len)
  fired <- numeric(T_len)
  production <- numeric(T_len)
  inventory <- numeric(T_len)
  
  prev_W <- W0
  prev_I <- I0
  eps <- 1e-9
  
  for (m in seq_along(starts)) {
    s <- starts[m]
    e <- ends[m]
    idx <- s:e
    
    # Cumulative demand required within segment [s, e] without stockouts
    # Final period includes required ending inventory (I_end)
    seg_cum_d <- cumsum(demand[idx])
    if (e == T_len) {
      seg_cum_d[length(seg_cum_d)] <- seg_cum_d[length(seg_cum_d)] + I_end
    }
    seg_net_cum <- pmax(0, seg_cum_d - prev_I)
    seg_cum_days <- cumsum(days[idx])
    
    # Minimum constant workforce in this segment so CumProd >= CumNetDemand at every t
    W_req <- max(seg_net_cum / (K * seg_cum_days))
    if (W_req < eps) W_req <- 0
    
    if (round_up) {
      W_seg <- if (W_req <= eps) 0 else ceiling(W_req - eps)
    } else {
      W_seg <- W_req
    }
    
    for (t in idx) {
      workers[t] <- W_seg
      diff_W <- W_seg - prev_W
      if (diff_W > eps) {
        hired[t] <- diff_W
        fired[t] <- 0
      } else if (diff_W < -eps) {
        hired[t] <- 0
        fired[t] <- -diff_W
      } else {
        hired[t] <- 0
        fired[t] <- 0
      }
      
      prod_t <- W_seg * K * days[t]
      inv_t <- prev_I + prod_t - demand[t]
      if (abs(inv_t) < eps) inv_t <- 0
      
      production[t] <- prod_t
      inventory[t] <- inv_t
      
      prev_W <- W_seg
      prev_I <- inv_t
    }
  }
  
  cum_prod <- cumsum(production)
  
  # Costs (Nahmias Section 3.3: holding cost charged on ending inventory)
  cost_hire <- sum(hired) * costs$c_hire
  cost_fire <- sum(fired) * costs$c_fire
  cost_hold <- sum(pmax(0, inventory)) * costs$c_hold
  cost_reg  <- sum(production) * costs$c_reg
  cost_ot   <- 0
  cost_sub  <- 0
  total_cost <- cost_hire + cost_fire + cost_hold + cost_reg + cost_ot + cost_sub
  
  plan_df <- data.frame(
    Period = periods,
    Demand = demand,
    Working_Days = days,
    Net_Demand = net_d,
    Cum_Net_Demand = cum_net_d,
    Workers = workers,
    Hired = hired,
    Fired = fired,
    Production = production,
    Cum_Production = cum_prod,
    Ending_Inventory = inventory,
    Cum_Days = cum_days,
    stringsAsFactors = FALSE
  )
  
  cost_list <- list(
    hiring = cost_hire,
    firing = cost_fire,
    holding = cost_hold,
    regular = cost_reg,
    overtime = cost_ot,
    subcontracting = cost_sub,
    total = total_cost
  )
  
  has_fractional <- any(abs(workers - round(workers)) > 1e-6)
  
  list(
    plan = plan_df,
    costs = cost_list,
    has_fractional = has_fractional
  )
}

# ------------------------------------------------------------------------------
# Table & Plot Formatters
# ------------------------------------------------------------------------------

format_plan_dt <- function(plan_df, digits_workers = 2) {
  disp <- data.frame(
    `Period` = plan_df$Period,
    `Demand` = round(plan_df$Demand, 2),
    `Working Days` = round(plan_df$Working_Days, 2),
    `Net Demand` = round(plan_df$Net_Demand, 2),
    `Workers` = round(plan_df$Workers, digits_workers),
    `Hired` = round(plan_df$Hired, digits_workers),
    `Fired` = round(plan_df$Fired, digits_workers),
    `Production` = round(plan_df$Production, 2),
    `Ending Inventory` = round(plan_df$Ending_Inventory, 2),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  
  totals <- data.frame(
    `Period` = "Total",
    `Demand` = round(sum(plan_df$Demand), 2),
    `Working Days` = round(sum(plan_df$Working_Days), 2),
    `Net Demand` = round(sum(plan_df$Net_Demand), 2),
    `Workers` = NA_real_,
    `Hired` = round(sum(plan_df$Hired), digits_workers),
    `Fired` = round(sum(plan_df$Fired), digits_workers),
    `Production` = round(sum(plan_df$Production), 2),
    `Ending Inventory` = round(sum(plan_df$Ending_Inventory), 2),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  
  out <- rbind(disp, totals)
  
  DT::datatable(
    out,
    rownames = FALSE,
    options = list(
      dom = "t",
      ordering = FALSE,
      paging = FALSE,
      scrollX = TRUE
    )
  ) |>
    DT::formatStyle(
      "Period",
      target = "row",
      fontWeight = DT::styleEqual("Total", "bold"),
      backgroundColor = DT::styleEqual("Total", "#f4f6f9")
    )
}

format_cost_comparison_dt <- function(orig_costs, whole_costs) {
  items <- c(
    "Hiring Cost",
    "Firing Cost",
    "Holding Cost (Ending Inventory)",
    "Regular Time Production Cost",
    "Overtime Cost",
    "Subcontracting Cost",
    "Total Cost"
  )
  orig_vals <- c(
    orig_costs$hiring,
    orig_costs$firing,
    orig_costs$holding,
    orig_costs$regular,
    orig_costs$overtime,
    orig_costs$subcontracting,
    orig_costs$total
  )
  whole_vals <- c(
    whole_costs$hiring,
    whole_costs$firing,
    whole_costs$holding,
    whole_costs$regular,
    whole_costs$overtime,
    whole_costs$subcontracting,
    whole_costs$total
  )
  
  df <- data.frame(
    `Cost Component` = items,
    `Original Plan` = round(orig_vals, 2),
    `Whole-Worker Plan` = round(whole_vals, 2),
    `Difference (Whole - Original)` = round(whole_vals - orig_vals, 2),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
  
  DT::datatable(
    df,
    rownames = FALSE,
    options = list(dom = "t", ordering = FALSE, paging = FALSE, scrollX = TRUE)
  ) |>
    DT::formatCurrency(
      columns = c("Original Plan", "Whole-Worker Plan", "Difference (Whole - Original)"),
      currency = "$",
      digits = 2
    ) |>
    DT::formatStyle(
      "Cost Component",
      target = "row",
      fontWeight = DT::styleEqual("Total Cost", "bold"),
      backgroundColor = DT::styleEqual("Total Cost", "#eef5ff")
    )
}

build_cumulative_plot <- function(orig_res, whole_res, plan_title, x_mode = "days") {
  p_orig <- orig_res$plan
  p_whole <- whole_res$plan
  n <- nrow(p_orig)
  
  if (x_mode == "days") {
    x_vals <- c(0, p_orig$Cum_Days)
    x_labels <- c("0\n(Start)", paste0(p_orig$Cum_Days, "\n(", p_orig$Period, ")"))
    x_lab <- "Cumulative Working Days (Period)"
  } else {
    x_vals <- 0:n
    x_labels <- c("Start", p_orig$Period)
    x_lab <- "Period"
  }
  
  plot_df <- data.frame(
    X = rep(x_vals, 3),
    Value = c(
      c(0, p_orig$Cum_Net_Demand),
      c(0, p_orig$Cum_Production),
      c(0, p_whole$Cum_Production)
    ),
    Series = factor(
      rep(
        c(
          "Cumulative Net Demand",
          "Cumulative Production (Original)",
          "Cumulative Production (Whole Workers)"
        ),
        each = n + 1
      ),
      levels = c(
        "Cumulative Net Demand",
        "Cumulative Production (Original)",
        "Cumulative Production (Whole Workers)"
      )
    )
  )
  
  ggplot2::ggplot(plot_df, ggplot2::aes(x = X, y = Value, color = Series, linetype = Series)) +
    ggplot2::geom_line(linewidth = 1.1) +
    ggplot2::geom_point(size = 2.4) +
    ggplot2::scale_x_continuous(breaks = x_vals, labels = x_labels) +
    ggplot2::scale_color_manual(
      values = c(
        "Cumulative Net Demand" = "#1f2937",
        "Cumulative Production (Original)" = "#2563eb",
        "Cumulative Production (Whole Workers)" = "#ea580c"
      )
    ) +
    ggplot2::scale_linetype_manual(
      values = c(
        "Cumulative Net Demand" = "solid",
        "Cumulative Production (Original)" = "dashed",
        "Cumulative Production (Whole Workers)" = "dotted"
      )
    ) +
    ggplot2::labs(
      title = paste(plan_title, "- Cumulative Production vs. Cumulative Net Demand"),
      x = x_lab,
      y = "Cumulative Units",
      color = NULL,
      linetype = NULL
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      legend.position = "bottom",
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )
}

# ------------------------------------------------------------------------------
# Shiny Module UI
# ------------------------------------------------------------------------------

heuristicPlansUI <- function(id) {
  ns <- NS(id)
  
  fluidPage(
    titlePanel("Aggregate Planning: Heuristic Plans"),
    sidebarLayout(
      sidebarPanel(
        width = 3,
        
        h4("1. Demand & Calendar Data"),
        fileInput(
          ns("data_file"),
          "Upload Excel (.xlsx/.xls) or CSV (.csv)",
          accept = c(".xlsx", ".xls", ".csv")
        ),
        actionButton(
          ns("load_sample"),
          "Load Sample Data (Nahmias Ch. 3)",
          class = "btn-sm btn-default",
          style = "margin-bottom: 10px; width: 100%;"
        ),
        uiOutput(ns("col_mapping_ui")),
        
        hr(),
        h4("2. Plant Data"),
        numericInput(ns("W0"), "Starting Workforce (W0)", value = 300, min = 0, step = 1),
        numericInput(ns("I0"), "Starting Inventory (I0)", value = 500, min = 0, step = 10),
        numericInput(ns("I_end"), "Required Ending Inventory (IT)", value = 600, min = 0, step = 10),
        
        hr(),
        h4("3. Productivity (K)"),
        radioButtons(
          ns("k_mode"),
          "Productivity Input Mode",
          choices = c(
            "Enter K directly" = "direct",
            "Compute from past data" = "past"
          ),
          selected = "direct"
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'direct'", ns("k_mode")),
          numericInput(
            ns("K_direct"),
            "K (units / worker / day)",
            value = 0.14653,
            min = 0.00001,
            step = 0.01
          )
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'past'", ns("k_mode")),
          numericInput(ns("past_units"), "Past Units Produced", value = 12000, min = 1, step = 100),
          numericInput(ns("past_workers"), "Past Number of Workers", value = 300, min = 1, step = 1),
          numericInput(ns("past_days"), "Past Working Days", value = 273, min = 1, step = 1),
          div(
            style = "padding: 6px 10px; background: #eef5ff; border-radius: 4px; margin-bottom: 10px;",
            strong(textOutput(ns("k_computed_text")))
          )
        ),
        
        hr(),
        h4("4. Unit Costs ($)"),
        numericInput(ns("c_hire"), "Hiring Cost ($ / worker)", value = 500, min = 0, step = 10),
        numericInput(ns("c_fire"), "Firing Cost ($ / worker)", value = 1000, min = 0, step = 10),
        numericInput(ns("c_hold"), "Holding Cost ($ / unit / period)", value = 80, min = 0, step = 5),
        numericInput(ns("c_reg"), "Regular Time Cost ($ / unit)", value = 0, min = 0, step = 1),
        numericInput(ns("c_ot"), "Overtime Cost ($ / unit)", value = 0, min = 0, step = 1),
        numericInput(ns("c_sub"), "Subcontracting Cost ($ / unit)", value = 0, min = 0, step = 1),
        helpText(
          "Note: Standard Nahmias heuristic plans use regular-time capacity only ",
          "(overtime and subcontracting = 0). Set Regular Time Cost to 0 to treat ",
          "regular payroll as a sunk cost (Nahmias Section 3.3)."
        ),
        
        hr(),
        radioButtons(
          ns("plot_x_mode"),
          "Cumulative Plot X-Axis",
          choices = c(
            "Cumulative Working Days (Nahmias)" = "days",
            "Period Index" = "period"
          ),
          selected = "days"
        )
      ),
      
      mainPanel(
        width = 9,
        tabsetPanel(
          id = ns("heuristic_tabs"),
          
          # Tab 1: Data & Editable Period Names
          tabPanel(
            "Data & Period Names",
            br(),
            h4("Current Input Data"),
            DT::DTOutput(ns("data_preview")),
            hr(),
            h4("Edit Period Names"),
            p("Modify any period label below. Changes update all tables, mixed-plan selectors, and plots immediately."),
            uiOutput(ns("edit_periods_ui"))
          ),
          
          # Tab 2: Zero-Inventory (Chase) Plan
          tabPanel(
            "Zero-Inventory (Chase)",
            br(),
            uiOutput(ns("chase_status")),
            fluidRow(
              column(
                6,
                h4("Original Plan (Exact Workers)"),
                DT::DTOutput(ns("chase_orig_tbl"))
              ),
              column(
                6,
                h4("Whole-Worker Plan (Rounded Up)"),
                DT::DTOutput(ns("chase_whole_tbl"))
              )
            ),
            hr(),
            h4("Cost Breakdown & Comparison"),
            DT::DTOutput(ns("chase_cost_tbl")),
            hr(),
            plotOutput(ns("chase_plot"), height = "420px")
          ),
          
          # Tab 3: Constant-Workforce (Level) Plan
          tabPanel(
            "Constant-Workforce (Level)",
            br(),
            uiOutput(ns("level_status")),
            fluidRow(
              column(
                6,
                h4("Original Plan (Exact Workers)"),
                DT::DTOutput(ns("level_orig_tbl"))
              ),
              column(
                6,
                h4("Whole-Worker Plan (Rounded Up)"),
                DT::DTOutput(ns("level_whole_tbl"))
              )
            ),
            hr(),
            h4("Cost Breakdown & Comparison"),
            DT::DTOutput(ns("level_cost_tbl")),
            hr(),
            plotOutput(ns("level_plot"), height = "420px")
          ),
          
          # Tab 4: Mixed Plan
          tabPanel(
            "Mixed Plan",
            br(),
            wellPanel(
              h4("Workforce Change Periods"),
              p(
                "Period 1 always sets the initial workforce level from W0. ",
                "Select any additional periods where the workforce size is allowed to change:"
              ),
              checkboxGroupInput(
                ns("change_periods"),
                label = NULL,
                choices = NULL,
                inline = TRUE
              ),
              helpText(
                "Tip: Selecting no additional periods yields the Level Plan; ",
                "selecting all periods yields the Chase Plan."
              )
            ),
            uiOutput(ns("mixed_status")),
            fluidRow(
              column(
                6,
                h4("Original Plan (Exact Workers)"),
                DT::DTOutput(ns("mixed_orig_tbl"))
              ),
              column(
                6,
                h4("Whole-Worker Plan (Rounded Up)"),
                DT::DTOutput(ns("mixed_whole_tbl"))
              )
            ),
            hr(),
            h4("Cost Breakdown & Comparison"),
            DT::DTOutput(ns("mixed_cost_tbl")),
            hr(),
            plotOutput(ns("mixed_plot"), height = "420px")
          ),
          
          # Tab 5: Overall Plan Comparison
          tabPanel(
            "Comparison Summary",
            br(),
            h4("Total Cost Comparison Across Heuristic Plans"),
            DT::DTOutput(ns("comparison_tbl")),
            hr(),
            plotOutput(ns("comparison_plot"), height = "380px")
          )
        )
      )
    )
  )
}

# ------------------------------------------------------------------------------
# Shiny Module Server
# ------------------------------------------------------------------------------

heuristicPlansServer <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Reactive container for raw uploaded or sample dataset
    raw_df <- reactiveVal(get_default_heuristic_data())
    
    observeEvent(input$data_file, {
      req(input$data_file)
      tryCatch(
        {
          df <- read_aggregate_file(input$data_file$datapath, input$data_file$name)
          if (ncol(df) < 3) {
            showNotification(
              "The uploaded file must have at least 3 columns (Period, Demand, Working Days).",
              type = "error"
            )
            return()
          }
          raw_df(df)
          showNotification(
            paste("Loaded file:", input$data_file$name),
            type = "message"
          )
        },
        error = function(e) {
          showNotification(paste("File read error:", e$message), type = "error")
        }
      )
    })
    
    observeEvent(input$load_sample, {
      raw_df(get_default_heuristic_data())
      showNotification("Loaded Nahmias Chapter 3 sample dataset.", type = "message")
    })
    
    # Dynamic column mapping UI for uploaded files
    output$col_mapping_ui <- renderUI({
      df <- raw_df()
      req(df)
      cols <- names(df)
      if (length(cols) < 3) return(NULL)
      
      default_period <- detect_column(cols, c("period", "month", "week", "quarter", "time", "name", "donem", "ay"), 1)
      default_demand <- detect_column(cols, c("demand", "forecast", "sales", "talep"), 2)
      default_days   <- detect_column(cols, c("day", "work", "gun"), 3)
      
      tagList(
        selectInput(ns("col_period"), "Period Column", choices = cols, selected = default_period),
        selectInput(ns("col_demand"), "Demand Forecast Column", choices = cols, selected = default_demand),
        selectInput(ns("col_days"), "Working Days Column", choices = cols, selected = default_days)
      )
    })
    
    # Mapped base dataset (before inline period-name edits)
    mapped_data <- reactive({
      df <- raw_df()
      req(df, input$col_period, input$col_demand, input$col_days)
      req(
        input$col_period %in% names(df),
        input$col_demand %in% names(df),
        input$col_days %in% names(df)
      )
      
      out <- data.frame(
        Period = trimws(as.character(df[[input$col_period]])),
        Demand = parse_num_safe(df[[input$col_demand]]),
        Days   = parse_num_safe(df[[input$col_days]]),
        stringsAsFactors = FALSE
      )
      
      validate(
        need(nrow(out) >= 1, "Dataset must contain at least one period."),
        need(!any(is.na(out$Demand)) && all(out$Demand >= 0), "Demand values must be non-negative numbers."),
        need(!any(is.na(out$Days)) && all(out$Days > 0), "Working days must be positive numbers.")
      )
      
      out
    })
    
    # Render inline Period Name editor whenever base dataset changes
    output$edit_periods_ui <- renderUI({
      df <- mapped_data()
      n <- nrow(df)
      inputs <- lapply(seq_len(n), function(i) {
        column(
          width = 3,
          textInput(
            ns(paste0("period_name_", i)),
            label = paste("Period", i),
            value = df$Period[i]
          )
        )
      })
      div(
        style = "max-height: 260px; overflow-y: auto; overflow-x: hidden; padding: 6px; border: 1px solid #e5e7eb; border-radius: 4px;",
        fluidRow(inputs)
      )
    })
    
    # Final dataset with user-edited period names
    final_data <- reactive({
      df <- mapped_data()
      n <- nrow(df)
      edited_names <- vapply(seq_len(n), function(i) {
        val <- input[[paste0("period_name_", i)]]
        if (is.null(val) || !nzchar(trimws(val))) df$Period[i] else trimws(val)
      }, character(1))
      df$Period <- edited_names
      df
    })
    
    # Keep Mixed Plan change-period selector synchronized with period count & edited names
    observeEvent(final_data(), {
      df <- final_data()
      n <- nrow(df)
      if (n <= 1) {
        updateCheckboxGroupInput(session, "change_periods", choices = character(0), selected = character(0))
      } else {
        idx <- 2:n
        prev_sel <- isolate(input$change_periods)
        if (is.null(prev_sel)) {
          # Sensible default for Mixed Plan: one change near midpoint
          default_mid <- as.character(ceiling((n + 1) / 2))
          sel <- default_mid
        } else {
          sel <- intersect(prev_sel, as.character(idx))
        }
        updateCheckboxGroupInput(
          session,
          "change_periods",
          choiceNames = as.list(paste0(idx, ": ", df$Period[idx])),
          choiceValues = as.list(as.character(idx)),
          selected = sel,
          inline = TRUE
        )
      }
    }, ignoreNULL = FALSE)
    
    # Productivity K calculation
    K_val <- reactive({
      if (identical(input$k_mode, "past")) {
        validate(
          need(!is.na(input$past_units) && input$past_units > 0, "Past units produced must be > 0."),
          need(!is.na(input$past_workers) && input$past_workers > 0, "Past number of workers must be > 0."),
          need(!is.na(input$past_days) && input$past_days > 0, "Past working days must be > 0.")
        )
        input$past_units / (input$past_workers * input$past_days)
      } else {
        validate(
          need(!is.na(input$K_direct) && input$K_direct > 0, "Productivity K must be > 0.")
        )
        input$K_direct
      }
    })
    
    output$k_computed_text <- renderText({
      paste0("Computed K = ", formatC(K_val(), digits = 5, format = "f"), " units / worker / day")
    })
    
    # Validated plant & cost parameters
    params <- reactive({
      validate(
        need(!is.na(input$W0) && input$W0 >= 0, "Starting workforce (W0) must be >= 0."),
        need(!is.na(input$I0) && input$I0 >= 0, "Starting inventory (I0) must be >= 0."),
        need(!is.na(input$I_end) && input$I_end >= 0, "Ending inventory (IT) must be >= 0."),
        need(!is.na(input$c_hire) && input$c_hire >= 0, "Hiring cost must be >= 0."),
        need(!is.na(input$c_fire) && input$c_fire >= 0, "Firing cost must be >= 0."),
        need(!is.na(input$c_hold) && input$c_hold >= 0, "Holding cost must be >= 0."),
        need(!is.na(input$c_reg) && input$c_reg >= 0, "Regular time cost must be >= 0."),
        need(!is.na(input$c_ot) && input$c_ot >= 0, "Overtime cost must be >= 0."),
        need(!is.na(input$c_sub) && input$c_sub >= 0, "Subcontracting cost must be >= 0.")
      )
      list(
        K = K_val(),
        W0 = input$W0,
        I0 = input$I0,
        I_end = input$I_end,
        costs = list(
          c_hire = input$c_hire,
          c_fire = input$c_fire,
          c_hold = input$c_hold,
          c_reg  = input$c_reg,
          c_ot   = input$c_ot,
          c_sub  = input$c_sub
        )
      )
    })
    
    # Data Preview Table (including computed Net Demand & Cumulative Net Demand)
    output$data_preview <- DT::renderDT({
      df <- final_data()
      p <- params()
      net_d <- compute_net_demand(df$Demand, p$I0, p$I_end)
      preview_df <- data.frame(
        `Period` = df$Period,
        `Demand Forecast` = df$Demand,
        `Working Days` = df$Days,
        `Net Demand` = round(net_d, 2),
        `Cumulative Net Demand` = round(cumsum(net_d), 2),
        `Cumulative Working Days` = cumsum(df$Days),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      DT::datatable(preview_df, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE))
    })
    
    # --------------------------------------------------------------------------
    # Reactive Plan Solutions (Original vs. Whole Workers)
    # --------------------------------------------------------------------------
    
    chase_orig <- reactive({
      df <- final_data()
      p <- params()
      solve_heuristic_plan(df, p$K, p$W0, p$I0, p$I_end, seq_len(nrow(df)), p$costs, round_up = FALSE)
    })
    
    chase_whole <- reactive({
      df <- final_data()
      p <- params()
      solve_heuristic_plan(df, p$K, p$W0, p$I0, p$I_end, seq_len(nrow(df)), p$costs, round_up = TRUE)
    })
    
    level_orig <- reactive({
      df <- final_data()
      p <- params()
      solve_heuristic_plan(df, p$K, p$W0, p$I0, p$I_end, c(1L), p$costs, round_up = FALSE)
    })
    
    level_whole <- reactive({
      df <- final_data()
      p <- params()
      solve_heuristic_plan(df, p$K, p$W0, p$I0, p$I_end, c(1L), p$costs, round_up = TRUE)
    })
    
    mixed_change_idx <- reactive({
      sel <- suppressWarnings(as.integer(input$change_periods))
      sel <- sel[!is.na(sel)]
      sort(unique(c(1L, sel)))
    })
    
    mixed_orig <- reactive({
      df <- final_data()
      p <- params()
      solve_heuristic_plan(df, p$K, p$W0, p$I0, p$I_end, mixed_change_idx(), p$costs, round_up = FALSE)
    })
    
    mixed_whole <- reactive({
      df <- final_data()
      p <- params()
      solve_heuristic_plan(df, p$K, p$W0, p$I0, p$I_end, mixed_change_idx(), p$costs, round_up = TRUE)
    })
    
    render_status_banner <- function(orig_res) {
      if (orig_res$has_fractional) {
        div(
          class = "alert alert-info",
          strong("Fractional workers detected: "),
          "Worker counts are rounded up to whole integers on the right, with excess production carried into subsequent inventory."
        )
      } else {
        div(
          class = "alert alert-success",
          strong("Whole workers achieved: "),
          "All worker counts in the original plan are already integers; both plans are identical."
        )
      }
    }
    
    # --- Chase Outputs ---
    output$chase_status    <- renderUI({ render_status_banner(chase_orig()) })
    output$chase_orig_tbl  <- DT::renderDT({ format_plan_dt(chase_orig()$plan, digits_workers = 2) })
    output$chase_whole_tbl <- DT::renderDT({ format_plan_dt(chase_whole()$plan, digits_workers = 0) })
    output$chase_cost_tbl  <- DT::renderDT({ format_cost_comparison_dt(chase_orig()$costs, chase_whole()$costs) })
    output$chase_plot      <- renderPlot({
      build_cumulative_plot(chase_orig(), chase_whole(), "Zero-Inventory (Chase) Plan", input$plot_x_mode)
    })
    
    # --- Level Outputs ---
    output$level_status    <- renderUI({ render_status_banner(level_orig()) })
    output$level_orig_tbl  <- DT::renderDT({ format_plan_dt(level_orig()$plan, digits_workers = 2) })
    output$level_whole_tbl <- DT::renderDT({ format_plan_dt(level_whole()$plan, digits_workers = 0) })
    output$level_cost_tbl  <- DT::renderDT({ format_cost_comparison_dt(level_orig()$costs, level_whole()$costs) })
    output$level_plot      <- renderPlot({
      build_cumulative_plot(level_orig(), level_whole(), "Constant-Workforce (Level) Plan", input$plot_x_mode)
    })
    
    # --- Mixed Outputs ---
    output$mixed_status    <- renderUI({ render_status_banner(mixed_orig()) })
    output$mixed_orig_tbl  <- DT::renderDT({ format_plan_dt(mixed_orig()$plan, digits_workers = 2) })
    output$mixed_whole_tbl <- DT::renderDT({ format_plan_dt(mixed_whole()$plan, digits_workers = 0) })
    output$mixed_cost_tbl  <- DT::renderDT({ format_cost_comparison_dt(mixed_orig()$costs, mixed_whole()$costs) })
    output$mixed_plot      <- renderPlot({
      build_cumulative_plot(mixed_orig(), mixed_whole(), "Mixed Plan", input$plot_x_mode)
    })
    
    # --- Overall Comparison Outputs ---
    comparison_df <- reactive({
      co <- chase_orig()$costs
      cw <- chase_whole()$costs
      lo <- level_orig()$costs
      lw <- level_whole()$costs
      mo <- mixed_orig()$costs
      mw <- mixed_whole()$costs
      
      data.frame(
        `Plan` = c(
          "Zero-Inventory (Chase) - Original",
          "Zero-Inventory (Chase) - Whole Workers",
          "Constant-Workforce (Level) - Original",
          "Constant-Workforce (Level) - Whole Workers",
          "Mixed Plan - Original",
          "Mixed Plan - Whole Workers"
        ),
        `Hiring` = round(c(co$hiring, cw$hiring, lo$hiring, lw$hiring, mo$hiring, mw$hiring), 2),
        `Firing` = round(c(co$firing, cw$firing, lo$firing, lw$firing, mo$firing, mw$firing), 2),
        `Holding` = round(c(co$holding, cw$holding, lo$holding, lw$holding, mo$holding, mw$holding), 2),
        `Regular Time` = round(c(co$regular, cw$regular, lo$regular, lw$regular, mo$regular, mw$regular), 2),
        `Total Cost` = round(c(co$total, cw$total, lo$total, lw$total, mo$total, mw$total), 2),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    })
    
    output$comparison_tbl <- DT::renderDT({
      df <- comparison_df()
      DT::datatable(
        df,
        rownames = FALSE,
        options = list(dom = "t", paging = FALSE, scrollX = TRUE)
      ) |>
        DT::formatCurrency(
          columns = c("Hiring", "Firing", "Holding", "Regular Time", "Total Cost"),
          currency = "$",
          digits = 2
        )
    })
    
    output$comparison_plot <- renderPlot({
      df <- comparison_df()
      df$Strategy <- factor(
        rep(c("Chase", "Level", "Mixed"), each = 2),
        levels = c("Chase", "Level", "Mixed")
      )
      df$Type <- factor(
        rep(c("Original (Fractional)", "Whole Workers"), times = 3),
        levels = c("Original (Fractional)", "Whole Workers")
      )
      
      ggplot2::ggplot(df, ggplot2::aes(x = Strategy, y = `Total Cost`, fill = Type)) +
        ggplot2::geom_col(position = ggplot2::position_dodge(width = 0.7), width = 0.6) +
        ggplot2::geom_text(
          ggplot2::aes(label = paste0("$", formatC(`Total Cost`, format = "f", digits = 0, big.mark = ","))),
          position = ggplot2::position_dodge(width = 0.7),
          vjust = -0.4,
          size = 3.6
        ) +
        ggplot2::scale_fill_manual(
          values = c("Original (Fractional)" = "#2563eb", "Whole Workers" = "#ea580c")
        ) +
        ggplot2::labs(
          title = "Total Cost Comparison: Original vs. Whole-Worker Plans",
          x = "Heuristic Strategy",
          y = "Total Cost ($)",
          fill = NULL
        ) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          legend.position = "bottom",
          plot.title = ggplot2::element_text(face = "bold")
        )
    })
  })
}

