library(shiny)
library(readxl)
library(lpSolve)

linear_programming_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    # ---- Styling (CSS) ----
    tags$head(tags$style(HTML("@import url('https://fonts.googleapis.com/css2?family=Poppins:wght@400;600&display=swap');

      .lp-module {
        font-family: 'Poppins', 'Segoe UI', sans-serif; color: #26324A;
        font-size: 13px; padding-top: 28px; padding-bottom: 80px;
      }

      /* Left settings box */
      .lp-module .well {
        background: #F1F4F9; border: 1px solid #CBD5E3; border-top: 4px solid #2C3E63;
        border-radius: 10px; padding: 14px; box-shadow: none;
      }
      .lp-module .control-label { font-weight: 600; color: #2C3E63; font-size: 13px; }
      .lp-module .form-group { margin-bottom: 12px; }
      .lp-module .form-control {
        height: 32px; padding: 4px 10px; font-size: 13px;
        border-radius: 6px; border: 1px solid #CBD5E3; box-shadow: none;
      }
      .lp-module .form-control:focus { border-color: #4A6FA5; }
      .lp-module .btn-default {
        background: #2C3E63; color: #fff; border: none;
        height: 32px; padding: 4px 12px; font-size: 13px; border-radius: 6px 0 0 6px;
      }
      .lp-module .progress { height: 18px; margin-bottom: 0; }
      .lp-module .progress-bar { background-color: #E76F51; font-size: 11px; line-height: 18px; }

      /* Section titles inside the settings box */
      .lp-module .lp-section {
        font-weight: 600; font-size: 13.5px; color: #2C3E63;
        border-bottom: 2px solid #E76F51; padding-bottom: 2px;
        margin: 18px 0 10px 0; display: table;
      }

      /* Headings */
      .lp-module h3 {
        font-family: 'Poppins', sans-serif; font-weight: 600; font-size: 18px;
        color: #2C3E63; background: #F1F4F9; border-left: 4px solid #E76F51;
        padding: 8px 14px; border-radius: 6px; margin: 0 0 10px 0;
      }
      .lp-module h4 {
        font-family: 'Poppins', sans-serif; font-weight: 600; font-size: 15px;
        color: #2C3E63; margin: 18px 0 8px 0;
        display: table; border-bottom: 2px solid #E76F51; padding-bottom: 2px;
      }

      /* Tables */
      .lp-module table {
        width: auto; min-width: 360px; background: #fff; font-size: 12.5px;
        border-collapse: separate; border-spacing: 0;
      }
      .lp-module table th {
        background: #2C3E63; color: #fff; font-weight: 600; padding: 5px 12px;
        text-align: center; position: sticky; top: 0;
      }
      .lp-module table th:first-child { border-top-left-radius: 6px; }
      .lp-module table th:last-child  { border-top-right-radius: 6px; }
      .lp-module table td {
        padding: 4px 12px; text-align: center; border-top: 1px solid #E1E8F1;
      }
      .lp-module table tr:nth-child(even) td { background: #F6F8FB; }
      .lp-module table tr:hover td { background: #FCEDE8; }

      /* Scrollable table box */
      .lp-scroll {
        max-height: 320px; overflow-y: auto; overflow-x: auto; display: block;
        width: fit-content; max-width: 100%;
        border: 1px solid #CBD5E3; border-radius: 8px;
      }

      /* Plot legend */
      .lp-legend { font-size: 12px; margin: 2px 0 6px 0; color: #26324A; }
      .lp-dot {
        display: inline-block; width: 10px; height: 10px; border-radius: 50%;
        margin: 0 5px 0 16px; vertical-align: middle;
      }
      .lp-legend .lp-dot:first-child { margin-left: 0; }
      .lp-dot-square  { border-radius: 2px; }
      .lp-dot-diamond { border-radius: 2px; transform: rotate(45deg); }

      /* Plot box: keeps the plot inside its own frame so nothing overlaps */
      .lp-plot-box {
        background: #fff; border: 1px solid #CBD5E3; border-radius: 8px;
        padding: 6px; overflow: hidden; position: relative;
        width: 100%; max-width: 100%; box-sizing: border-box;
      }
      .lp-plot-box .shiny-plot-output { max-width: 100%; }
      .lp-plot-box img { display: block; max-width: 100%; }

      /* Small note */
      .lp-note { font-size: 11.5px; color: #6B7A94; margin-top: 4px; }
      .lp-note-plot { clear: both; display: block; margin-top: 12px; margin-bottom: 8px; }
      .lp-warn { font-size: 11.5px; color: #B5472B; margin: 4px 0 8px 0; }
    "))),
    
    # ---- Page layout ----
    div(class = "lp-module",
        sidebarLayout(
          sidebarPanel(width = 3,
                       
                       # ---- Data ----
                       fileInput(ns("file"), "Upload an Excel or CSV file (.xlsx, .csv)",
                                 accept = c(".xlsx", ".csv")),
                       
                       checkboxInput(ns("use_example"),
                                     "Use example data (Densepack, Nahmias Section 3.6)",
                                     value = FALSE),
                       
                       selectInput(ns("period_col"), "Period name column", choices = NULL),
                       selectInput(ns("demand_col"), "Demand forecast column", choices = NULL),
                       selectInput(ns("days_col"), "Working days column", choices = NULL),
                       
                       textInput(ns("period_names"),
                                 "Period names (comma-separated, editable)", value = ""),
                       div(class = "lp-warn", textOutput(ns("names_note"))),
                       
                       # ---- Productivity ----
                       div(class = "lp-section", "Productivity (K)"),
                       radioButtons(
                         ns("k_mode"), "How should K be obtained?",
                         choices = c("I will enter K" = "direct",
                                     "Compute K from past data" = "past")
                       ),
                       conditionalPanel(
                         condition = sprintf("input['%s'] == 'direct'", ns("k_mode")),
                         numericInput(ns("K"), "K (units per worker per day)",
                                      value = 0.14653, min = 0, step = 0.00001)
                       ),
                       conditionalPanel(
                         condition = sprintf("input['%s'] == 'past'", ns("k_mode")),
                         numericInput(ns("past_units"), "Units produced (past)",
                                      value = 245, min = 0, step = 1),
                         numericInput(ns("past_workers"), "Number of workers (past)",
                                      value = 76, min = 0, step = 1),
                         numericInput(ns("past_days"), "Working days (past)",
                                      value = 22, min = 0, step = 1)
                       ),
                       div(class = "lp-note", textOutput(ns("k_note"))),
                       
                       # ---- Model options ----
                       div(class = "lp-section", "Model options"),
                       checkboxGroupInput(
                         ns("options"), "Allowed in the LP model:",
                         choices = c("Overtime" = "overtime",
                                     "Idle time" = "idle",
                                     "Subcontracting" = "subcontract"),
                         selected = character(0)
                       ),
                       
                       # ---- Costs ----
                       div(class = "lp-section", "Costs"),
                       numericInput(ns("c_hire"), "Hiring cost (per worker)", value = 500, min = 0),
                       numericInput(ns("c_fire"), "Firing cost (per worker)", value = 1000, min = 0),
                       numericInput(ns("c_hold"), "Holding cost (per unit per period)", value = 80, min = 0),
                       numericInput(ns("c_reg"), "Regular-time cost (per unit produced)", value = 0, min = 0),
                       conditionalPanel(
                         condition = sprintf("input['%s'] && input['%s'].indexOf('overtime') > -1",
                                             ns("options"), ns("options")),
                         numericInput(ns("c_ot"), "Overtime cost (incremental, per unit)",
                                      value = 0, min = 0)
                       ),
                       conditionalPanel(
                         condition = sprintf("input['%s'] && input['%s'].indexOf('idle') > -1",
                                             ns("options"), ns("options")),
                         numericInput(ns("c_idle"), "Idle-time cost (per unit of idle production)",
                                      value = 0, min = 0)
                       ),
                       conditionalPanel(
                         condition = sprintf("input['%s'] && input['%s'].indexOf('subcontract') > -1",
                                             ns("options"), ns("options")),
                         numericInput(ns("c_sub"), "Subcontracting cost (per unit)",
                                      value = 0, min = 0)
                       ),
                       
                       # ---- Plant data ----
                       div(class = "lp-section", "Plant data"),
                       numericInput(ns("w0"), "Starting workforce", value = 300, min = 0),
                       numericInput(ns("i0"), "Starting inventory", value = 500, min = 0),
                       numericInput(ns("i_end"), "Ending inventory", value = 600, min = 0)
          ),
          
          mainPanel(width = 9,
                    h3(textOutput(ns("title"))),
                    
                    # Plot legend sits ABOVE the plot
                    div(class = "lp-legend",
                        span(class = "lp-dot", style = "background:#2C3E63;"), "Cumulative production",
                        span(class = "lp-dot lp-dot-square", style = "background:#E76F51;"), "Cumulative net demand"
                    ),
                    
                    # Plot inside its own framed box (prevents overlap with the note below)
                    div(class = "lp-plot-box",
                        plotOutput(ns("cum_plot"), height = "340px", width = "100%")
                    ),
                    div(class = "lp-note lp-note-plot", textOutput(ns("net_note"))),
                    
                    h4("Aggregate plan (LP solution)"),
                    div(class = "lp-scroll", tableOutput(ns("plan_table"))),
                    
                    h4("Cost of each item"),
                    tableOutput(ns("cost_table")),
                    
                    h4("Whole-worker plan (workers rounded up)"),
                    div(class = "lp-note", textOutput(ns("round_note"))),
                    div(class = "lp-scroll", tableOutput(ns("round_table")))
          )
        )
    )
  )
}

linear_programming_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # ---- Example data: Densepack (Nahmias, Section 3.6) ----
    example_data <- data.frame(
      Month = c("Jan", "Feb", "Mar", "Apr", "May", "Jun"),
      "Demand Forecast" = c(1280, 640, 900, 1200, 2000, 1400),
      "Working Days"    = c(20, 24, 18, 26, 22, 15),
      check.names = FALSE
    )
    
    # ---- Example data also fills in the costs and plant data of the book ----
    observeEvent(input$use_example, {
      if (isTRUE(input$use_example)) {
        updateRadioButtons(session, "k_mode", selected = "direct")
        updateNumericInput(session, "K", value = 0.14653)
        updateNumericInput(session, "past_units", value = 245)
        updateNumericInput(session, "past_workers", value = 76)
        updateNumericInput(session, "past_days", value = 22)
        updateNumericInput(session, "c_hire", value = 500)
        updateNumericInput(session, "c_fire", value = 1000)
        updateNumericInput(session, "c_hold", value = 80)
        updateNumericInput(session, "c_reg", value = 0)
        updateNumericInput(session, "c_ot", value = 0)
        updateNumericInput(session, "c_idle", value = 0)
        updateNumericInput(session, "c_sub", value = 0)
        updateNumericInput(session, "w0", value = 300)
        updateNumericInput(session, "i0", value = 500)
        updateNumericInput(session, "i_end", value = 600)
        updateCheckboxGroupInput(session, "options", selected = character(0))
      }
    })
    
    # ---- Read the example data or the uploaded file (.xlsx or .csv) ----
    data <- reactive({
      if (isTRUE(input$use_example)) {
        example_data
      } else {
        req(input$file)
        ext <- tolower(tools::file_ext(input$file$name))
        validate(need(ext %in% c("xlsx", "csv"),
                      "Please upload an .xlsx or .csv file."))
        if (ext == "csv") {
          df <- read.csv(input$file$datapath, check.names = FALSE)
          # If only one column was found, the file probably uses ";" as separator
          if (ncol(df) == 1) {
            df <- read.csv2(input$file$datapath, check.names = FALSE)
          }
          df
        } else {
          read_excel(input$file$datapath)
        }
      }
    })
    
    # ---- Fill the column lists (and guess the right columns) ----
    observeEvent(data(), {
      df   <- data()
      cols <- names(df)
      num  <- cols[sapply(df, is.numeric)]
      txt  <- setdiff(cols, num)
      
      guess <- function(pattern, choices, fallback) {
        m <- grep(pattern, choices, ignore.case = TRUE, value = TRUE)
        if (length(m) > 0) m[1] else fallback
      }
      
      dem_sel  <- guess("demand|forecast", num, if (length(num) >= 1) num[1] else NULL)
      days_sel <- guess("day", num, if (length(num) >= 2) num[2] else NULL)
      per_sel  <- guess("period|month|quarter|week|name", cols,
                        if (length(txt) >= 1) txt[1] else "")
      
      updateSelectInput(session, "period_col",
                        choices = c("(none: use P1, P2, ...)" = "", cols),
                        selected = per_sel)
      updateSelectInput(session, "demand_col", choices = num, selected = dem_sel)
      updateSelectInput(session, "days_col",   choices = num, selected = days_sel)
    })
    
    # ---- Clean data: demand, working days, default period names ----
    plan_data <- reactive({
      df <- data()
      req(input$demand_col, input$days_col,
          input$demand_col %in% names(df), input$days_col %in% names(df))
      d <- df[[input$demand_col]]
      w <- df[[input$days_col]]
      validate(need(is.numeric(d) && is.numeric(w),
                    "Demand and working days must be numeric columns."))
      keep <- !is.na(d) & !is.na(w)
      validate(need(sum(keep) >= 1, "No complete rows found."),
               need(all(d[keep] >= 0), "Demand cannot be negative."),
               need(all(w[keep] > 0), "Working days must be positive."))
      nm <- if (!is.null(input$period_col) && nzchar(input$period_col) &&
                input$period_col %in% names(df)) {
        as.character(df[[input$period_col]])[keep]
      } else {
        paste0("P", seq_len(sum(keep)))
      }
      list(demand = d[keep], days = w[keep], default_names = nm)
    })
    
    # ---- Period names: the text box is refilled whenever the data change ----
    observeEvent(plan_data()$default_names, {
      updateTextInput(session, "period_names",
                      value = paste(plan_data()$default_names, collapse = ", "))
    })
    
    names_ok <- reactive({
      nm <- trimws(strsplit(if (is.null(input$period_names)) "" else input$period_names,
                            ",")[[1]])
      length(nm) == length(plan_data()$demand) && all(nzchar(nm))
    })
    
    period_names <- reactive({
      if (names_ok()) {
        trimws(strsplit(input$period_names, ",")[[1]])
      } else {
        plan_data()$default_names
      }
    })
    
    output$names_note <- renderText({
      pd <- plan_data()
      if (names_ok()) return("")
      paste0("The number of names does not match the ", length(pd$demand),
             " periods. Default names are used.")
    })
    
    # ---- Productivity K (units per worker per day) ----
    K <- reactive({
      if (input$k_mode == "direct") {
        req(input$K)
        validate(need(input$K > 0, "K must be positive."))
        input$K
      } else {
        req(input$past_units, input$past_workers, input$past_days)
        validate(need(input$past_units > 0 && input$past_workers > 0 && input$past_days > 0,
                      "Past units, workers and working days must be positive."))
        input$past_units / (input$past_workers * input$past_days)
      }
    })
    
    output$k_note <- renderText({
      paste0("K = ", sprintf("%.5f", K()), " units per worker per day")
    })
    
    # ---- Costs and plant data ----
    costs <- reactive({
      req(input$c_hire, input$c_fire, input$c_hold, input$c_reg,
          input$c_ot, input$c_idle, input$c_sub)
      c_all <- c(input$c_hire, input$c_fire, input$c_hold, input$c_reg,
                 input$c_ot, input$c_idle, input$c_sub)
      validate(need(all(c_all >= 0), "Costs cannot be negative."))
      list(hire = input$c_hire, fire = input$c_fire, hold = input$c_hold,
           reg = input$c_reg, ot = input$c_ot, idle = input$c_idle,
           sub = input$c_sub)
    })
    
    plant <- reactive({
      req(input$w0, input$i0, input$i_end)
      validate(need(input$w0 >= 0 && input$i0 >= 0 && input$i_end >= 0,
                    "Starting workforce and inventories cannot be negative."))
      list(w0 = input$w0, i0 = input$i0, i_end = input$i_end)
    })
    
    use_ot   <- reactive("overtime"    %in% input$options)
    use_idle <- reactive("idle"        %in% input$options)
    use_sub  <- reactive("subcontract" %in% input$options)
    
    # ---- LP model (Nahmias, Section 3.5) ----
    # Variables for every period t (8 blocks of length T):
    #   1 W workers   2 H hired   3 F fired   4 P production (incl. overtime)
    #   5 I inventory 6 O overtime units   7 U idle units   8 S subcontracted
    # Minimize  sum( cH*H + cF*F + cI*I + cR*P + cO*O + cU*U + cS*S )
    #   (A) W[t] = W[t-1] + H[t] - F[t]
    #   (B) P[t] = K*n[t]*W[t] + O[t] - U[t]
    #   (C) I[t] = I[t-1] + P[t] + S[t] - D[t]
    #   (D) all variables >= 0
    #   (E) W[0] = starting workforce, I[0] = starting inventory, I[T] = ending inventory
    # Options switched off are fixed at zero (O, U or S = 0).
    solve_lp_plan <- function(D, days, K, cost, w0, i0, i_end,
                              ot_on, idle_on, sub_on) {
      T  <- length(D)
      nv <- 8 * T
      ix <- function(type, t) (type - 1) * T + t
      
      obj <- numeric(nv)
      obj[ix(2, 1:T)] <- cost$hire
      obj[ix(3, 1:T)] <- cost$fire
      obj[ix(4, 1:T)] <- cost$reg
      obj[ix(5, 1:T)] <- cost$hold
      obj[ix(6, 1:T)] <- cost$ot
      obj[ix(7, 1:T)] <- cost$idle
      obj[ix(8, 1:T)] <- cost$sub
      
      A <- matrix(0, nrow = 0, ncol = nv)
      dirs <- character(0)
      rhs  <- numeric(0)
      add <- function(idx, val, dir, r) {
        row <- numeric(nv)
        row[idx] <- val
        A    <<- rbind(A, row)
        dirs <<- c(dirs, dir)
        rhs  <<- c(rhs, r)
      }
      
      for (t in 1:T) {
        # (A) Conservation of workforce
        idx <- c(ix(1, t), ix(2, t), ix(3, t))
        val <- c(1, -1, 1)
        if (t > 1) { idx <- c(idx, ix(1, t - 1)); val <- c(val, -1) }
        add(idx, val, "=", if (t == 1) w0 else 0)
        
        # (B) Production and workforce:  P - K*n*W - O + U = 0
        add(c(ix(4, t), ix(1, t), ix(6, t), ix(7, t)),
            c(1, -K * days[t], -1, 1), "=", 0)
        
        # (C) Conservation of units:  I[t] - I[t-1] - P[t] - S[t] = -D[t]
        idx <- c(ix(5, t), ix(4, t), ix(8, t))
        val <- c(1, -1, -1)
        if (t > 1) { idx <- c(idx, ix(5, t - 1)); val <- c(val, -1) }
        add(idx, val, "=", -D[t] + if (t == 1) i0 else 0)
        
        # Options that are not allowed are fixed at zero
        if (!ot_on)   add(ix(6, t), 1, "=", 0)
        if (!idle_on) add(ix(7, t), 1, "=", 0)
        if (!sub_on)  add(ix(8, t), 1, "=", 0)
      }
      
      # (E) Ending inventory
      add(ix(5, T), 1, "=", i_end)
      
      res <- lp("min", obj, A, dirs, rhs)
      if (res$status != 0) return(NULL)
      
      get <- function(type) {
        x <- res$solution[ix(type, 1:T)]
        x[abs(x) < 1e-7] <- 0
        round(x, 6)
      }
      data.frame(W = get(1), H = get(2), F = get(3), P = get(4),
                 I = get(5), O = get(6), U = get(7), S = get(8))
    }
    
    # ---- Cost of each item for a given plan ----
    plan_costs <- function(p, cost) {
      c("Hiring"             = sum(p$H) * cost$hire,
        "Firing"             = sum(p$F) * cost$fire,
        "Holding"            = sum(p$I) * cost$hold,
        "Regular production" = sum(p$P) * cost$reg,
        "Overtime"           = sum(p$O) * cost$ot,
        "Idle time"          = sum(p$U) * cost$idle,
        "Subcontracting"     = sum(p$S) * cost$sub)
    }
    
    # ---- Rounding rule (Nahmias, Section 3.5) ----
    # 1) round every W[t] UP to the next whole worker
    # 2) recompute hired, fired and production: P = K*n*W + O - U
    #    (overtime, idle and subcontracting stay as in the LP plan)
    # 3) production is taken in whole units (rounded down), as in Table 3-6;
    #    if that would make the inventory too low, the unrounded value is kept
    # 4) inventory is recomputed from the new production
    round_plan <- function(p, w0, K, days, d, i0, i_end) {
      Wr   <- ceiling(p$W - 1e-6)
      prev <- c(w0, Wr[-length(Wr)])
      inv  <- function(P) i0 + cumsum(P + p$S - d)
      
      P_raw <- K * days * Wr + p$O - p$U
      P     <- floor(P_raw + 1e-6)
      I     <- inv(P)
      if (any(I < -1e-6) || I[length(I)] < i_end - 1e-6) {
        P <- P_raw
        I <- inv(P)
      }
      I[abs(I) < 1e-7] <- 0
      
      data.frame(W = Wr,
                 H = pmax(Wr - prev, 0),
                 F = pmax(prev - Wr, 0),
                 P = P, I = I, O = p$O, U = p$U, S = p$S)
    }
    
    # ---- Solve once, reuse everywhere ----
    solution <- reactive({
      pd <- plan_data()
      pl <- plant()
      sol <- solve_lp_plan(pd$demand, pd$days, K(), costs(),
                           pl$w0, pl$i0, pl$i_end,
                           use_ot(), use_idle(), use_sub())
      validate(need(!is.null(sol),
                    paste0("No feasible plan. Check the starting and ending inventory ",
                           "against the total demand, or allow more options.")))
      sol
    })
    
    is_fractional <- reactive({
      any(abs(solution()$W - round(solution()$W)) > 1e-6)
    })
    
    solution_whole <- reactive({
      pd <- plan_data()
      pl <- plant()
      round_plan(solution(), pl$w0, K(), pd$days, pd$demand, pl$i0, pl$i_end)
    })
    
    # ---- Table of one plan ----
    plan_table_df <- function(p, nm) {
      out <- data.frame(
        "Period"         = nm,
        "Workers"        = p$W,
        "Hired"          = p$H,
        "Fired"          = p$F,
        "Production (P)" = p$P,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      if (use_ot())   out[["Overtime (O)"]]      <- p$O
      if (use_idle()) out[["Idle (U)"]]          <- p$U
      if (use_sub())  out[["Subcontracted (S)"]] <- p$S
      out[["Inventory"]] <- p$I
      out
    }
    
    fmt_money <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")
    
    # ---- Title at the top ----
    output$title <- renderText({
      tot <- sum(plan_costs(solution(), costs()))
      paste0("Linear programming plan \u2014 total cost: ", fmt_money(tot))
    })
    
    # ---- Net demand ----
    # = demand, minus the starting inventory (first period)
    # and plus the required ending inventory (last period).
    net_demand <- reactive({
      pd <- plan_data()
      pl <- plant()
      nd <- pd$demand
      nd[1] <- nd[1] - pl$i0
      nd[length(nd)] <- nd[length(nd)] + pl$i_end
      nd
    })
    
    # ---- Cumulative production vs cumulative net demand ----
    output$cum_plot <- renderPlot({
      p   <- solution()
      nm  <- period_names()
      n   <- length(nm)
      cp  <- cumsum(p$P + p$S)
      cnd <- cumsum(net_demand())
      
      par(bg = "#FFFFFF",
          mar = c(if (n > 8) 7 else 5, 4.5, 3, 1.5),
          cex.main = 1, cex.lab = 0.9, cex.axis = 0.85)
      
      # Empty frame first, so both lines are drawn on top of the grid
      plot(1:n, cp, type = "n",
           ylim = range(c(cp, cnd)), xaxt = "n",
           xlab = "", ylab = "Cumulative units",
           main = "Cumulative production vs. cumulative net demand")
      axis(1, at = 1:n, labels = nm, las = if (n > 8) 2 else 1)
      mtext("Period", side = 1, line = if (n > 8) 5.5 else 3, cex = 0.9)
      grid(col = "#E1E8F1")
      
      # Net demand: thicker line underneath, so it stays visible
      # even when it coincides with cumulative production
      lines(1:n, cnd, type = "o", pch = 15, cex = 1.1, lwd = 4, col = "#E76F51")
      # Cumulative production: thinner line on top
      lines(1:n, cp, type = "o", pch = 16, cex = 0.8, lwd = 1.8, col = "#2C3E63")
    }, res = 96)
    
    output$net_note <- renderText({
      paste0("Net demand = demand \u2212 starting inventory (first period) + ending ",
             "inventory (last period). Cumulative production includes subcontracted units.")
    })
    
    # ---- Plan table ----
    output$plan_table <- renderTable({
      plan_table_df(solution(), period_names())
    }, digits = 2)
    
    # ---- Cost table (LP plan, and the whole-worker plan when needed) ----
    output$cost_table <- renderTable({
      cost <- costs()
      c_lp <- plan_costs(solution(), cost)
      frac <- is_fractional()
      c_wh <- if (frac) plan_costs(solution_whole(), cost) else NULL
      
      keep <- rep(TRUE, length(c_lp))
      names(keep) <- names(c_lp)
      keep["Overtime"]       <- use_ot()
      keep["Idle time"]      <- use_idle()
      keep["Subcontracting"] <- use_sub()
      
      out <- data.frame(
        "Item"    = c(names(c_lp)[keep], "Total cost"),
        "LP plan" = fmt_money(c(c_lp[keep], sum(c_lp))),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      if (frac) {
        out[["Whole-worker plan"]] <- fmt_money(c(c_wh[keep], sum(c_wh)))
      }
      out
    })
    
    # ---- Whole-worker plan ----
    output$round_note <- renderText({
      if (!is_fractional()) {
        "The LP solution already has whole numbers of workers, so no rounding is needed."
      } else {
        paste0("Rule: round every W up to the next whole worker, then recompute hired, ",
               "fired and production (P = K \u00D7 n \u00D7 W + O \u2212 U, in whole units). ",
               "Always feasible, but rarely exactly optimal.")
      }
    })
    
    output$round_table <- renderTable({
      req(is_fractional())
      plan_table_df(solution_whole(), period_names())
    }, digits = 2)
    
  })
}
