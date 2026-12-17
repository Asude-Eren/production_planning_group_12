# R/facility location/single_facility_minisum.R
# Facility Location: Single New Facility Minisum
#   1) Rectilinear minisum via the Weighted Median Rule
#   2) Euclidean minisum via the Iterative (Weiszfeld) Method starting from Gravity

library(shiny)
library(ggplot2)
library(readxl)

# ==============================================================================
# HELPER FUNCTIONS: EXAMPLES, FILE READER, WEIGHTED MEDIAN, & WEISZFELD METHOD
# ==============================================================================

get_sfm_example_1 <- function() {
  # 5 Cities example (two suppliers and three markets)
  data.frame(
    Point = c("Cincinnati", "Dayton", "Cleveland", "Toledo", "Lima"),
    X = c(11, 6, 14, 9, 13),
    Y = c(6, 10, 12, 12, 8),
    Weight = c(15, 20, 30, 25, 40),
    stringsAsFactors = FALSE
  )
}

get_sfm_example_2 <- function() {
  # 8 Customers example (power generators)
  data.frame(
    Point = c(
      "Three Rivers, MI", "Fort Wayne, IN", "Columbus, OH", "Ashland, KY",
      "Kingsport, TN", "Akron, OH", "Wheeling, WV", "Roanoke, VA"
    ),
    X = c(7, 8, 11, 11, 12, 13, 14, 15),
    Y = c(13, 12, 10, 7, 4, 11, 10, 5),
    Weight = c(5, 92, 70, 35, 9, 227, 16, 153),
    stringsAsFactors = FALSE
  )
}

read_sfm_file <- function(file_input) {
  req(file_input)
  ext <- tolower(tools::file_ext(file_input$datapath))
  if (ext %in% c("xlsx", "xls")) {
    as.data.frame(readxl::read_excel(file_input$datapath))
  } else {
    read.csv(file_input$datapath, stringsAsFactors = FALSE)
  }
}

# Weighted median for a single coordinate axis
solve_weighted_median <- function(pts, coord_col = "X") {
  df <- pts[order(pts[[coord_col]]), , drop = FALSE]
  df$CumWeight <- cumsum(df$Weight)
  total_w <- sum(df$Weight)
  half_w <- total_w / 2
  
  # First index where cumulative weight >= total_w / 2
  idx <- which(df$CumWeight >= half_w - 1e-12)[1]
  opt_val <- df[[coord_col]][idx]
  
  # Check if exact tie gives an optimal interval
  is_interval <- (abs(df$CumWeight[idx] - half_w) < 1e-12) && (idx < nrow(df))
  opt_high <- if (is_interval) df[[coord_col]][idx + 1] else opt_val
  
  df$CumShare <- (df$CumWeight / total_w) * 100
  df$Selected <- ""
  df$Selected[idx] <- if (is_interval) "<-- median (tie lower)" else "<-- median"
  if (is_interval) df$Selected[idx + 1] <- "<-- median (tie upper)"
  
  list(
    table = df,
    total_w = total_w,
    half_w = half_w,
    opt_val = opt_val,
    opt_high = opt_high,
    is_interval = is_interval,
    median_idx = idx
  )
}

# Weiszfeld iterative method for Euclidean minisum
solve_weiszfeld <- function(pts, tol = 1e-5, max_iter = 100) {
  x_i <- pts$X
  y_i <- pts$Y
  w_i <- pts$Weight
  total_w <- sum(w_i)
  
  # Iteration 0: Gravity (Centre of Gravity) starting solution
  xk <- sum(w_i * x_i) / total_w
  yk <- sum(w_i * y_i) / total_w
  
  # Record helper
  calc_obj <- function(x, y) sum(w_i * sqrt((x - x_i)^2 + (y - y_i)^2))
  
  iter_rows <- list()
  iter_rows[[1]] <- data.frame(
    Iteration = 0L,
    X = xk,
    Y = yk,
    Total_Cost = calc_obj(xk, yk),
    Step_Change = NA_real_,
    stringsAsFactors = FALSE
  )
  
  eps <- 1e-9
  converged <- FALSE
  hit_existing <- FALSE
  
  for (k in seq_len(max_iter)) {
    d <- sqrt((xk - x_i)^2 + (yk - y_i)^2)
    
    # Safeguard against dividing by zero if iterate lands on an existing point
    zero_idx <- which(d < eps)
    if (length(zero_idx) > 0) {
      d_safe <- pmax(d, eps)
      hit_existing <- TRUE
      # Check optimality condition at existing point j
      j <- zero_idx[1]
      other <- setdiff(seq_along(x_i), j)
      if (length(other) > 0) {
        rx <- sum(w_i[other] * (x_i[j] - x_i[other]) / d_safe[other])
        ry <- sum(w_i[other] * (y_i[j] - y_i[other]) / d_safe[other])
        r_norm <- sqrt(rx^2 + ry^2)
        if (r_norm <= w_i[j] + 1e-12) {
          converged <- TRUE
          break
        }
      } else {
        converged <- TRUE
        break
      }
      g <- w_i / d_safe
    } else {
      g <- w_i / d
    }
    
    x_next <- sum(g * x_i) / sum(g)
    y_next <- sum(g * y_i) / sum(g)
    step <- sqrt((x_next - xk)^2 + (y_next - yk)^2)
    
    iter_rows[[length(iter_rows) + 1]] <- data.frame(
      Iteration = as.integer(k),
      X = x_next,
      Y = y_next,
      Total_Cost = calc_obj(x_next, y_next),
      Step_Change = step,
      stringsAsFactors = FALSE
    )
    
    xk <- x_next
    yk <- y_next
    
    if (step < tol) {
      converged <- TRUE
      break
    }
  }
  
  history <- do.call(rbind, iter_rows)
  list(
    history = history,
    start_x = history$X[1],
    start_y = history$Y[1],
    start_cost = history$Total_Cost[1],
    opt_x = xk,
    opt_y = yk,
    opt_cost = tail(history$Total_Cost, 1),
    n_iter = nrow(history) - 1L,
    converged = converged,
    hit_existing = hit_existing
  )
}

# ==============================================================================
# MODULE UI
# ==============================================================================

single_facility_minisum_ui <- function(id) {
  ns <- NS(id)
  
  local_css <- sprintf("
    #%1$s .sfm-callout {
      background: #FFFFFF;
      border: 1px solid #C9D1E0;
      border-left: 4px solid #E06D53;
      padding: 12px 16px;
      margin-bottom: 14px;
      border-radius: 2px;
      color: #17284B;
      font-weight: 600;
      font-size: 1.02rem;
    }
    #%1$s .sfm-sec-hdr {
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
    #%1$s table.table tbody tr.sfm-highlight {
      font-weight: 600;
      background-color: #F4F6FA;
    }
    #%1$s .sidebar-subhdr {
      color: #17284B;
      font-weight: 600;
      font-size: 0.92rem;
      display: inline-block;
      border-bottom: 2px solid #E06D53;
      padding-bottom: 2px;
      margin-top: 6px;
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
          "Data source",
          choices = c(
            "Example data (5 cities)" = "ex1",
            "Example data (8 customers)" = "ex2",
            "Enter manually" = "manual",
            "Upload a file (.xlsx, .csv)" = "upload"
          ),
          selected = "ex2"
        ),
        
        conditionalPanel(
          condition = sprintf("input['%s'] == 'upload'", ns("data_source")),
          fileInput(ns("file_pts"), "Upload Existing Points (.xlsx, .csv)", accept = c(".csv", ".xlsx", ".xls")),
          selectInput(ns("col_name"), "Point Name Column:", choices = "Point"),
          selectInput(ns("col_x"), "X Coordinate Column:", choices = "X"),
          selectInput(ns("col_y"), "Y Coordinate Column:", choices = "Y"),
          selectInput(ns("col_w"), "Weight / Load (w_i) Column:", choices = "Weight")
        ),
        
        div(class = "sidebar-subhdr", "Weiszfeld settings"),
        numericInput(ns("tol"), "Convergence tolerance", value = 0.0001, min = 1e-8, max = 1, step = 0.0001),
        numericInput(ns("max_iter"), "Maximum iterations", value = 50, min = 1, max = 500, step = 1),
        p(
          class = "text-muted",
          style = "font-size: 0.84rem; margin-top: 8px;",
          "Rectilinear minisum uses the weighted median rule (first coordinate with cumulative weight >= W/2). Euclidean minisum iterates from the gravity solution (x0, y0)."
        )
      ),
      
      mainPanel(
        width = 9,
        uiOutput(ns("top_callout")),
        
        tabsetPanel(
          id = ns("tabs"),
          
          # TAB 1: RECTILINEAR WEIGHTED MEDIAN
          tabPanel(
            "Rectilinear (Weighted Median)",
            br(),
            uiOutput(ns("rect_summary_text")),
            fluidRow(
              column(
                6,
                div(class = "sfm-sec-hdr", "Sorted X coordinates & cumulative weights"),
                div(style = "overflow-x: auto;", tableOutput(ns("x_median_tbl")))
              ),
              column(
                6,
                div(class = "sfm-sec-hdr", "Sorted Y coordinates & cumulative weights"),
                div(style = "overflow-x: auto;", tableOutput(ns("y_median_tbl")))
              )
            ),
            div(class = "sfm-sec-hdr", "Rectilinear distance breakdown at optimum"),
            div(style = "overflow-x: auto;", tableOutput(ns("rect_cost_tbl")))
          ),
          
          # TAB 2: EUCLIDEAN WEISZFELD METHOD
          tabPanel(
            "Euclidean (Weiszfeld Iterations)",
            br(),
            uiOutput(ns("euc_summary_text")),
            div(class = "sfm-sec-hdr", "Summary comparison: Gravity start vs. Weiszfeld optimum"),
            div(style = "overflow-x: auto;", tableOutput(ns("euc_compare_tbl"))),
            div(class = "sfm-sec-hdr", "Weiszfeld iteration table"),
            div(style = "overflow-x: auto;", tableOutput(ns("weiszfeld_tbl")))
          ),
          
          # TAB 3: MAP & CONVERGENCE PLOTS
          tabPanel(
            "Map & Convergence",
            br(),
            div(class = "sfm-sec-hdr", "Facility locations, optimal points, and Weiszfeld path"),
            plotOutput(ns("sfm_map"), height = "420px"),
            br(),
            div(class = "sfm-sec-hdr", "Weiszfeld convergence (total weighted Euclidean distance)"),
            plotOutput(ns("conv_plot"), height = "300px")
          ),
          
          # TAB 4: EDIT EXISTING POINTS
          tabPanel(
            "Edit Data",
            br(),
            div(class = "sfm-sec-hdr", "Existing facilities & weights"),
            p(class = "text-muted", "Edit names, coordinates, or weights directly below, or add/remove rows."),
            uiOutput(ns("pts_editor_ui")),
            fluidRow(
              column(3, actionButton(ns("add_pt"), "+ Add Point", class = "btn-outline-primary btn-sm")),
              column(3, actionButton(ns("rem_pt"), "- Remove Last Point", class = "btn-outline-secondary btn-sm"))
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

single_facility_minisum_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    rv <- reactiveValues(
      pts_df = get_sfm_example_2()
    )
    
    # Switch between Example 1, Example 2, Manual, Upload
    observeEvent(input$data_source, {
      if (input$data_source == "ex1") {
        rv$pts_df <- get_sfm_example_1()
      } else if (input$data_source == "ex2") {
        rv$pts_df <- get_sfm_example_2()
      } else if (input$data_source == "manual") {
        updateTabsetPanel(session, "tabs", selected = "Edit Data")
      }
    }, ignoreInit = TRUE)
    
    # File Upload Handler
    observeEvent(input$file_pts, {
      df <- read_sfm_file(input$file_pts)
      req(nrow(df) >= 1)
      cols <- names(df)
      num_cols <- cols[sapply(df, is.numeric)]
      
      name_guess <- cols[grep("name|city|point|cust|fac|loc", cols, ignore.case = TRUE)][1]
      if (is.na(name_guess)) name_guess <- cols[1]
      
      x_guess <- num_cols[grep("^x$|^a$|coord.*x|lon", num_cols, ignore.case = TRUE)][1]
      if (is.na(x_guess)) x_guess <- num_cols[min(1, length(num_cols))]
      
      y_guess <- num_cols[grep("^y$|^b$|coord.*y|lat", num_cols, ignore.case = TRUE)][1]
      if (is.na(y_guess)) y_guess <- num_cols[min(2, length(num_cols))]
      
      w_guess <- num_cols[grep("weight|load|trip|^w$|^l$|ton|vol", num_cols, ignore.case = TRUE)][1]
      if (is.na(w_guess)) w_guess <- num_cols[min(3, length(num_cols))]
      
      updateSelectInput(session, "col_name", choices = cols, selected = name_guess)
      updateSelectInput(session, "col_x", choices = num_cols, selected = x_guess)
      updateSelectInput(session, "col_y", choices = num_cols, selected = y_guess)
      updateSelectInput(session, "col_w", choices = num_cols, selected = w_guess)
      
      rv$pts_df <- data.frame(
        Point = as.character(df[[name_guess]]),
        X = as.numeric(df[[x_guess]]),
        Y = as.numeric(df[[y_guess]]),
        Weight = as.numeric(df[[w_guess]]),
        stringsAsFactors = FALSE
      )
    })
    
    observeEvent(list(input$col_name, input$col_x, input$col_y, input$col_w), {
      req(input$data_source == "upload", input$file_pts)
      df <- read_sfm_file(input$file_pts)
      req(input$col_name %in% names(df), input$col_x %in% names(df),
          input$col_y %in% names(df), input$col_w %in% names(df))
      rv$pts_df <- data.frame(
        Point = as.character(df[[input$col_name]]),
        X = as.numeric(df[[input$col_x]]),
        Y = as.numeric(df[[input$col_y]]),
        Weight = as.numeric(df[[input$col_w]]),
        stringsAsFactors = FALSE
      )
    }, ignoreInit = TRUE)
    
    # Add / Remove Points
    observeEvent(input$add_pt, {
      cur <- current_pts()
      rv$pts_df <- rbind(
        cur,
        data.frame(Point = paste0("Point ", nrow(cur) + 1), X = 0, Y = 0, Weight = 10, stringsAsFactors = FALSE)
      )
    })
    
    observeEvent(input$rem_pt, {
      cur <- current_pts()
      if (nrow(cur) > 1) rv$pts_df <- cur[-nrow(cur), , drop = FALSE]
    })
    
    # Dynamic Editor UI
    output$pts_editor_ui <- renderUI({
      df <- rv$pts_df
      rows_ui <- lapply(seq_len(nrow(df)), function(i) {
        fluidRow(
          column(4, textInput(ns(paste0("pt_name_", i)), if (i == 1) "Point" else NULL, value = df$Point[i])),
          column(2, numericInput(ns(paste0("pt_x_", i)), if (i == 1) "X" else NULL, value = df$X[i])),
          column(2, numericInput(ns(paste0("pt_y_", i)), if (i == 1) "Y" else NULL, value = df$Y[i])),
          column(4, numericInput(ns(paste0("pt_w_", i)), if (i == 1) "Weight (w_i)" else NULL, value = df$Weight[i], min = 0))
        )
      })
      do.call(tagList, rows_ui)
    })
    
    current_pts <- reactive({
      df <- rv$pts_df
      n <- nrow(df)
      res <- lapply(seq_len(n), function(i) {
        nm <- input[[paste0("pt_name_", i)]]
        xv <- input[[paste0("pt_x_", i)]]
        yv <- input[[paste0("pt_y_", i)]]
        wv <- input[[paste0("pt_w_", i)]]
        data.frame(
          Point = if (!is.null(nm) && nzchar(trimws(nm))) trimws(nm) else df$Point[i],
          X = if (!is.null(xv) && !is.na(xv)) as.numeric(xv) else df$X[i],
          Y = if (!is.null(yv) && !is.na(yv)) as.numeric(yv) else df$Y[i],
          Weight = if (!is.null(wv) && !is.na(wv)) as.numeric(wv) else df$Weight[i],
          stringsAsFactors = FALSE
        )
      })
      do.call(rbind, res)
    })
    
    # Core Computations
    rect_res <- reactive({
      pts <- current_pts()
      req(nrow(pts) >= 1, sum(pts$Weight) > 0)
      mx <- solve_weighted_median(pts, "X")
      my <- solve_weighted_median(pts, "Y")
      
      dx <- abs(pts$X - mx$opt_val)
      dy <- abs(pts$Y - my$opt_val)
      d_rect <- dx + dy
      w_cost <- pts$Weight * d_rect
      
      list(
        pts = pts,
        mx = mx,
        my = my,
        dx = dx,
        dy = dy,
        d_rect = d_rect,
        w_cost = w_cost,
        total_cost = sum(w_cost)
      )
    })
    
    euc_res <- reactive({
      pts <- current_pts()
      req(nrow(pts) >= 1, sum(pts$Weight) > 0)
      tol <- if (!is.null(input$tol) && !is.na(input$tol) && input$tol > 0) input$tol else 1e-4
      max_it <- if (!is.null(input$max_iter) && !is.na(input$max_iter) && input$max_iter >= 1) as.integer(input$max_iter) else 50L
      solve_weiszfeld(pts, tol = tol, max_iter = max_it)
    })
    
    # TOP CALLOUT CARD
    output$top_callout <- renderUI({
      r <- rect_res()
      e <- euc_res()
      
      tagList(
        div(
          class = "sfm-callout",
          sprintf(
            "Single facility minisum - Rectilinear: (%.2f, %.2f) [Z = %.2f] | Euclidean (Weiszfeld): (%.4f, %.4f) [Z = %.2f]",
            r$mx$opt_val, r$my$opt_val, r$total_cost,
            e$opt_x, e$opt_y, e$opt_cost
          )
        ),
        p(
          class = "text-muted",
          style = "font-size: 0.88rem; margin-top: -8px; margin-bottom: 10px;",
          sprintf(
            "Total weight W = %.2f | Half weight W/2 = %.2f | Weiszfeld iterations = %d (%s)",
            r$mx$total_w, r$mx$half_w, e$n_iter,
            if (e$converged) "converged" else "max iterations reached"
          )
        )
      )
    })
    
    # TAB 1: RECTILINEAR WEIGHTED MEDIAN
    output$rect_summary_text <- renderUI({
      r <- rect_res()
      x_lbl <- if (r$mx$is_interval) sprintf("[%.2f, %.2f]", r$mx$opt_val, r$mx$opt_high) else sprintf("%.2f", r$mx$opt_val)
      y_lbl <- if (r$my$is_interval) sprintf("[%.2f, %.2f]", r$my$opt_val, r$my$opt_high) else sprintf("%.2f", r$my$opt_val)
      p(
        class = "text-muted",
        sprintf(
          "Weighted median rule selects the first coordinate where cumulative weight reaches at least W/2 = %.2f. Optimal x* = %s, optimal y* = %s, total rectilinear weighted distance = %.2f.",
          r$mx$half_w, x_lbl, y_lbl, r$total_cost
        )
      )
    })
    
    output$x_median_tbl <- renderTable({
      df <- rect_res()$mx$table
      data.frame(
        Point = df$Point,
        X = sprintf("%.2f", df$X),
        Weight = sprintf("%.2f", df$Weight),
        `Cum. weight` = sprintf("%.2f", df$CumWeight),
        `Cum. %` = sprintf("%.1f%%", df$CumShare),
        Median = df$Selected,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    output$y_median_tbl <- renderTable({
      df <- rect_res()$my$table
      data.frame(
        Point = df$Point,
        Y = sprintf("%.2f", df$Y),
        Weight = sprintf("%.2f", df$Weight),
        `Cum. weight` = sprintf("%.2f", df$CumWeight),
        `Cum. %` = sprintf("%.1f%%", df$CumShare),
        Median = df$Selected,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    output$rect_cost_tbl <- renderTable({
      r <- rect_res()
      pts <- r$pts
      df <- data.frame(
        Point = pts$Point,
        X = sprintf("%.2f", pts$X),
        Y = sprintf("%.2f", pts$Y),
        Weight = sprintf("%.2f", pts$Weight),
        `|x* - x_i|` = sprintf("%.2f", r$dx),
        `|y* - y_i|` = sprintf("%.2f", r$dy),
        `d_rect` = sprintf("%.2f", r$d_rect),
        `w_i * d_rect` = sprintf("%.2f", r$w_cost),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      tot <- data.frame(
        Point = "Total",
        X = sprintf("x* = %.2f", r$mx$opt_val),
        Y = sprintf("y* = %.2f", r$my$opt_val),
        Weight = sprintf("%.2f", sum(pts$Weight)),
        `|x* - x_i|` = "",
        `|y* - y_i|` = "",
        `d_rect` = "",
        `w_i * d_rect` = sprintf("%.2f", r$total_cost),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      rbind(df, tot)
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # TAB 2: EUCLIDEAN WEISZFELD METHOD
    output$euc_summary_text <- renderUI({
      e <- euc_res()
      note <- if (e$hit_existing) " Note: an iterate landed near an existing facility and was handled safely." else ""
      p(
        class = "text-muted",
        sprintf(
          "Started from the gravity solution (%.4f, %.4f) with Euclidean distance Z = %.2f. After %d iteration(s), Weiszfeld reached (%.4f, %.4f) with Z = %.2f (improvement = %.2f).%s",
          e$start_x, e$start_y, e$start_cost, e$n_iter, e$opt_x, e$opt_y, e$opt_cost, e$start_cost - e$opt_cost, note
        )
      )
    })
    
    output$euc_compare_tbl <- renderTable({
      e <- euc_res()
      data.frame(
        Solution = c("Gravity start (Iteration 0)", sprintf("Weiszfeld optimum (Iteration %d)", e$n_iter)),
        X = sprintf("%.4f", c(e$start_x, e$opt_x)),
        Y = sprintf("%.4f", c(e$start_y, e$opt_y)),
        `Total weighted Euclidean distance (Z)` = sprintf("%.4f", c(e$start_cost, e$opt_cost)),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    output$weiszfeld_tbl <- renderTable({
      h <- euc_res()$history
      data.frame(
        Iteration = h$Iteration,
        `x^(k)` = sprintf("%.5f", h$X),
        `y^(k)` = sprintf("%.5f", h$Y),
        `Total cost Z_E` = sprintf("%.4f", h$Total_Cost),
        `Step change` = ifelse(is.na(h$Step_Change), "-", sprintf("%.6f", h$Step_Change)),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # TAB 3: MAP & CONVERGENCE PLOTS
    output$sfm_map <- renderPlot({
      pts <- current_pts()
      r <- rect_res()
      e <- euc_res()
      h <- e$history
      
      sols <- data.frame(
        Label = c("Gravity start", "Rectilinear (median)", "Euclidean (Weiszfeld)"),
        X = c(e$start_x, r$mx$opt_val, e$opt_x),
        Y = c(e$start_y, r$my$opt_val, e$opt_y),
        stringsAsFactors = FALSE
      )
      
      ggplot() +
        geom_point(data = pts, aes(x = X, y = Y, size = Weight), color = "#17284B", alpha = 0.85) +
        geom_text(
          data = pts,
          aes(x = X, y = Y, label = sprintf("%s\n(%.1f, %.1f), w=%g", Point, X, Y, Weight)),
          vjust = -1.1, size = 3.3, color = "#1B2433"
        ) +
        geom_path(data = h, aes(x = X, y = Y), color = "#E06D53", linewidth = 0.9, linetype = "dashed") +
        geom_point(data = sols, aes(x = X, y = Y, color = Label, shape = Label), size = 5.5) +
        scale_color_manual(
          values = c(
            "Gravity start" = "#CBB88A",
            "Rectilinear (median)" = "#5B7A9D",
            "Euclidean (Weiszfeld)" = "#E06D53"
          ),
          name = "Solutions"
        ) +
        scale_shape_manual(
          values = c(
            "Gravity start" = 15,
            "Rectilinear (median)" = 17,
            "Euclidean (Weiszfeld)" = 18
          ),
          name = "Solutions"
        ) +
        scale_size_continuous(range = c(4, 11), name = "Weight (w_i)") +
        expand_limits(
          x = c(min(pts$X, sols$X) - 1.5, max(pts$X, sols$X) + 1.5),
          y = c(min(pts$Y, sols$Y) - 1.5, max(pts$Y, sols$Y) + 2.0)
        ) +
        labs(
          title = "Existing facilities, gravity start, and minisum optimal locations",
          x = "X coordinate",
          y = "Y coordinate"
        ) +
        theme_minimal(base_size = 12) +
        theme(
          plot.title = element_text(color = "#17284B", face = "bold", hjust = 0.5),
          legend.position = "right",
          panel.grid.minor = element_blank()
        )
    })
    
    output$conv_plot <- renderPlot({
      h <- euc_res()$history
      ggplot(h, aes(x = Iteration, y = Total_Cost)) +
        geom_line(color = "#17284B", linewidth = 1.0) +
        geom_point(color = "#E06D53", size = 3.0) +
        labs(
          title = "Total weighted Euclidean distance by iteration",
          x = "Iteration (k)",
          y = "Total cost Z_E"
        ) +
        theme_minimal(base_size = 12) +
        theme(
          plot.title = element_text(color = "#17284B", face = "bold", hjust = 0.5),
          panel.grid.minor = element_blank()
        )
    })
  })
}
