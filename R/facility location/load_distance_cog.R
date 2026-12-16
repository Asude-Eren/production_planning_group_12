# R/facility_location/load_distance_cog.R
# Facility Location: Load-Distance & Centre of Gravity (Chapter 10, Part 2)

library(shiny)
library(ggplot2)
library(readxl)

# ==============================================================================
# HELPER FUNCTIONS: LECTURE EXAMPLES, FILE READER, & DISTANCE / COG CALCULATIONS
# ==============================================================================

get_ld_example_1 <- function() {
  # Lecture Slides 13-14: Five Cities (Two suppliers and three markets)
  existing <- data.frame(
    Point = c("Cincinnati", "Dayton", "Cleveland", "Toledo", "Lima"),
    X = c(11, 6, 14, 9, 13),
    Y = c(6, 10, 12, 12, 8),
    Load = c(15, 20, 30, 25, 40),
    stringsAsFactors = FALSE
  )
  candidates <- data.frame(
    Candidate = c("Cincinnati", "Dayton", "Cleveland", "Toledo", "Lima"),
    X = c(11, 6, 14, 9, 13),
    Y = c(6, 10, 12, 12, 8),
    stringsAsFactors = FALSE
  )
  list(existing = existing, candidates = candidates)
}

get_ld_example_2 <- function() {
  # Lecture Slides 16-18: Power Generators to Eight Customers
  existing <- data.frame(
    Point = c(
      "Three Rivers, MI", "Fort Wayne, IN", "Columbus, OH", "Ashland, KY",
      "Kingsport, TN", "Akron, OH", "Wheeling, WV", "Roanoke, VA"
    ),
    X = c(7, 8, 11, 11, 12, 13, 14, 15),
    Y = c(13, 12, 10, 7, 4, 11, 10, 5),
    Load = c(5, 92, 70, 35, 9, 227, 16, 153),
    stringsAsFactors = FALSE
  )
  candidates <- data.frame(
    Candidate = c("Columbus, OH", "Akron, OH", "Roanoke, VA"),
    X = c(11, 13, 15),
    Y = c(10, 11, 5),
    stringsAsFactors = FALSE
  )
  list(existing = existing, candidates = candidates)
}

read_location_file <- function(file_input) {
  req(file_input)
  ext <- tolower(tools::file_ext(file_input$datapath))
  if (ext %in% c("xlsx", "xls")) {
    as.data.frame(readxl::read_excel(file_input$datapath))
  } else {
    read.csv(file_input$datapath, stringsAsFactors = FALSE)
  }
}

calc_distance <- function(x1, y1, x2, y2, metric = "rectilinear") {
  if (metric == "euclidean") {
    sqrt((x1 - x2)^2 + (y1 - y2)^2)
  } else {
    abs(x1 - x2) + abs(y1 - y2)
  }
}

# ==============================================================================
# MODULE UI
# ==============================================================================

load_distance_cog_ui <- function(id) {
  ns <- NS(id)
  
  local_css <- sprintf("
    #%1$s .loc-callout {
      background: #FFFFFF;
      border: 1px solid #C9D1E0;
      border-left: 4px solid #E06D53;
      padding: 12px 16px;
      margin-bottom: 14px;
      border-radius: 2px;
      color: #17284B;
      font-weight: 600;
      font-size: 1.05rem;
    }
    #%1$s .loc-sec-hdr {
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
    #%1$s table.table tbody tr:last-child {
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
            "Example data (8 customers COG)" = "ex2",
            "Enter manually" = "manual",
            "Upload a file (.xlsx, .csv)" = "upload"
          ),
          selected = "ex1"
        ),
        
        conditionalPanel(
          condition = sprintf("input['%s'] == 'upload'", ns("data_source")),
          fileInput(ns("file_existing"), "Upload Existing Points (.xlsx, .csv)", accept = c(".csv", ".xlsx", ".xls")),
          selectInput(ns("col_name"), "Point Name Column:", choices = "Point"),
          selectInput(ns("col_x"), "X Coordinate Column:", choices = "X"),
          selectInput(ns("col_y"), "Y Coordinate Column:", choices = "Y"),
          selectInput(ns("col_load"), "Load / Trips (l_i) Column:", choices = "Load")
        ),
        
        div(class = "sidebar-subhdr", "Distance & candidate settings"),
        radioButtons(
          ns("metric"),
          "Distance measure",
          choices = c(
            "Rectilinear: |x - a| + |y - b|" = "rectilinear",
            "Euclidean: sqrt((x - a)^2 + (y - b)^2)" = "euclidean"
          ),
          selected = "rectilinear"
        ),
        checkboxInput(ns("use_existing_as_cand"), "Evaluate all existing points as candidates", value = TRUE),
        checkboxInput(ns("include_cog_cand"), "Include Centre of Gravity (x*, y*) as candidate", value = TRUE),
        p(
          class = "text-muted",
          style = "font-size: 0.84rem; margin-top: 8px;",
          "Load-distance score ld = sum(l_i * d_i). The candidate site with the smallest ld score is preferred."
        )
      ),
      
      mainPanel(
        width = 9,
        uiOutput(ns("top_callout")),
        
        tabsetPanel(
          id = ns("tabs"),
          
          # TAB 1: LOAD-DISTANCE & CENTRE OF GRAVITY RESULTS
          tabPanel(
            "Results & Rankings",
            br(),
            div(class = "loc-sec-hdr", "Ranking of the candidate sites"),
            div(style = "overflow-x: auto;", tableOutput(ns("cand_ranking_tbl"))),
            
            div(class = "loc-sec-hdr", "Detailed load x distance matrix (l_i * d_i)"),
            div(style = "overflow-x: auto;", tableOutput(ns("ld_detail_matrix"))),
            
            div(class = "loc-sec-hdr", "Centre of gravity calculation"),
            div(style = "overflow-x: auto;", tableOutput(ns("cog_table")))
          ),
          
          # TAB 2: COORDINATE MAP & VISUAL COMPARISON
          tabPanel(
            "Coordinate Map & Chart",
            br(),
            div(class = "loc-sec-hdr", "Spatial map of existing points, candidates, and centre of gravity"),
            plotOutput(ns("location_map"), height = "420px"),
            br(),
            div(class = "loc-sec-hdr", "Load-distance score by candidate site"),
            plotOutput(ns("ld_bar_chart"), height = "320px")
          ),
          
          # TAB 3: EDIT EXISTING POINTS & CANDIDATE SITES
          tabPanel(
            "Edit Points & Candidates",
            br(),
            fluidRow(
              column(
                7,
                div(class = "loc-sec-hdr", "Existing points & loads"),
                p(class = "text-muted", "Edit coordinates or loads below, or add/remove rows."),
                uiOutput(ns("existing_editor_ui")),
                fluidRow(
                  column(6, actionButton(ns("add_pt"), "+ Add Point", class = "btn-outline-primary btn-sm")),
                  column(6, actionButton(ns("rem_pt"), "- Remove Last Point", class = "btn-outline-secondary btn-sm"))
                )
              ),
              column(
                5,
                div(class = "loc-sec-hdr", "Custom candidate sites"),
                p(class = "text-muted", "Enter candidate coordinates (x, y) to compare."),
                uiOutput(ns("cand_editor_ui")),
                fluidRow(
                  column(6, actionButton(ns("add_cand"), "+ Add Candidate", class = "btn-outline-primary btn-sm")),
                  column(6, actionButton(ns("rem_cand"), "- Remove Last Candidate", class = "btn-outline-secondary btn-sm"))
                )
              )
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

load_distance_cog_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    ex1 <- get_ld_example_1()
    rv <- reactiveValues(
      existing_df = ex1$existing,
      cand_df = ex1$candidates
    )
    
    # Switch between Example 1, Example 2, Manual, or Upload
    observeEvent(input$data_source, {
      if (input$data_source == "ex1") {
        ex <- get_ld_example_1()
        rv$existing_df <- ex$existing
        rv$cand_df <- ex$candidates
        updateCheckboxInput(session, "use_existing_as_cand", value = TRUE)
        updateCheckboxInput(session, "include_cog_cand", value = TRUE)
      } else if (input$data_source == "ex2") {
        ex <- get_ld_example_2()
        rv$existing_df <- ex$existing
        rv$cand_df <- ex$candidates
        updateCheckboxInput(session, "use_existing_as_cand", value = FALSE)
        updateCheckboxInput(session, "include_cog_cand", value = TRUE)
      } else if (input$data_source == "manual") {
        updateTabsetPanel(session, "tabs", selected = "Edit Points & Candidates")
      }
    }, ignoreInit = TRUE)
    
    # File Upload Handler
    observeEvent(input$file_existing, {
      df <- read_location_file(input$file_existing)
      req(nrow(df) >= 1)
      cols <- names(df)
      num_cols <- cols[sapply(df, is.numeric)]
      
      name_guess <- cols[grep("name|city|point|cust|fac|loc", cols, ignore.case = TRUE)][1]
      if (is.na(name_guess)) name_guess <- cols[1]
      
      x_guess <- num_cols[grep("^x$|^a$|coord.*x|lon", num_cols, ignore.case = TRUE)][1]
      if (is.na(x_guess)) x_guess <- num_cols[min(1, length(num_cols))]
      
      y_guess <- num_cols[grep("^y$|^b$|coord.*y|lat", num_cols, ignore.case = TRUE)][1]
      if (is.na(y_guess)) y_guess <- num_cols[min(2, length(num_cols))]
      
      l_guess <- num_cols[grep("load|trip|weight|^l$|^w$|ton|vol", num_cols, ignore.case = TRUE)][1]
      if (is.na(l_guess)) l_guess <- num_cols[min(3, length(num_cols))]
      
      updateSelectInput(session, "col_name", choices = cols, selected = name_guess)
      updateSelectInput(session, "col_x", choices = num_cols, selected = x_guess)
      updateSelectInput(session, "col_y", choices = num_cols, selected = y_guess)
      updateSelectInput(session, "col_load", choices = num_cols, selected = l_guess)
      
      rv$existing_df <- data.frame(
        Point = as.character(df[[name_guess]]),
        X = as.numeric(df[[x_guess]]),
        Y = as.numeric(df[[y_guess]]),
        Load = as.numeric(df[[l_guess]]),
        stringsAsFactors = FALSE
      )
    })
    
    observeEvent(list(input$col_name, input$col_x, input$col_y, input$col_load), {
      req(input$data_source == "upload", input$file_existing)
      df <- read_location_file(input$file_existing)
      req(input$col_name %in% names(df), input$col_x %in% names(df),
          input$col_y %in% names(df), input$col_load %in% names(df))
      rv$existing_df <- data.frame(
        Point = as.character(df[[input$col_name]]),
        X = as.numeric(df[[input$col_x]]),
        Y = as.numeric(df[[input$col_y]]),
        Load = as.numeric(df[[input$col_load]]),
        stringsAsFactors = FALSE
      )
    }, ignoreInit = TRUE)
    
    # Add / Remove Existing Points
    observeEvent(input$add_pt, {
      cur <- current_existing()
      rv$existing_df <- rbind(
        cur,
        data.frame(Point = paste0("Point ", nrow(cur) + 1), X = 0, Y = 0, Load = 10, stringsAsFactors = FALSE)
      )
    })
    
    observeEvent(input$rem_pt, {
      cur <- current_existing()
      if (nrow(cur) > 1) rv$existing_df <- cur[-nrow(cur), , drop = FALSE]
    })
    
    # Add / Remove Custom Candidate Sites
    observeEvent(input$add_cand, {
      cur <- current_custom_cands()
      rv$cand_df <- rbind(
        cur,
        data.frame(Candidate = paste0("Site ", nrow(cur) + 1), X = 0, Y = 0, stringsAsFactors = FALSE)
      )
    })
    
    observeEvent(input$rem_cand, {
      cur <- current_custom_cands()
      if (nrow(cur) > 1) rv$cand_df <- cur[-nrow(cur), , drop = FALSE]
    })
    
    # Dynamic Editors
    output$existing_editor_ui <- renderUI({
      df <- rv$existing_df
      rows_ui <- lapply(seq_len(nrow(df)), function(i) {
        fluidRow(
          column(4, textInput(ns(paste0("pt_name_", i)), if (i == 1) "Point" else NULL, value = df$Point[i])),
          column(2, numericInput(ns(paste0("pt_x_", i)), if (i == 1) "X" else NULL, value = df$X[i])),
          column(2, numericInput(ns(paste0("pt_y_", i)), if (i == 1) "Y" else NULL, value = df$Y[i])),
          column(4, numericInput(ns(paste0("pt_l_", i)), if (i == 1) "Load (l_i)" else NULL, value = df$Load[i], min = 0))
        )
      })
      do.call(tagList, rows_ui)
    })
    
    output$cand_editor_ui <- renderUI({
      df <- rv$cand_df
      rows_ui <- lapply(seq_len(nrow(df)), function(i) {
        fluidRow(
          column(6, textInput(ns(paste0("cand_name_", i)), if (i == 1) "Candidate" else NULL, value = df$Candidate[i])),
          column(3, numericInput(ns(paste0("cand_x_", i)), if (i == 1) "X" else NULL, value = df$X[i])),
          column(3, numericInput(ns(paste0("cand_y_", i)), if (i == 1) "Y" else NULL, value = df$Y[i]))
        )
      })
      do.call(tagList, rows_ui)
    })
    
    current_existing <- reactive({
      df <- rv$existing_df
      n <- nrow(df)
      res <- lapply(seq_len(n), function(i) {
        nm <- input[[paste0("pt_name_", i)]]
        xv <- input[[paste0("pt_x_", i)]]
        yv <- input[[paste0("pt_y_", i)]]
        lv <- input[[paste0("pt_l_", i)]]
        data.frame(
          Point = if (!is.null(nm) && nzchar(trimws(nm))) trimws(nm) else df$Point[i],
          X = if (!is.null(xv) && !is.na(xv)) as.numeric(xv) else df$X[i],
          Y = if (!is.null(yv) && !is.na(yv)) as.numeric(yv) else df$Y[i],
          Load = if (!is.null(lv) && !is.na(lv)) as.numeric(lv) else df$Load[i],
          stringsAsFactors = FALSE
        )
      })
      do.call(rbind, res)
    })
    
    current_custom_cands <- reactive({
      df <- rv$cand_df
      n <- nrow(df)
      res <- lapply(seq_len(n), function(i) {
        nm <- input[[paste0("cand_name_", i)]]
        xv <- input[[paste0("cand_x_", i)]]
        yv <- input[[paste0("cand_y_", i)]]
        data.frame(
          Candidate = if (!is.null(nm) && nzchar(trimws(nm))) trimws(nm) else df$Candidate[i],
          X = if (!is.null(xv) && !is.na(xv)) as.numeric(xv) else df$X[i],
          Y = if (!is.null(yv) && !is.na(yv)) as.numeric(yv) else df$Y[i],
          stringsAsFactors = FALSE
        )
      })
      do.call(rbind, res)
    })
    
    # Centre of Gravity Calculation
    cog_result <- reactive({
      pts <- current_existing()
      req(nrow(pts) >= 1, sum(pts$Load) > 0)
      tot_l <- sum(pts$Load)
      sum_lx <- sum(pts$Load * pts$X)
      sum_ly <- sum(pts$Load * pts$Y)
      x_star <- sum_lx / tot_l
      y_star <- sum_ly / tot_l
      
      dists <- calc_distance(x_star, y_star, pts$X, pts$Y, metric = input$metric)
      ld_items <- pts$Load * dists
      
      list(
        pts = pts,
        tot_l = tot_l,
        sum_lx = sum_lx,
        sum_ly = sum_ly,
        x_star = x_star,
        y_star = y_star,
        dists = dists,
        ld_items = ld_items,
        tot_ld = sum(ld_items)
      )
    })
    
    # Combine Candidate Sites
    all_candidates <- reactive({
      pts <- current_existing()
      cog <- cog_result()
      cands_list <- list()
      
      if (isTRUE(input$use_existing_as_cand)) {
        cands_list[[length(cands_list) + 1]] <- data.frame(
          Candidate = pts$Point,
          Source = "Existing point",
          X = pts$X,
          Y = pts$Y,
          stringsAsFactors = FALSE
        )
      }
      
      cust <- current_custom_cands()
      if (!isTRUE(input$use_existing_as_cand) || input$data_source == "manual") {
        cands_list[[length(cands_list) + 1]] <- data.frame(
          Candidate = cust$Candidate,
          Source = "Candidate site",
          X = cust$X,
          Y = cust$Y,
          stringsAsFactors = FALSE
        )
      }
      
      if (isTRUE(input$include_cog_cand)) {
        cands_list[[length(cands_list) + 1]] <- data.frame(
          Candidate = sprintf("Centre of Gravity (%.2f, %.2f)", cog$x_star, cog$y_star),
          Source = "Centre of gravity",
          X = cog$x_star,
          Y = cog$y_star,
          stringsAsFactors = FALSE
        )
      }
      
      if (length(cands_list) == 0) {
        cands_list[[1]] <- data.frame(
          Candidate = cust$Candidate,
          Source = "Candidate site",
          X = cust$X,
          Y = cust$Y,
          stringsAsFactors = FALSE
        )
      }
      
      combined <- do.call(rbind, cands_list)
      combined[!duplicated(paste(combined$Candidate, round(combined$X, 4), round(combined$Y, 4))), , drop = FALSE]
    })
    
    # Evaluate Load-Distance Score for Every Candidate
    ld_evaluation <- reactive({
      pts <- current_existing()
      cands <- all_candidates()
      req(nrow(pts) >= 1, nrow(cands) >= 1)
      metric <- input$metric
      
      mat <- matrix(0, nrow = nrow(cands), ncol = nrow(pts))
      for (r in seq_len(nrow(cands))) {
        d_vec <- calc_distance(cands$X[r], cands$Y[r], pts$X, pts$Y, metric = metric)
        mat[r, ] <- pts$Load * d_vec
      }
      
      tot_scores <- rowSums(mat)
      ord <- order(tot_scores)
      
      list(
        pts = pts,
        cands = cands,
        mat = mat,
        tot_scores = tot_scores,
        best_idx = ord[1],
        ord = ord
      )
    })
    
    # TOP CALLOUT BANNER (Matching Teammate Style)
    output$top_callout <- renderUI({
      ev <- ld_evaluation()
      cog <- cog_result()
      best <- ev$cands[ev$best_idx, ]
      best_val <- ev$tot_scores[ev$best_idx]
      metric_lbl <- if (input$metric == "euclidean") "Euclidean" else "Rectilinear"
      
      tagList(
        div(
          class = "loc-callout",
          sprintf(
            "Load-distance & centre of gravity - preferred site: %s (score %.2f) | COG: (%.2f, %.2f)",
            best$Candidate, best_val, cog$x_star, cog$y_star
          )
        ),
        p(
          class = "text-muted",
          style = "font-size: 0.88rem; margin-top: -8px; margin-bottom: 10px;",
          sprintf("Distance measure: %s | Total load = %.2f", metric_lbl, cog$tot_l)
        )
      )
    })
    
    # RANKING TABLE
    output$cand_ranking_tbl <- renderTable({
      ev <- ld_evaluation()
      ord <- ev$ord
      df <- data.frame(
        Rank = as.character(seq_along(ord)),
        Site = ev$cands$Candidate[ord],
        Type = ev$cands$Source[ord],
        X = sprintf("%.2f", ev$cands$X[ord]),
        Y = sprintf("%.2f", ev$cands$Y[ord]),
        `Load-distance score` = sprintf("%.2f", ev$tot_scores[ord]),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      best_row <- data.frame(
        Rank = "Best",
        Site = ev$cands$Candidate[ev$best_idx],
        Type = ev$cands$Source[ev$best_idx],
        X = sprintf("%.2f", ev$cands$X[ev$best_idx]),
        Y = sprintf("%.2f", ev$cands$Y[ev$best_idx]),
        `Load-distance score` = sprintf("%.2f", ev$tot_scores[ev$best_idx]),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      rbind(df, best_row)
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # DETAILED LOAD x DISTANCE MATRIX
    output$ld_detail_matrix <- renderTable({
      ev <- ld_evaluation()
      pts <- ev$pts
      cands <- ev$cands
      ord <- ev$ord
      
      mat_sorted <- ev$mat[ord, , drop = FALSE]
      mat_fmt <- as.data.frame(matrix(sprintf("%.2f", mat_sorted), nrow = length(ord), ncol = nrow(pts)), stringsAsFactors = FALSE)
      names(mat_fmt) <- paste0(pts$Point, " (", pts$Load, ")")
      
      out <- cbind(
        data.frame(Candidate = cands$Candidate[ord], stringsAsFactors = FALSE),
        mat_fmt,
        data.frame(ld = sprintf("%.2f", ev$tot_scores[ord]), stringsAsFactors = FALSE)
      )
      
      best_sub <- out[1, , drop = FALSE]
      best_sub$Candidate <- paste0("Minimum (", best_sub$Candidate, ")")
      rbind(out, best_sub)
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # CENTRE OF GRAVITY TABLE
    output$cog_table <- renderTable({
      cog <- cog_result()
      pts <- cog$pts
      df <- data.frame(
        Point = pts$Point,
        `Load (l)` = sprintf("%.2f", pts$Load),
        x = sprintf("%.2f", pts$X),
        `l * x` = sprintf("%.2f", pts$Load * pts$X),
        y = sprintf("%.2f", pts$Y),
        `l * y` = sprintf("%.2f", pts$Load * pts$Y),
        `d to COG` = sprintf("%.2f", cog$dists),
        `l * d` = sprintf("%.2f", cog$ld_items),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      tot <- data.frame(
        Point = sprintf("Total / COG (%.2f, %.2f)", cog$x_star, cog$y_star),
        `Load (l)` = sprintf("%.2f", cog$tot_l),
        x = sprintf("x* = %.2f", cog$x_star),
        `l * x` = sprintf("%.2f", cog$sum_lx),
        y = sprintf("y* = %.2f", cog$y_star),
        `l * y` = sprintf("%.2f", cog$sum_ly),
        `d to COG` = "",
        `l * d` = sprintf("%.2f", cog$tot_ld),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      rbind(df, tot)
    }, striped = TRUE, hover = TRUE, width = "100%")
    
    # COORDINATE MAP
    output$location_map <- renderPlot({
      pts <- current_existing()
      cog <- cog_result()
      ev <- ld_evaluation()
      best <- ev$cands[ev$best_idx, ]
      
      p <- ggplot() +
        geom_point(data = pts, aes(x = X, y = Y, size = Load), color = "#17284B", alpha = 0.88) +
        geom_text(
          data = pts,
          aes(x = X, y = Y, label = sprintf("%s\n(%.1f, %.1f), l=%g", Point, X, Y, Load)),
          vjust = -1.1, size = 3.5, color = "#1B2433"
        ) +
        geom_point(
          aes(x = cog$x_star, y = cog$y_star),
          shape = 18, size = 6.5, color = "#E06D53"
        ) +
        annotate(
          "text",
          x = cog$x_star, y = cog$y_star,
          label = sprintf("COG (%.2f, %.2f)", cog$x_star, cog$y_star),
          vjust = 2.0, fontface = "bold", color = "#E06D53", size = 3.8
        ) +
        scale_size_continuous(range = c(4, 12), name = "Load (l_i)") +
        expand_limits(
          x = c(min(pts$X, cog$x_star) - 1.5, max(pts$X, cog$x_star) + 1.5),
          y = c(min(pts$Y, cog$y_star) - 1.5, max(pts$Y, cog$y_star) + 2.2)
        ) +
        labs(
          title = "Existing points, candidate sites, and centre of gravity",
          x = "X coordinate",
          y = "Y coordinate"
        ) +
        theme_minimal(base_size = 12) +
        theme(
          plot.title = element_text(color = "#17284B", face = "bold", hjust = 0.5),
          legend.position = "right",
          panel.grid.minor = element_blank()
        )
      
      other_cands <- ev$cands[ev$cands$Source == "Candidate site", , drop = FALSE]
      if (nrow(other_cands) > 0) {
        p <- p +
          geom_point(data = other_cands, aes(x = X, y = Y), shape = 17, size = 4.5, color = "#5B7A9D") +
          geom_text(
            data = other_cands,
            aes(x = X, y = Y, label = Candidate),
            vjust = 1.8, size = 3.4, color = "#5B7A9D"
          )
      }
      p
    })
    
    # BAR CHART OF LOAD-DISTANCE SCORES (Team Palette)
    output$ld_bar_chart <- renderPlot({
      ev <- ld_evaluation()
      ord <- ev$ord
      plot_df <- data.frame(
        Candidate = factor(ev$cands$Candidate[ord], levels = ev$cands$Candidate[ord]),
        Score = ev$tot_scores[ord],
        IsBest = ifelse(seq_along(ord) == 1, "Preferred site (lowest ld)", "Other candidate")
      )
      
      ggplot(plot_df, aes(x = Candidate, y = Score, fill = IsBest)) +
        geom_col(width = 0.55) +
        geom_text(aes(label = sprintf("%.1f", Score)), vjust = -0.4, fontface = "bold", size = 3.8, color = "#17284B") +
        scale_fill_manual(
          values = c(
            "Preferred site (lowest ld)" = "#E06D53",
            "Other candidate" = "#17284B"
          ),
          name = NULL
        ) +
        expand_limits(y = max(plot_df$Score) * 1.15) +
        labs(
          title = "Total load-distance score by candidate site",
          x = NULL,
          y = "Load-distance score (ld)"
        ) +
        theme_minimal(base_size = 12) +
        theme(
          plot.title = element_text(color = "#17284B", face = "bold", hjust = 0.5),
          legend.position = "right",
          panel.grid.minor = element_blank()
        )
    })
  })
}
