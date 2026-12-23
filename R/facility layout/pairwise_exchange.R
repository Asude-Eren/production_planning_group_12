# Facility Layout - Pairwise Exchange (CRAFT Idea) Module
# File: R/pairwise_exchange.R

# --- Helper Functions ---

get_slide_example_10_4 <- function() {
  list(
    names = c("A", "B", "C", "D"),
    x = c(30, 80, 20, 70),
    y = c(35, 35, 10, 10),
    flow = matrix(
      c(
        0, 2, 7, 4,
        3, 0, 5, 5,
        6, 7, 0, 3,
        8, 2, 3, 0
      ),
      nrow = 4, byrow = TRUE
    ),
    unit_cost = 1
  )
}

pe_to_num <- function(vec) {
  if (is.numeric(vec)) return(as.numeric(vec))
  s <- trimws(as.character(vec))
  s[s == "" | s == "-" | s == "\u2014"] <- NA
  s <- gsub(",", ".", s, fixed = TRUE)
  suppressWarnings(as.numeric(s))
}

pe_drop_empty_rows <- function(df) {
  if (nrow(df) == 0) return(df)
  keep <- apply(df, 1, function(r) {
    any(!is.na(r) & nzchar(trimws(as.character(r))))
  })
  df[keep, , drop = FALSE]
}

pe_read_csv_smart <- function(path) {
  first_line <- readLines(path, n = 1, warn = FALSE)
  if (length(first_line) == 0) stop("The uploaded CSV file is empty.")
  first_line <- sub("^\ufeff", "", first_line)
  
  semi_pos <- gregexpr(";", first_line, fixed = TRUE)[[1]]
  comma_pos <- gregexpr(",", first_line, fixed = TRUE)[[1]]
  n_semi <- if (semi_pos[1] == -1) 0 else length(semi_pos)
  n_comma <- if (comma_pos[1] == -1) 0 else length(comma_pos)
  
  sep_char <- if (n_semi > n_comma) ";" else ","
  
  df <- read.table(
    path,
    header = TRUE,
    sep = sep_char,
    quote = "\"",
    comment.char = "",
    fill = TRUE,
    check.names = FALSE,
    stringsAsFactors = FALSE,
    colClasses = "character"
  )
  if (ncol(df) > 0) {
    colnames(df)[1] <- sub("^\ufeff", "", colnames(df)[1])
  }
  df
}

pe_read_single_df <- function(file_path, file_name) {
  ext <- tolower(tools::file_ext(file_name))
  if (ext == "csv") {
    return(pe_read_csv_smart(file_path))
  } else if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("The 'readxl' package is required to read Excel files.")
    }
    return(as.data.frame(
      readxl::read_excel(file_path, sheet = 1, .name_repair = "minimal"),
      stringsAsFactors = FALSE
    ))
  } else {
    stop("Unsupported file format. Please upload an .xlsx, .xls, or .csv file.")
  }
}

pe_find_coord_cols <- function(df) {
  cn <- tolower(trimws(colnames(df)))
  dept_col <- which(cn %in% c("department", "dept", "name", "id", "departments"))[1]
  x_col <- which(cn %in% c("x", "x_coord", "centroid_x", "x coordinate"))[1]
  y_col <- which(cn %in% c("y", "y_coord", "centroid_y", "y coordinate"))[1]
  
  if (is.na(dept_col)) dept_col <- 1
  if (is.na(x_col)) x_col <- 2
  if (is.na(y_col)) y_col <- 3
  
  if (length(unique(c(dept_col, x_col, y_col))) < 3) {
    dept_col <- 1; x_col <- 2; y_col <- 3
  }
  list(dept = dept_col, x = x_col, y = y_col)
}

pe_parse_single_table <- function(df) {
  df <- pe_drop_empty_rows(df)
  if (nrow(df) < 2) stop("At least 2 departments (rows) are required.")
  
  cols <- pe_find_coord_cols(df)
  # Ignore optional trailing "Total" row if present
  dept_lower <- tolower(trimws(as.character(df[[cols$dept]])))
  df <- df[is.na(dept_lower) | dept_lower != "total", , drop = FALSE]
  
  n <- nrow(df)
  if (n < 2) stop("At least 2 departments (rows) are required.")
  if (n > 20) stop("Maximum supported number of departments is 20.")
  if (ncol(df) < n + 3) {
    stop(paste0(
      "Expected at least ", n + 3,
      " columns (Department, X, Y, plus ", n, " flow columns), found ", ncol(df), "."
    ))
  }
  
  flow_cols <- setdiff(seq_len(ncol(df)), c(cols$dept, cols$x, cols$y))
  if (length(flow_cols) < n) {
    stop(paste0("Not enough flow columns. Expected ", n, ", found ", length(flow_cols), "."))
  }
  flow_cols <- flow_cols[seq_len(n)]
  
  names_vec <- trimws(as.character(df[[cols$dept]]))
  empty_nm <- is.na(names_vec) | !nzchar(names_vec)
  if (any(empty_nm)) {
    names_vec[empty_nm] <- paste0("D", which(empty_nm))
  }
  
  x_vec <- pe_to_num(df[[cols$x]])
  y_vec <- pe_to_num(df[[cols$y]])
  if (any(is.na(x_vec)) || any(is.na(y_vec))) {
    stop("X and Y centroid coordinates must be valid numeric values with no blanks.")
  }
  
  flow_mat <- matrix(0, nrow = n, ncol = n)
  for (j in seq_len(n)) {
    vals <- pe_to_num(df[[flow_cols[j]]])
    vals[is.na(vals)] <- 0
    flow_mat[, j] <- vals
  }
  
  if (any(flow_mat < 0)) stop("Flow matrix values must be non-negative.")
  diag(flow_mat) <- 0
  
  list(names = names_vec, x = x_vec, y = y_vec, flow = flow_mat)
}

pe_parse_two_tables <- function(df_coords, df_flow) {
  df_coords <- pe_drop_empty_rows(df_coords)
  df_flow <- pe_drop_empty_rows(df_flow)
  
  if (nrow(df_coords) < 2) stop("Centroids data must contain at least 2 departments.")
  if (ncol(df_coords) < 3) stop("Centroids data must have at least 3 columns: Department, X, Y.")
  
  cols <- pe_find_coord_cols(df_coords)
  dept_lower <- tolower(trimws(as.character(df_coords[[cols$dept]])))
  df_coords <- df_coords[is.na(dept_lower) | dept_lower != "total", , drop = FALSE]
  
  n <- nrow(df_coords)
  if (n < 2) stop("Centroids data must contain at least 2 departments.")
  if (n > 20) stop("Maximum supported number of departments is 20.")
  
  names_vec <- trimws(as.character(df_coords[[cols$dept]]))
  empty_nm <- is.na(names_vec) | !nzchar(names_vec)
  if (any(empty_nm)) names_vec[empty_nm] <- paste0("D", which(empty_nm))
  
  x_vec <- pe_to_num(df_coords[[cols$x]])
  y_vec <- pe_to_num(df_coords[[cols$y]])
  if (any(is.na(x_vec)) || any(is.na(y_vec))) {
    stop("X and Y coordinates must be valid numeric values.")
  }
  
  if (nrow(df_flow) < n) {
    stop(paste0("Flow matrix must have at least ", n, " rows."))
  }
  df_flow <- df_flow[seq_len(n), , drop = FALSE]
  
  if (ncol(df_flow) >= n + 1) {
    flow_part <- df_flow[, 2:(n + 1), drop = FALSE]
  } else if (ncol(df_flow) == n) {
    flow_part <- df_flow[, seq_len(n), drop = FALSE]
  } else {
    stop(paste0("Flow matrix must have ", n, " or ", n + 1, " columns."))
  }
  
  flow_mat <- matrix(0, nrow = n, ncol = n)
  for (j in seq_len(n)) {
    vals <- pe_to_num(flow_part[[j]])
    vals[is.na(vals)] <- 0
    flow_mat[, j] <- vals
  }
  
  if (any(flow_mat < 0)) stop("Flow matrix values must be non-negative.")
  diag(flow_mat) <- 0
  
  list(names = names_vec, x = x_vec, y = y_vec, flow = flow_mat)
}

pe_parse_uploaded_file <- function(file_path, file_name) {
  ext <- tolower(tools::file_ext(file_name))
  
  if (ext == "csv") {
    df <- pe_read_csv_smart(file_path)
    return(pe_parse_single_table(df))
  } else if (ext %in% c("xlsx", "xls")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("The 'readxl' package is required to read Excel files.")
    }
    sheets <- readxl::excel_sheets(file_path)
    df1 <- as.data.frame(
      readxl::read_excel(file_path, sheet = 1, .name_repair = "minimal"),
      stringsAsFactors = FALSE
    )
    df1_clean <- pe_drop_empty_rows(df1)
    
    if (length(sheets) == 1 || ncol(df1_clean) >= nrow(df1_clean) + 3) {
      return(pe_parse_single_table(df1_clean))
    }
    
    df2 <- as.data.frame(
      readxl::read_excel(file_path, sheet = 2, .name_repair = "minimal"),
      stringsAsFactors = FALSE
    )
    return(pe_parse_two_tables(df1_clean, df2))
  } else {
    stop("Unsupported file format. Please upload an .xlsx, .xls, or .csv file.")
  }
}

pe_rectilinear_dist <- function(x, y) {
  n <- length(x)
  d <- matrix(0, nrow = n, ncol = n)
  for (i in seq_len(n)) {
    for (j in seq_len(n)) {
      d[i, j] <- abs(x[i] - x[j]) + abs(y[i] - y[j])
    }
  }
  d
}

pe_evaluate_layout <- function(x, y, flow, unit_cost = 1) {
  d <- pe_rectilinear_dist(x, y)
  cost_mat <- flow * d * unit_cost
  list(
    dist_mat = d,
    cost_mat = cost_mat,
    total_cost = sum(cost_mat)
  )
}

run_pairwise_exchange <- function(names, x, y, flow, unit_cost = 1, max_iter = 100) {
  n <- length(names)
  diag(flow) <- 0
  
  cur_x <- as.numeric(x)
  cur_y <- as.numeric(y)
  
  init_eval <- pe_evaluate_layout(cur_x, cur_y, flow, unit_cost)
  cur_cost <- init_eval$total_cost
  
  history <- list()
  cost_path <- data.frame(
    Iteration = 0,
    Action = "Initial Layout",
    Total_Cost = round(cur_cost, 2),
    Change = 0,
    stringsAsFactors = FALSE
  )
  
  iter <- 0
  eps <- 1e-9
  
  while (iter < max_iter) {
    iter <- iter + 1
    cand_list <- list()
    idx <- 0
    
    best_cost <- cur_cost
    best_pair <- NULL
    
    for (i in seq_len(n - 1)) {
      for (j in (i + 1):n) {
        idx <- idx + 1
        cand_x <- cur_x
        cand_y <- cur_y
        
        cand_x[i] <- cur_x[j]
        cand_x[j] <- cur_x[i]
        cand_y[i] <- cur_y[j]
        cand_y[j] <- cur_y[i]
        
        cand_eval <- pe_evaluate_layout(cand_x, cand_y, flow, unit_cost)
        cand_cost <- cand_eval$total_cost
        delta <- cand_cost - cur_cost
        
        cand_list[[idx]] <- data.frame(
          Pair = paste(names[i], "<->", names[j]),
          New_Cost = cand_cost,
          Change = delta,
          i_idx = i,
          j_idx = j,
          stringsAsFactors = FALSE
        )
        
        if (cand_cost < best_cost - eps) {
          best_cost <- cand_cost
          best_pair <- c(i, j)
        }
      }
    }
    
    cand_df <- do.call(rbind, cand_list)
    cand_df$Status <- ifelse(
      cand_df$Change < -eps, "Improvement",
      ifelse(abs(cand_df$Change) <= eps, "No Change", "Worse")
    )
    
    if (!is.null(best_pair)) {
      bi <- best_pair[1]
      bj <- best_pair[2]
      best_row <- which(cand_df$i_idx == bi & cand_df$j_idx == bj)
      cand_df$Status[best_row] <- "Best Exchange (Applied)"
      
      tmp_x <- cur_x[bi]; cur_x[bi] <- cur_x[bj]; cur_x[bj] <- tmp_x
      tmp_y <- cur_y[bi]; cur_y[bi] <- cur_y[bj]; cur_y[bj] <- tmp_y
      
      prev_cost <- cur_cost
      cur_cost <- best_cost
      
      history[[iter]] <- list(
        iteration = iter,
        start_cost = prev_cost,
        end_cost = cur_cost,
        applied_pair = paste(names[bi], "<->", names[bj]),
        saving = prev_cost - cur_cost,
        candidates = cand_df[, c("Pair", "New_Cost", "Change", "Status")],
        coords_after = data.frame(
          Department = names, X = cur_x, Y = cur_y, stringsAsFactors = FALSE
        )
      )
      
      cost_path <- rbind(cost_path, data.frame(
        Iteration = iter,
        Action = paste("Swap", names[bi], "<->", names[bj]),
        Total_Cost = round(cur_cost, 2),
        Change = round(cur_cost - prev_cost, 2),
        stringsAsFactors = FALSE
      ))
    } else {
      history[[iter]] <- list(
        iteration = iter,
        start_cost = cur_cost,
        end_cost = cur_cost,
        applied_pair = "None (Local Optimum Reached)",
        saving = 0,
        candidates = cand_df[, c("Pair", "New_Cost", "Change", "Status")],
        coords_after = data.frame(
          Department = names, X = cur_x, Y = cur_y, stringsAsFactors = FALSE
        )
      )
      break
    }
  }
  
  final_eval <- pe_evaluate_layout(cur_x, cur_y, flow, unit_cost)
  
  list(
    names = names,
    init_coords = data.frame(Department = names, X = as.numeric(x), Y = as.numeric(y), stringsAsFactors = FALSE),
    final_coords = data.frame(Department = names, X = cur_x, Y = cur_y, stringsAsFactors = FALSE),
    flow = flow,
    unit_cost = unit_cost,
    init_eval = init_eval,
    final_eval = final_eval,
    history = history,
    cost_path = cost_path
  )
}

pe_format_dist_table <- function(mat, names) {
  df <- as.data.frame(round(mat, 2))
  colnames(df) <- names
  cbind(`From \\ To` = names, df)
}

pe_format_cost_table <- function(mat, names) {
  df <- as.data.frame(round(mat, 2))
  colnames(df) <- names
  df$Total <- round(rowSums(mat), 2)
  col_totals <- c(round(colSums(mat), 2), round(sum(mat), 2))
  out <- cbind(`From \\ To` = names, df)
  tot_row <- as.data.frame(as.list(c("Total", col_totals)), stringsAsFactors = FALSE)
  colnames(tot_row) <- colnames(out)
  tot_row[, -1] <- lapply(tot_row[, -1, drop = FALSE], as.numeric)
  rbind(out, tot_row)
}

pe_draw_layout <- function(coords, flow, title_text) {
  n <- nrow(coords)
  x_rng <- range(coords$X)
  y_rng <- range(coords$Y)
  x_pad <- max((x_rng[2] - x_rng[1]) * 0.25, 8)
  y_pad <- max((y_rng[2] - y_rng[1]) * 0.25, 8)
  
  plot(
    coords$X, coords$Y,
    type = "n",
    xlim = c(x_rng[1] - x_pad, x_rng[2] + x_pad),
    ylim = c(y_rng[1] - y_pad, y_rng[2] + y_pad),
    xlab = "X Coordinate", ylab = "Y Coordinate",
    main = title_text
  )
  grid(col = "#E5E7EB", lty = 1)
  
  sym_flow <- flow + t(flow)
  max_f <- max(sym_flow)
  if (max_f > 0 && n > 1) {
    for (i in seq_len(n - 1)) {
      for (j in (i + 1):n) {
        f_ij <- sym_flow[i, j]
        if (f_ij > 0) {
          lwd_val <- 0.8 + 3.5 * (f_ij / max_f)
          segments(
            coords$X[i], coords$Y[i],
            coords$X[j], coords$Y[j],
            col = rgb(0.2, 0.45, 0.7, alpha = 0.45),
            lwd = lwd_val
          )
        }
      }
    }
  }
  
  palette_cols <- c("#2563EB", "#D97706", "#DC2626", "#059669", "#7C3AED",
                    "#0891B2", "#DB2777", "#65A30D", "#EA580C", "#4F46E5")
  pt_cols <- palette_cols[((seq_len(n) - 1) %% length(palette_cols)) + 1]
  
  points(coords$X, coords$Y, pch = 19, cex = 2.4, col = pt_cols)
  points(coords$X, coords$Y, pch = 1, cex = 2.4, col = "#1F2937", lwd = 1.2)
  
  lbls <- paste0(coords$Department, " (", coords$X, ", ", coords$Y, ")")
  text(coords$X, coords$Y, labels = lbls, pos = 3, offset = 0.7, cex = 0.9, font = 2, col = "#111827")
}

# --- Shiny UI ---

pairwise_exchange_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    tags$style(HTML("
      .pe-input-table th, .pe-input-table td {
        padding: 4px 6px !important;
        vertical-align: middle !important;
        text-align: center;
      }
      .pe-input-table .form-group {
        margin-bottom: 0 !important;
      }
      .pe-input-table input[type='number'],
      .pe-input-table input[type='text'] {
        width: 72px;
        height: 30px;
        padding: 3px 6px;
        text-align: center;
        margin: 0 auto;
      }
      .pe-kpi-card {
        background-color: #F8FAFC;
        border: 1px solid #E2E8F0;
        border-radius: 6px;
        padding: 12px 14px;
        margin-bottom: 12px;
        text-align: center;
      }
      .pe-kpi-label {
        font-size: 12px;
        color: #64748B;
        text-transform: uppercase;
        letter-spacing: 0.4px;
      }
      .pe-kpi-value {
        font-size: 20px;
        font-weight: 700;
        color: #0F172A;
        margin-top: 2px;
      }
      .pe-iter-box {
        border: 1px solid #CBD5E1;
        border-radius: 6px;
        padding: 12px 15px;
        margin-bottom: 15px;
        background-color: #FFFFFF;
      }
      .pe-row-best {
        background-color: #DCFCE7 !important;
        font-weight: 600;
      }
      .pe-section-box {
        background-color: #F8FAFC;
        border: 1px solid #CBD5E1;
        border-radius: 6px;
        padding: 10px 12px;
        margin-bottom: 12px;
      }
      .pe-example-box {
        background-color: #EFF6FF;
        border: 1px solid #BFDBFE;
        border-radius: 6px;
        padding: 10px 12px;
        margin-bottom: 12px;
      }
    ")),
    
    titlePanel("Facility Layout \u2014 Pairwise Exchange (CRAFT Idea)"),
    
    sidebarLayout(
      sidebarPanel(
        width = 5,
        
        # --- Section A: Upload Custom Excel / CSV Files ---
        div(
          class = "pe-section-box",
          h4(style = "margin-top: 0;", "1. Upload Custom Data (.xlsx / .csv)"),
          radioButtons(
            ns("upload_mode"),
            label = NULL,
            choices = c(
              "Single file (Combined table or 2-sheet Excel)" = "single",
              "Two separate files (Centroids + Flow Matrix)" = "two"
            ),
            selected = "single"
          ),
          conditionalPanel(
            condition = "input.upload_mode == 'single'",
            ns = ns,
            fileInput(
              ns("upload_file"),
              "Choose Excel (.xlsx, .xls) or CSV (.csv) file",
              accept = c(".xlsx", ".xls", ".csv")
            )
          ),
          conditionalPanel(
            condition = "input.upload_mode == 'two'",
            ns = ns,
            fileInput(
              ns("upload_coords"),
              "Centroids file (Department, X, Y)",
              accept = c(".xlsx", ".xls", ".csv")
            ),
            fileInput(
              ns("upload_flow"),
              "Flow Matrix file (From Row -> To Column)",
              accept = c(".xlsx", ".xls", ".csv")
            )
          ),
          tags$details(
            style = "font-size: 11.5px; color: #475569; margin-top: -6px;",
            tags$summary(style = "cursor: pointer; font-weight: 600;", "Expected file format"),
            tags$ul(
              style = "padding-left: 16px; margin-top: 4px; margin-bottom: 4px;",
              tags$li(tags$b("Single CSV / Excel sheet:"), " Columns ", tags$code("Department, X, Y, Dept1, Dept2, ...")),
              tags$li(tags$b("2-sheet Excel:"), " Sheet 1 = ", tags$code("Department, X, Y"), "; Sheet 2 = Flow Matrix."),
              tags$li(tags$b("Two files:"), " One file for centroids, one file for the flow matrix.")
            )
          ),
          uiOutput(ns("upload_status_ui"))
        ),
        
        # --- Section B: One-Click Lecture Slide Example ---
        div(
          class = "pe-example-box",
          h4(style = "margin-top: 0; font-size: 15px;", "Slide Dataset (Quick Load)"),
          tags$p(
            style = "font-size: 12px; color: #334155; margin-bottom: 8px;",
            "Click below to load the lecture slide dataset (CRAFT Example 10.4) directly."
          ),
          div(
            style = "display: flex; flex-wrap: wrap; gap: 8px;",
            actionButton(
              ns("load_example"),
              "Load Slide Example (CRAFT Ex. 10.4)",
              class = "btn-info btn-sm"
            ),
            actionButton(
              ns("clear_btn"),
              "Clear Table",
              class = "btn-default btn-sm"
            )
          )
        ),
        
        # --- Section C: Manual Settings & Editable Tables ---
        h4("2. Problem Parameters"),
        fluidRow(
          column(
            6,
            numericInput(ns("n_depts"), "Number of departments", value = 4, min = 2, max = 20, step = 1)
          ),
          column(
            6,
            numericInput(ns("unit_cost"), "Cost per unit distance", value = 1, min = 0.01, step = 0.1)
          )
        ),
        
        hr(),
        h4("3. Department Centroids (x, y)"),
        div(style = "overflow-x: auto;", uiOutput(ns("coords_ui"))),
        
        hr(),
        h4("4. Flow Matrix (Trips: From Row -> To Column)"),
        div(style = "overflow-x: auto;", uiOutput(ns("flow_ui"))),
        
        hr(),
        actionButton(
          ns("run_btn"),
          "Run Pairwise Exchange",
          class = "btn-primary btn-block",
          style = "font-weight: 600;"
        ),
        tags$p(
          style = "font-size: 12px; color: #64748B; margin-top: 10px;",
          "Note: In each iteration, every pair of departments is evaluated by swapping their (x, y) centroids and recomputing total Flow x Rectilinear Distance. The best improving exchange is applied until no exchange lowers the cost."
        )
      ),
      
      mainPanel(
        width = 7,
        uiOutput(ns("summary_ui")),
        tabsetPanel(
          id = ns("result_tabs"),
          tabPanel(
            "Iteration Details",
            br(),
            h4("Cost Trajectory Across Iterations"),
            tableOutput(ns("iter_summary_table")),
            hr(),
            h4("Candidate Pairwise Exchanges by Iteration"),
            uiOutput(ns("iterations_detail_ui"))
          ),
          tabPanel(
            "Layout & Cost Plots",
            br(),
            h4("Initial vs. Final Centroid Layout"),
            tags$p(
              style = "font-size: 12px; color: #64748B;",
              "Line thickness reflects total material flow between department pairs."
            ),
            plotOutput(ns("layout_plot"), height = "380px"),
            hr(),
            h4("Total Cost by Iteration"),
            plotOutput(ns("cost_plot"), height = "300px")
          ),
          tabPanel(
            "Distance & Cost Matrices",
            br(),
            fluidRow(
              column(6, h4("Initial Centroids"), tableOutput(ns("init_coords_table"))),
              column(6, h4("Final Centroids"), tableOutput(ns("final_coords_table")))
            ),
            hr(),
            h4("Initial Rectilinear Distance Matrix"),
            tableOutput(ns("init_dist_table")),
            h4("Initial Cost Matrix (Flow x Distance x Unit Cost)"),
            tableOutput(ns("init_cost_table")),
            hr(),
            h4("Final Rectilinear Distance Matrix"),
            tableOutput(ns("final_dist_table")),
            h4("Final Cost Matrix (Flow x Distance x Unit Cost)"),
            tableOutput(ns("final_cost_table"))
          )
        )
      )
    )
  )
}

# --- Shiny Server ---

pairwise_exchange_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    ex <- get_slide_example_10_4()
    
    rv <- reactiveValues(
      table_data = ex,
      active_data = ex,
      ui_trigger = 0,
      upload_status = NULL
    )
    
    read_current_inputs <- function(n_curr, fallback) {
      names_vec <- character(n_curr)
      x_vec <- numeric(n_curr)
      y_vec <- numeric(n_curr)
      flow_mat <- matrix(0, nrow = n_curr, ncol = n_curr)
      
      for (i in seq_len(n_curr)) {
        nm <- input[[paste0("dept_name_", i)]]
        xv <- input[[paste0("coord_x_", i)]]
        yv <- input[[paste0("coord_y_", i)]]
        
        names_vec[i] <- if (!is.null(nm) && nzchar(trimws(nm))) trimws(nm) else {
          if (i <= length(fallback$names)) fallback$names[i] else paste0("D", i)
        }
        x_vec[i] <- if (!is.null(xv) && !is.na(xv)) as.numeric(xv) else {
          if (i <= length(fallback$x)) fallback$x[i] else 0
        }
        y_vec[i] <- if (!is.null(yv) && !is.na(yv)) as.numeric(yv) else {
          if (i <= length(fallback$y)) fallback$y[i] else 0
        }
        
        for (j in seq_len(n_curr)) {
          if (i != j) {
            fv <- input[[paste0("flow_", i, "_", j)]]
            flow_mat[i, j] <- if (!is.null(fv) && !is.na(fv)) as.numeric(fv) else {
              if (i <= nrow(fallback$flow) && j <= ncol(fallback$flow)) fallback$flow[i, j] else 0
            }
          }
        }
      }
      
      uc <- if (!is.null(input$unit_cost) && !is.na(input$unit_cost) && input$unit_cost > 0) {
        as.numeric(input$unit_cost)
      } else {
        1
      }
      
      list(names = names_vec, x = x_vec, y = y_vec, flow = flow_mat, unit_cost = uc)
    }
    
    apply_loaded_dataset <- function(res, source_label) {
      uc <- if (!is.null(input$unit_cost) && !is.na(input$unit_cost) && input$unit_cost > 0) {
        as.numeric(input$unit_cost)
      } else {
        1
      }
      res$unit_cost <- uc
      
      rv$table_data <- res
      rv$active_data <- res
      updateNumericInput(session, "n_depts", value = length(res$names))
      rv$ui_trigger <- rv$ui_trigger + 1
      rv$upload_status <- list(
        type = "success",
        text = paste0("Loaded ", length(res$names), " departments from ", source_label, ".")
      )
    }
    
    # Single file upload (.xlsx / .xls / .csv)
    observeEvent(input$upload_file, {
      req(input$upload_file)
      res <- tryCatch(
        pe_parse_uploaded_file(input$upload_file$datapath, input$upload_file$name),
        error = function(e) e
      )
      if (inherits(res, "error")) {
        rv$upload_status <- list(type = "danger", text = paste("File error:", conditionMessage(res)))
        return()
      }
      apply_loaded_dataset(res, paste0("'", input$upload_file$name, "'"))
    })
    
    # Two separate files upload (Centroids + Flow Matrix)
    observeEvent(list(input$upload_coords, input$upload_flow), {
      if (is.null(input$upload_coords) || is.null(input$upload_flow)) {
        if (!is.null(input$upload_coords) || !is.null(input$upload_flow)) {
          rv$upload_status <- list(
            type = "info",
            text = "Please upload both the Centroids file and the Flow Matrix file."
          )
        }
        return()
      }
      res <- tryCatch({
        df_c <- pe_read_single_df(input$upload_coords$datapath, input$upload_coords$name)
        df_f <- pe_read_single_df(input$upload_flow$datapath, input$upload_flow$name)
        pe_parse_two_tables(df_c, df_f)
      }, error = function(e) e)
      
      if (inherits(res, "error")) {
        rv$upload_status <- list(type = "danger", text = paste("File error:", conditionMessage(res)))
        return()
      }
      apply_loaded_dataset(
        res,
        paste0("'", input$upload_coords$name, "' & '", input$upload_flow$name, "'")
      )
    }, ignoreInit = TRUE)
    
    output$upload_status_ui <- renderUI({
      st <- rv$upload_status
      if (is.null(st)) return(NULL)
      div(
        class = paste0("alert alert-", st$type),
        style = "margin-top: 8px; margin-bottom: 0; padding: 6px 10px; font-size: 12px;",
        st$text
      )
    })
    
    # Resize tables when department count changes
    observeEvent(input$n_depts, {
      req(input$n_depts)
      new_n <- suppressWarnings(as.integer(input$n_depts))
      if (is.na(new_n) || new_n < 2 || new_n > 20) return()
      
      old_n <- length(rv$table_data$names)
      if (new_n == old_n) return()
      
      curr <- read_current_inputs(old_n, rv$table_data)
      keep <- min(old_n, new_n)
      
      new_names <- ifelse(seq_len(new_n) <= length(LETTERS), LETTERS[seq_len(new_n)], paste0("D", seq_len(new_n)))
      new_names[seq_len(keep)] <- curr$names[seq_len(keep)]
      
      new_x <- rep(0, new_n)
      new_y <- rep(0, new_n)
      new_x[seq_len(keep)] <- curr$x[seq_len(keep)]
      new_y[seq_len(keep)] <- curr$y[seq_len(keep)]
      
      new_flow <- matrix(0, nrow = new_n, ncol = new_n)
      new_flow[seq_len(keep), seq_len(keep)] <- curr$flow[seq_len(keep), seq_len(keep)]
      
      rv$table_data <- list(
        names = new_names,
        x = new_x,
        y = new_y,
        flow = new_flow,
        unit_cost = curr$unit_cost
      )
      rv$ui_trigger <- rv$ui_trigger + 1
    }, ignoreInit = TRUE)
    
    # Load CRAFT Example 10.4 from lecture slides
    observeEvent(input$load_example, {
      ex_data <- get_slide_example_10_4()
      rv$table_data <- ex_data
      rv$active_data <- ex_data
      rv$upload_status <- NULL
      updateNumericInput(session, "n_depts", value = length(ex_data$names))
      updateNumericInput(session, "unit_cost", value = ex_data$unit_cost)
      rv$ui_trigger <- rv$ui_trigger + 1
    })
    
    # Clear table values
    observeEvent(input$clear_btn, {
      n_curr <- length(rv$table_data$names)
      blank <- list(
        names = ifelse(seq_len(n_curr) <= length(LETTERS), LETTERS[seq_len(n_curr)], paste0("D", seq_len(n_curr))),
        x = rep(0, n_curr),
        y = rep(0, n_curr),
        flow = matrix(0, nrow = n_curr, ncol = n_curr),
        unit_cost = 1
      )
      rv$table_data <- blank
      rv$active_data <- NULL
      rv$upload_status <- NULL
      updateNumericInput(session, "unit_cost", value = 1)
      rv$ui_trigger <- rv$ui_trigger + 1
    })
    
    # Run Pairwise Exchange with current UI values
    observeEvent(input$run_btn, {
      n_curr <- length(rv$table_data$names)
      curr <- read_current_inputs(n_curr, rv$table_data)
      rv$table_data <- curr
      rv$active_data <- curr
    })
    
    # Editable centroids table
    output$coords_ui <- renderUI({
      rv$ui_trigger
      td <- isolate(rv$table_data)
      n <- length(td$names)
      
      rows <- lapply(seq_len(n), function(i) {
        tags$tr(
          tags$td(textInput(ns(paste0("dept_name_", i)), label = NULL, value = td$names[i])),
          tags$td(numericInput(ns(paste0("coord_x_", i)), label = NULL, value = td$x[i], step = 1)),
          tags$td(numericInput(ns(paste0("coord_y_", i)), label = NULL, value = td$y[i], step = 1))
        )
      })
      
      tags$table(
        class = "table table-bordered table-condensed pe-input-table",
        tags$thead(
          tags$tr(
            tags$th("Dept"),
            tags$th("X"),
            tags$th("Y")
          )
        ),
        tags$tbody(rows)
      )
    })
    
    # Editable flow matrix
    output$flow_ui <- renderUI({
      rv$ui_trigger
      td <- isolate(rv$table_data)
      n <- length(td$names)
      
      header_cells <- c(
        list(tags$th("From \\ To")),
        lapply(seq_len(n), function(j) tags$th(td$names[j]))
      )
      
      rows <- lapply(seq_len(n), function(i) {
        cells <- c(
          list(tags$th(td$names[i])),
          lapply(seq_len(n), function(j) {
            if (i == j) {
              tags$td(style = "background-color: #F1F5F9; color: #94A3B8;", "\u2014")
            } else {
              tags$td(
                numericInput(
                  ns(paste0("flow_", i, "_", j)),
                  label = NULL,
                  value = td$flow[i, j],
                  min = 0,
                  step = 1
                )
              )
            }
          })
        )
        tags$tr(cells)
      })
      
      tags$table(
        class = "table table-bordered table-condensed pe-input-table",
        tags$thead(tags$tr(header_cells)),
        tags$tbody(rows)
      )
    })
    
    # Solve Pairwise Exchange
    solution <- reactive({
      req(rv$active_data)
      d <- rv$active_data
      validate(
        need(length(d$names) >= 2, "Please enter at least 2 departments."),
        need(all(!is.na(d$x)) && all(!is.na(d$y)), "All centroid coordinates must be valid numbers."),
        need(all(d$flow >= 0), "Flow values must be non-negative.")
      )
      run_pairwise_exchange(d$names, d$x, d$y, d$flow, d$unit_cost)
    })
    
    # Top KPI cards
    output$summary_ui <- renderUI({
      if (is.null(rv$active_data)) {
        return(div(
          class = "alert alert-info",
          "Upload an Excel/CSV file, load the slide example, or enter values manually on the left, then click 'Run Pairwise Exchange'."
        ))
      }
      res <- solution()
      init_c <- res$init_eval$total_cost
      final_c <- res$final_eval$total_cost
      saving <- init_c - final_c
      pct <- if (init_c > 0) 100 * saving / init_c else 0
      n_swaps <- nrow(res$cost_path) - 1
      
      fluidRow(
        column(
          3,
          div(
            class = "pe-kpi-card",
            div(class = "pe-kpi-label", "Initial Cost"),
            div(class = "pe-kpi-value", formatC(init_c, format = "f", digits = 2, big.mark = ","))
          )
        ),
        column(
          3,
          div(
            class = "pe-kpi-card",
            div(class = "pe-kpi-label", "Final Cost"),
            div(class = "pe-kpi-value", style = "color: #059669;", formatC(final_c, format = "f", digits = 2, big.mark = ","))
          )
        ),
        column(
          3,
          div(
            class = "pe-kpi-card",
            div(class = "pe-kpi-label", "Total Reduction"),
            div(
              class = "pe-kpi-value",
              style = "color: #2563EB;",
              paste0(formatC(saving, format = "f", digits = 2, big.mark = ","), " (", round(pct, 1), "%)")
            )
          )
        ),
        column(
          3,
          div(
            class = "pe-kpi-card",
            div(class = "pe-kpi-label", "Exchanges Applied"),
            div(class = "pe-kpi-value", n_swaps)
          )
        )
      )
    })
    
    # Cost trajectory summary table
    output$iter_summary_table <- renderTable({
      res <- solution()
      df <- res$cost_path
      colnames(df) <- c("Iteration", "Action", "Total Cost", "Change")
      df
    }, striped = TRUE, bordered = TRUE, hover = TRUE, digits = 2)
    
    # Detailed candidate exchanges for EVERY iteration
    output$iterations_detail_ui <- renderUI({
      res <- solution()
      
      iter_boxes <- lapply(res$history, function(h) {
        cands <- h$candidates
        
        body_rows <- lapply(seq_len(nrow(cands)), function(r) {
          is_best <- identical(cands$Status[r], "Best Exchange (Applied)")
          delta_str <- sprintf("%+.2f", cands$Change[r])
          tags$tr(
            class = if (is_best) "pe-row-best" else NULL,
            tags$td(cands$Pair[r]),
            tags$td(formatC(cands$New_Cost[r], format = "f", digits = 2, big.mark = ",")),
            tags$td(delta_str),
            tags$td(cands$Status[r])
          )
        })
        
        div(
          class = "pe-iter-box",
          tags$h5(
            style = "margin-top: 0; font-weight: 700;",
            paste0(
              "Iteration ", h$iteration,
              " \u2014 Starting Cost: ", formatC(h$start_cost, format = "f", digits = 2, big.mark = ","),
              " | Decision: ", h$applied_pair
            )
          ),
          tags$table(
            class = "table table-bordered table-condensed",
            style = "margin-bottom: 6px;",
            tags$thead(
              tags$tr(
                tags$th("Candidate Exchange"),
                tags$th("Evaluated Cost"),
                tags$th("Change (vs. Current)"),
                tags$th("Status")
              )
            ),
            tags$tbody(body_rows)
          )
        )
      })
      
      tagList(iter_boxes)
    })
    
    # Plots
    output$layout_plot <- renderPlot({
      res <- solution()
      par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3.5, 1.5))
      pe_draw_layout(
        res$init_coords, res$flow,
        paste0("Initial Layout (Cost = ", formatC(res$init_eval$total_cost, format = "f", digits = 2, big.mark = ","), ")")
      )
      pe_draw_layout(
        res$final_coords, res$flow,
        paste0("Final Layout (Cost = ", formatC(res$final_eval$total_cost, format = "f", digits = 2, big.mark = ","), ")")
      )
    })
    
    output$cost_plot <- renderPlot({
      res <- solution()
      cp <- res$cost_path
      plot(
        cp$Iteration, cp$Total_Cost,
        type = "b", pch = 19, lwd = 2.5, col = "#2563EB",
        xaxt = "n",
        xlab = "Iteration", ylab = "Total Cost (Flow x Distance x Unit Cost)",
        main = "Total Cost Reduction Over Iterations"
      )
      axis(1, at = cp$Iteration, labels = cp$Iteration)
      grid(col = "#E5E7EB", lty = 1)
      text(
        cp$Iteration, cp$Total_Cost,
        labels = formatC(cp$Total_Cost, format = "f", digits = 1, big.mark = ","),
        pos = 3, cex = 0.9, font = 2, col = "#0F172A"
      )
    })
    
    # Matrices tables
    output$init_coords_table <- renderTable({
      solution()$init_coords
    }, striped = TRUE, bordered = TRUE, digits = 2)
    
    output$final_coords_table <- renderTable({
      solution()$final_coords
    }, striped = TRUE, bordered = TRUE, digits = 2)
    
    output$init_dist_table <- renderTable({
      res <- solution()
      pe_format_dist_table(res$init_eval$dist_mat, res$names)
    }, striped = TRUE, bordered = TRUE, digits = 2)
    
    output$init_cost_table <- renderTable({
      res <- solution()
      pe_format_cost_table(res$init_eval$cost_mat, res$names)
    }, striped = TRUE, bordered = TRUE, digits = 2)
    
    output$final_dist_table <- renderTable({
      res <- solution()
      pe_format_dist_table(res$final_eval$dist_mat, res$names)
    }, striped = TRUE, bordered = TRUE, digits = 2)
    
    output$final_cost_table <- renderTable({
      res <- solution()
      pe_format_cost_table(res$final_eval$cost_mat, res$names)
    }, striped = TRUE, bordered = TRUE, digits = 2)
  })
}