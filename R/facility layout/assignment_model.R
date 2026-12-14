# Facility Layout - Assignment Model (Hungarian Method)
# Save as: R/assignment_model.R

# ------------------------------------------------------------------------------
# Helper 1: Exact O(n^3) Hungarian Algorithm (Minimization) in Base R
# ------------------------------------------------------------------------------
solve_hungarian <- function(cost_mat) {
  n <- nrow(cost_mat)
  if (n == 0L) return(integer(0))
  if (n == 1L) return(1L)
  
  dummy <- n + 1L
  u <- numeric(n)
  v <- numeric(n + 1L)
  p <- integer(n + 1L)
  way <- integer(n + 1L)
  
  for (i in seq_len(n)) {
    p[dummy] <- i
    j0 <- dummy
    minv <- rep(Inf, n + 1L)
    used <- rep(FALSE, n + 1L)
    
    repeat {
      used[j0] <- TRUE
      i0 <- p[j0]
      delta <- Inf
      j1 <- 0L
      
      for (j in seq_len(n)) {
        if (!used[j]) {
          cur <- cost_mat[i0, j] - u[i0] - v[j]
          if (cur < minv[j]) {
            minv[j] <- cur
            way[j] <- j0
          }
          if (minv[j] < delta) {
            delta <- minv[j]
            j1 <- j
          }
        }
      }
      
      for (j in seq_len(n + 1L)) {
        if (used[j]) {
          u[p[j]] <- u[p[j]] + delta
          v[j] <- v[j] - delta
        } else {
          minv[j] <- minv[j] - delta
        }
      }
      
      j0 <- j1
      if (p[j0] == 0L) break
    }
    
    repeat {
      j1 <- way[j0]
      p[j0] <- p[j1]
      j0 <- j1
      if (j0 == dummy) break
    }
  }
  
  assignment <- integer(n)
  for (j in seq_len(n)) {
    assignment[p[j]] <- j
  }
  assignment
}

# ------------------------------------------------------------------------------
# Helper 2: Parse raw character matrix (numbers + "M" prohibited pairs)
# ------------------------------------------------------------------------------
parse_assignment_matrix <- function(raw_mat, row_names, col_names) {
  m <- nrow(raw_mat)
  n <- ncol(raw_mat)
  
  if (m > n) {
    return(list(
      ok = FALSE,
      error = paste0(
        "There are more machines (", m, ") than locations (", n, "). ",
        "Every machine must be assigned to a unique location (Machines <= Locations)."
      )
    ))
  }
  
  num_mat <- matrix(NA_real_, nrow = m, ncol = n)
  prohibited <- matrix(FALSE, nrow = m, ncol = n)
  
  for (i in seq_len(m)) {
    for (j in seq_len(n)) {
      val_str <- trimws(as.character(raw_mat[i, j]))
      if (is.na(val_str) || val_str == "") {
        return(list(
          ok = FALSE,
          error = paste0("Empty cell at ", row_names[i], " - ", col_names[j],
                         ". Enter a numeric cost or 'M' for not allowed.")
        ))
      }
      
      upper_val <- toupper(val_str)
      if (upper_val %in% c("M", "X", "-", "NA", "INF", "INFINITY")) {
        prohibited[i, j] <- TRUE
      } else {
        # Allow comma decimal separator as a convenience
        val_clean <- gsub(",", ".", val_str, fixed = TRUE)
        val_num <- suppressWarnings(as.numeric(val_clean))
        if (is.na(val_num) || !is.finite(val_num)) {
          return(list(
            ok = FALSE,
            error = paste0("Invalid entry '", val_str, "' at ",
                           row_names[i], " - ", col_names[j],
                           ". Use a finite number or 'M'.")
          ))
        }
        num_mat[i, j] <- val_num
      }
    }
  }
  
  # Add dummy machines if locations > machines
  n_dummy <- n - m
  full_row_names <- row_names
  full_num <- num_mat
  full_prohib <- prohibited
  
  if (n_dummy > 0L) {
    dummy_names <- paste("Dummy Machine", seq_len(n_dummy))
    full_row_names <- c(row_names, dummy_names)
    full_num <- rbind(num_mat, matrix(0, nrow = n_dummy, ncol = n))
    full_prohib <- rbind(prohibited, matrix(FALSE, nrow = n_dummy, ncol = n))
  }
  
  rownames(full_num) <- full_row_names
  colnames(full_num) <- col_names
  rownames(full_prohib) <- full_row_names
  colnames(full_prohib) <- col_names
  
  # Safe finite Big-M value
  finite_vals <- full_num[!full_prohib]
  if (length(finite_vals) == 0L) {
    return(list(ok = FALSE, error = "All machine-location pairs are marked as 'M'. No feasible assignment exists."))
  }
  
  big_M <- max(1e5, sum(abs(finite_vals)) * 100 + 1e5)
  solver_mat <- full_num
  solver_mat[full_prohib] <- big_M
  
  # Solve with Hungarian algorithm
  assign_cols <- solve_hungarian(solver_mat)
  
  # Feasibility check: no real machine can be assigned to a prohibited ('M') cell
  for (i in seq_len(m)) {
    if (full_prohib[i, assign_cols[i]]) {
      return(list(
        ok = FALSE,
        error = "No feasible assignment exists under the current 'M' (not allowed) restrictions."
      ))
    }
  }
  
  # Compute display matrices for Hungarian reduction steps
  row_red <- full_num
  for (i in seq_len(n)) {
    allowed_idx <- which(!full_prohib[i, ])
    if (length(allowed_idx) > 0L) {
      r_min <- min(row_red[i, allowed_idx])
      row_red[i, allowed_idx] <- row_red[i, allowed_idx] - r_min
    }
  }
  
  col_red <- row_red
  for (j in seq_len(n)) {
    allowed_idx <- which(!full_prohib[, j])
    if (length(allowed_idx) > 0L) {
      c_min <- min(col_red[allowed_idx, j])
      col_red[allowed_idx, j] <- col_red[allowed_idx, j] - c_min
    }
  }
  
  assigned_costs <- vapply(seq_len(n), function(i) full_num[i, assign_cols[i]], numeric(1))
  total_cost <- sum(assigned_costs[seq_len(m)])
  
  list(
    ok = TRUE,
    m_orig = m,
    n_loc = n,
    n_dummy = n_dummy,
    row_names = full_row_names,
    col_names = col_names,
    cost_mat = full_num,
    prohibited = full_prohib,
    row_red = row_red,
    col_red = col_red,
    assignment = assign_cols,
    assigned_costs = assigned_costs,
    total_cost = total_cost
  )
}

format_step_table <- function(mat, prohib) {
  out <- matrix("", nrow = nrow(mat), ncol = ncol(mat))
  for (i in seq_len(nrow(mat))) {
    for (j in seq_len(ncol(mat))) {
      out[i, j] <- if (prohib[i, j]) "M" else format(round(mat[i, j], 2), trim = TRUE)
    }
  }
  df <- as.data.frame(out, stringsAsFactors = FALSE)
  colnames(df) <- colnames(mat)
  cbind(Machine = rownames(mat), df, stringsAsFactors = FALSE)
}

# ------------------------------------------------------------------------------
# Shiny Module UI
# ------------------------------------------------------------------------------
assignment_model_ui <- function(id) {
  ns <- NS(id)
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      h4("Assignment Model Settings"),
      radioButtons(
        ns("input_mode"),
        "Data Input Method",
        choices = c(
          "Manual Matrix Entry" = "manual",
          "Upload Excel / CSV File" = "upload"
        ),
        selected = "manual"
      ),
      
      conditionalPanel(
        condition = sprintf("input['%s'] == 'manual'", ns("input_mode")),
        fluidRow(
          column(6, numericInput(ns("n_machines"), "Machines (rows)", value = 4, min = 2, max = 12, step = 1)),
          column(6, numericInput(ns("n_locations"), "Locations (cols)", value = 4, min = 2, max = 12, step = 1))
        ),
        textInput(
          ns("machine_names"),
          "Machine names (optional, comma-separated)",
          placeholder = "e.g. M1, M2, M3, M4"
        ),
        textInput(
          ns("location_names"),
          "Location names (optional, comma-separated)",
          placeholder = "e.g. L1, L2, L3, L4"
        ),
        helpText("Enter numeric costs in the table below. Type 'M' for prohibited (not allowed) pairs."),
        div(
          style = "margin-bottom: 10px;",
          actionButton(ns("ex_square"), "4x4 Example (with M)", class = "btn-default btn-sm"),
          actionButton(ns("ex_dummy"), "3x4 Example (Dummy + M)", class = "btn-default btn-sm")
        )
      ),
      
      conditionalPanel(
        condition = sprintf("input['%s'] == 'upload'", ns("input_mode")),
        fileInput(
          ns("file_upload"),
          "Upload Cost Matrix (.xlsx or .csv)",
          accept = c(".xlsx", ".xls", ".csv")
        ),
        checkboxInput(ns("first_col_names"), "First column contains machine names", value = TRUE),
        helpText("Format: Rows = Machines, Columns = Locations. Use 'M' in cells that are not allowed.")
      ),
      
      hr(),
      actionButton(ns("solve_btn"), "Solve Assignment", class = "btn-primary", width = "100%")
    ),
    
    mainPanel(
      width = 8,
      conditionalPanel(
        condition = sprintf("input['%s'] == 'manual'", ns("input_mode")),
        h4("Cost Matrix Input"),
        div(style = "overflow-x: auto; margin-bottom: 15px;", uiOutput(ns("matrix_ui")))
      ),
      
      uiOutput(ns("status_banner")),
      
      tabsetPanel(
        id = ns("result_tabs"),
        tabPanel(
          "Optimal Assignment",
          br(),
          uiOutput(ns("summary_box")),
          h4("Optimal Machine-to-Location Assignment"),
          tableOutput(ns("assignment_table")),
          h4("Assignment Matrix Visualization"),
          plotOutput(ns("assignment_plot"), height = "420px")
        ),
        tabPanel(
          "Hungarian Method Steps",
          br(),
          h4("1. Balanced Cost Matrix (with Dummy Machines if Needed)"),
          tableOutput(ns("step_balanced")),
          h4("2. After Row Reduction"),
          tableOutput(ns("step_row_red")),
          h4("3. After Column Reduction"),
          tableOutput(ns("step_col_red"))
        )
      )
    )
  )
}

# ------------------------------------------------------------------------------
# Shiny Module Server
# ------------------------------------------------------------------------------
assignment_model_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Default 4x4 example (contains prohibited pair 'M')
    ex_square_mat <- matrix(
      c("14", "5",  "8",  "7",
        "2",  "M",  "6",  "5",
        "7",  "8",  "3",  "9",
        "2",  "4",  "6",  "M"),
      nrow = 4, byrow = TRUE
    )
    
    # 3x4 example (requires 1 dummy machine + has prohibited pairs 'M')
    ex_dummy_mat <- matrix(
      c("12", "18", "M",  "15",
        "14", "10", "16", "11",
        "M",  "13", "9",  "14"),
      nrow = 3, byrow = TRUE
    )
    
    preset_mat <- reactiveVal(ex_square_mat)
    preset_ver <- reactiveVal(1L)
    last_applied_ver <- reactiveVal(0L)
    
    observeEvent(input$ex_square, {
      preset_mat(ex_square_mat)
      preset_ver(preset_ver() + 1L)
      updateNumericInput(session, "n_machines", value = 4)
      updateNumericInput(session, "n_locations", value = 4)
      updateTextInput(session, "machine_names", value = "Machine A, Machine B, Machine C, Machine D")
      updateTextInput(session, "location_names", value = "Loc 1, Loc 2, Loc 3, Loc 4")
    })
    
    observeEvent(input$ex_dummy, {
      preset_mat(ex_dummy_mat)
      preset_ver(preset_ver() + 1L)
      updateNumericInput(session, "n_machines", value = 3)
      updateNumericInput(session, "n_locations", value = 4)
      updateTextInput(session, "machine_names", value = "Lathe, Mill, Drill")
      updateTextInput(session, "location_names", value = "Bay 1, Bay 2, Bay 3, Bay 4")
    })
    
    get_names <- function(text_val, count, prefix) {
      defaults <- paste0(prefix, seq_len(count))
      if (is.null(text_val) || trimws(text_val) == "") return(defaults)
      parts <- trimws(strsplit(text_val, ",", fixed = TRUE)[[1]])
      parts <- parts[parts != ""]
      if (length(parts) >= count) {
        parts[seq_len(count)]
      } else {
        c(parts, defaults[(length(parts) + 1L):count])
      }
    }
    
    # Dynamic input grid for manual cost matrix entry
    output$matrix_ui <- renderUI({
      req(input$n_machines, input$n_locations)
      m <- max(1L, min(12L, as.integer(input$n_machines)))
      n <- max(1L, min(12L, as.integer(input$n_locations)))
      p_ver <- preset_ver()
      pm <- isolate(preset_mat())
      
      use_preset <- !is.null(pm) &&
        nrow(pm) == m && ncol(pm) == n &&
        p_ver > isolate(last_applied_ver())
      
      if (use_preset) {
        last_applied_ver(p_ver)
      }
      
      r_names <- get_names(input$machine_names, m, "M")
      c_names <- get_names(input$location_names, n, "L")
      
      header_cells <- c(
        list(tags$th(style = "padding: 6px; text-align: left;", "Machine \\ Location")),
        lapply(seq_len(n), function(j) {
          tags$th(style = "padding: 6px; text-align: center;", c_names[j])
        })
      )
      
      body_rows <- lapply(seq_len(m), function(i) {
        row_cells <- lapply(seq_len(n), function(j) {
          cell_id <- paste0("cell_", i, "_", j)
          val <- if (use_preset) {
            pm[i, j]
          } else {
            existing <- isolate(input[[cell_id]])
            if (is.null(existing)) "0" else existing
          }
          tags$td(
            style = "padding: 3px;",
            tags$div(
              style = "width: 78px;",
              textInput(ns(cell_id), label = NULL, value = val, width = "78px")
            )
          )
        })
        tags$tr(
          tags$td(style = "padding: 6px; font-weight: 600; white-space: nowrap;", r_names[i]),
          row_cells
        )
      })
      
      tags$table(
        class = "table table-bordered table-condensed",
        style = "width: auto; margin-bottom: 0;",
        tags$thead(tags$tr(header_cells)),
        tags$tbody(body_rows)
      )
    })
    
    # Solve when button is clicked
    solution <- eventReactive(input$solve_btn, {
      if (input$input_mode == "manual") {
        req(input$n_machines, input$n_locations)
        m <- max(1L, min(12L, as.integer(input$n_machines)))
        n <- max(1L, min(12L, as.integer(input$n_locations)))
        
        r_names <- get_names(input$machine_names, m, "M")
        c_names <- get_names(input$location_names, n, "L")
        
        raw_mat <- matrix("", nrow = m, ncol = n)
        for (i in seq_len(m)) {
          for (j in seq_len(n)) {
            val <- input[[paste0("cell_", i, "_", j)]]
            raw_mat[i, j] <- if (is.null(val)) "" else as.character(val)
          }
        }
        parse_assignment_matrix(raw_mat, r_names, c_names)
        
      } else {
        if (is.null(input$file_upload)) {
          return(list(ok = FALSE, error = "Please upload an Excel (.xlsx) or CSV (.csv) file first."))
        }
        
        path <- input$file_upload$datapath
        ext <- tolower(tools::file_ext(input$file_upload$name))
        
        df <- tryCatch({
          if (ext %in% c("xlsx", "xls")) {
            as.data.frame(readxl::read_excel(path, col_types = "text"), stringsAsFactors = FALSE)
          } else if (ext == "csv") {
            first_line <- readLines(path, n = 1, warn = FALSE)
            sep_char <- if (length(first_line) > 0 &&
                            grepl(";", first_line, fixed = TRUE) &&
                            !grepl(",", first_line, fixed = TRUE)) ";" else ","
            utils::read.csv(
              path, sep = sep_char, header = TRUE,
              colClasses = "character", stringsAsFactors = FALSE, check.names = FALSE
            )
          } else {
            stop("Unsupported file extension. Please upload .xlsx, .xls, or .csv.")
          }
        }, error = function(e) {
          return(list(.read_error = conditionMessage(e)))
        })
        
        if (is.list(df) && !is.data.frame(df) && !is.null(df$.read_error)) {
          return(list(ok = FALSE, error = paste("File read error:", df$.read_error)))
        }
        
        if (nrow(df) == 0L || ncol(df) == 0L) {
          return(list(ok = FALSE, error = "Uploaded file is empty."))
        }
        
        if (isTRUE(input$first_col_names)) {
          if (ncol(df) < 2L) {
            return(list(ok = FALSE, error = "File must have at least one machine-name column and one location column."))
          }
          r_names <- as.character(df[[1]])
          raw_df <- df[, -1, drop = FALSE]
        } else {
          r_names <- paste0("M", seq_len(nrow(df)))
          raw_df <- df
        }
        
        c_names <- colnames(raw_df)
        raw_mat <- as.matrix(raw_df)
        parse_assignment_matrix(raw_mat, r_names, c_names)
      }
    })
    
    # Status / Error Banner
    output$status_banner <- renderUI({
      if (input$solve_btn == 0L) {
        return(div(
          class = "alert alert-info",
          "Enter or upload your cost matrix and click ", strong("Solve Assignment"),
          " to find the optimal allocation using the Hungarian method."
        ))
      }
      
      res <- solution()
      if (!isTRUE(res$ok)) {
        return(div(class = "alert alert-danger", strong("Error: "), res$error))
      }
      
      if (res$n_dummy > 0L) {
        return(div(
          class = "alert alert-warning",
          sprintf(
            "More locations (%d) than machines (%d): %d dummy machine(s) with zero cost were automatically added to balance the matrix.",
            res$n_loc, res$m_orig, res$n_dummy
          )
        ))
      }
      NULL
    })
    
    # Summary KPI Box
    output$summary_box <- renderUI({
      req(input$solve_btn > 0L)
      res <- solution()
      req(isTRUE(res$ok))
      
      div(
        style = "background-color: #f4f8fb; border-left: 4px solid #2c7fb8; padding: 12px 16px; margin-bottom: 15px;",
        tags$h4(style = "margin-top: 0; color: #1d4e89;",
                paste("Optimal Total Cost:", format(round(res$total_cost, 2), big.mark = ","))),
        tags$p(style = "margin-bottom: 0;",
               sprintf("Machines: %d | Locations: %d | Dummy Machines Added: %d",
                       res$m_orig, res$n_loc, res$n_dummy))
      )
    })
    
    # Optimal Assignment Table
    output$assignment_table <- renderTable({
      req(input$solve_btn > 0L)
      res <- solution()
      req(isTRUE(res$ok))
      
      n <- res$n_loc
      types <- ifelse(seq_len(n) <= res$m_orig, "Real", "Dummy (Unoccupied)")
      
      df <- data.frame(
        Machine = res$row_names,
        `Assigned Location` = res$col_names[res$assignment],
        Cost = round(res$assigned_costs, 2),
        Status = types,
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      
      total_row <- data.frame(
        Machine = "TOTAL COST",
        `Assigned Location` = "",
        Cost = round(res$total_cost, 2),
        Status = "",
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      
      rbind(df, total_row)
    }, striped = TRUE, bordered = TRUE, hover = TRUE)
    
    # Visualization Plot (Base R - no extra graphics packages needed)
    output$assignment_plot <- renderPlot({
      req(input$solve_btn > 0L)
      res <- solution()
      req(isTRUE(res$ok))
      
      n <- res$n_loc
      par(mar = c(4.5, 7, 5, 2), xpd = TRUE)
      plot(
        NA, xlim = c(0.5, n + 0.5), ylim = c(0.5, n + 0.5),
        xlab = "", ylab = "", xaxt = "n", yaxt = "n", bty = "n",
        main = paste("Optimal Assignment Matrix — Total Cost:", round(res$total_cost, 2))
      )
      
      axis(3, at = seq_len(n), labels = res$col_names, tick = FALSE, cex.axis = 0.95, font = 2)
      axis(2, at = rev(seq_len(n)), labels = res$row_names, tick = FALSE, las = 2, cex.axis = 0.95, font = 2)
      
      for (i in seq_len(n)) {
        y <- n - i + 1
        is_dummy_row <- i > res$m_orig
        
        for (j in seq_len(n)) {
          is_assigned <- (res$assignment[i] == j)
          is_prohib <- res$prohibited[i, j]
          
          if (is_prohib) {
            fill_col <- "#f8d7da"
            border_col <- "#d9534f"
            txt_col <- "#a94442"
            lbl <- "M"
            lwd_val <- 1
            font_val <- 2
          } else if (is_assigned && !is_dummy_row) {
            fill_col <- "#d4edda"
            border_col <- "#2e7d32"
            txt_col <- "#1b5e20"
            lbl <- paste0(format(round(res$cost_mat[i, j], 2), trim = TRUE), "\n(Assigned)")
            lwd_val <- 2.5
            font_val <- 2
          } else if (is_assigned && is_dummy_row) {
            fill_col <- "#d1ecf1"
            border_col <- "#0c5460"
            txt_col <- "#0c5460"
            lbl <- "0\n(Unoccupied)"
            lwd_val <- 2
            font_val <- 2
          } else {
            fill_col <- if (is_dummy_row) "#f7f7f7" else "#ffffff"
            border_col <- "#cccccc"
            txt_col <- "#555555"
            lbl <- format(round(res$cost_mat[i, j], 2), trim = TRUE)
            lwd_val <- 1
            font_val <- 1
          }
          
          rect(j - 0.46, y - 0.46, j + 0.46, y + 0.46,
               col = fill_col, border = border_col, lwd = lwd_val)
          text(j, y, labels = lbl, col = txt_col, font = font_val, cex = 0.9)
        }
      }
      
      legend(
        "bottom", inset = c(0, -0.18), horiz = TRUE, bty = "n",
        legend = c("Optimal Assignment", "Dummy (Unoccupied)", "Not Allowed (M)"),
        fill = c("#d4edda", "#d1ecf1", "#f8d7da"),
        border = c("#2e7d32", "#0c5460", "#d9534f"),
        cex = 0.9
      )
    })
    
    # Hungarian Method Step Tables
    output$step_balanced <- renderTable({
      req(input$solve_btn > 0L)
      res <- solution()
      req(isTRUE(res$ok))
      format_step_table(res$cost_mat, res$prohibited)
    }, bordered = TRUE, striped = TRUE)
    
    output$step_row_red <- renderTable({
      req(input$solve_btn > 0L)
      res <- solution()
      req(isTRUE(res$ok))
      format_step_table(res$row_red, res$prohibited)
    }, bordered = TRUE, striped = TRUE)
    
    output$step_col_red <- renderTable({
      req(input$solve_btn > 0L)
      res <- solution()
      req(isTRUE(res$ok))
      format_step_table(res$col_red, res$prohibited)
    }, bordered = TRUE, striped = TRUE)
  })
}