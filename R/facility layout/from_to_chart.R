library(shiny)
library(readxl)

# =====================================================================
# Facility Layout - From-to chart
# Nahmias, Chapter 10, Section 10.2 (Example 10.2, Figures 10-3, 10-4, 10-5)
#
#   cost(i, j) = trips(i, j) x distance(i, j) x cost per unit distance
#
# Matrices are typed (or pasted from Excel) as plain text:
# one line per "From" department, one number per "To" department.
# =====================================================================

# ---- Matrix -> compact text: one line per row, right-aligned, one space between ----
ft_matrix_text <- function(m) {
  cells <- matrix(as.character(m), nrow = nrow(m), ncol = ncol(m))
  cells[] <- formatC(cells, width = max(nchar(cells)))
  paste(apply(cells, 1, paste, collapse = " "), collapse = "\n")
}

# ---- Example data: machine shop of Nahmias Example 10.2 ----
ft_ex_names <- c("Saws", "Milling", "Punch press", "Drills", "Lathes", "Sanders")

# Figure 10-4: materials handling trips per day (row = from, column = to)
ft_ex_trips_m <- matrix(c(
  0, 43, 26, 14, 40,  0,
  0,  0, 75, 60,  0, 23,
  0,  0,  0,  0, 45, 16,
  0, 22,  0,  0, 28,  0,
  0, 45,  0, 30,  0, 60,
  0, 12,  0,  0,  0,  0
), nrow = 6, byrow = TRUE)

# Figure 10-3: distances between department centres (feet)
ft_ex_dist_m <- matrix(c(
  0, 18, 40, 30, 65, 24,
  18,  0, 38, 75, 16, 30,
  40, 38,  0, 22, 38, 12,
  30, 75, 22,  0, 50, 46,
  65, 16, 38, 50,  0, 60,
  24, 30, 12, 46, 60,  0
), nrow = 6, byrow = TRUE)

ft_ex_trips <- ft_matrix_text(ft_ex_trips_m)
ft_ex_dist  <- ft_matrix_text(ft_ex_dist_m)

# ---- Helper: turn the text of a matrix into a numeric n x n matrix ----
# Returns the matrix, or a character string with an error message.
ft_parse_matrix <- function(txt, n, label) {
  lines <- strsplit(if (is.null(txt)) "" else txt, "\r?\n")[[1]]
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) != n) {
    return(paste0(label, ": expected ", n, " rows (one per department), found ",
                  length(lines), "."))
  }
  m <- matrix(0, nrow = n, ncol = n)
  for (i in seq_len(n)) {
    ln <- lines[i]
    if (grepl("\t", ln, fixed = TRUE)) {
      # Pasted from Excel: tabs separate the cells, decimal comma is allowed
      parts <- strsplit(ln, "\t", fixed = TRUE)[[1]]
      parts <- gsub(",", ".", trimws(parts), fixed = TRUE)
    } else {
      parts <- strsplit(trimws(ln), "[,; ]+")[[1]]
      parts <- trimws(parts)
    }
    if (length(parts) < n) parts <- c(parts, rep("", n - length(parts)))
    if (length(parts) != n) {
      return(paste0(label, ": row ", i, " has ", length(parts),
                    " values, expected ", n, "."))
    }
    parts[parts %in% c("", "-", "\u2013", "\u2014")] <- "0"
    v <- suppressWarnings(as.numeric(parts))
    if (anyNA(v)) {
      return(paste0(label, ": row ", i, " contains a value that is not a number."))
    }
    m[i, ] <- v
  }
  if (any(m < 0)) return(paste0(label, " cannot be negative."))
  diag(m) <- 0
  m
}

ft_fmt_money <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

ft_fmt_num <- function(x) {
  vapply(x, function(v) {
    if (abs(v - round(v)) < 1e-9) formatC(round(v), format = "d", big.mark = ",")
    else formatC(v, format = "f", digits = 2)
  }, character(1))
}


# ---- Helpers for reading .xlsx and .csv files ----
# A cell counts as text when it is not empty, not a dash and not a number.
ft_is_text <- function(x) {
  x <- trimws(x)
  nzchar(x) & !(x %in% c("-", "\u2013", "\u2014")) &
    is.na(suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE))))
}

# Read a sheet (.xlsx) or a whole file (.csv, separator "," or ";")
# as a plain character matrix, exactly as it is in the file.
ft_read_raw <- function(path, ext, sheet = 1) {
  if (ext == "xlsx") {
    df  <- suppressMessages(read_excel(path, sheet = sheet, col_names = FALSE,
                                       col_types = "text"))
    raw <- as.matrix(as.data.frame(df, stringsAsFactors = FALSE))
  } else {
    # The file is read as bytes and split by hand (no file connection, no
    # fileEncoding argument), so it works the same on Windows, Mac and Linux.
    bytes <- readBin(path, what = "raw", n = file.info(path)$size)
    if (length(bytes) >= 3 && all(bytes[1:3] == as.raw(c(0xef, 0xbb, 0xbf)))) {
      bytes <- bytes[-(1:3)]                       # remove the UTF-8 BOM that Excel adds
    }
    txt <- rawToChar(bytes)
    if (validUTF8(txt)) {
      Encoding(txt) <- "UTF-8"
    } else {                                       # old Windows (Turkish) CSV files
      out <- suppressWarnings(iconv(txt, "CP1254", "UTF-8"))
      txt <- if (is.na(out)) iconv(txt, "latin1", "UTF-8") else out
    }
    lines <- strsplit(txt, "\r\n|\n|\r")[[1]]
    lines <- lines[nzchar(trimws(lines))]
    if (length(lines) == 0) stop("The file is empty.")
    sep <- if (grepl(";", lines[1], fixed = TRUE)) ";" else ","
    cells <- lapply(lines, function(ln) {
      # the extra "x" keeps empty cells at the end of the line
      parts <- strsplit(paste0(ln, sep, "x"), sep, fixed = TRUE)[[1]]
      parts <- parts[-length(parts)]
      gsub("^\"|\"$", "", trimws(parts))
    })
    ncols <- max(lengths(cells))
    raw <- matrix("", nrow = length(cells), ncol = ncols)
    for (i in seq_along(cells)) raw[i, seq_along(cells[[i]])] <- cells[[i]]
  }
  raw[is.na(raw)] <- ""
  storage.mode(raw) <- "character"
  raw
}

# Turn the raw file content into a square numeric matrix.
# The first row (names) and the first column (names) are optional.
ft_raw_to_matrix <- function(raw) {
  keep_r <- apply(raw, 1, function(r) any(nzchar(trimws(r))))
  keep_c <- apply(raw, 2, function(cc) any(nzchar(trimws(cc))))
  raw <- raw[keep_r, keep_c, drop = FALSE]
  if (nrow(raw) < 2 || ncol(raw) < 2) {
    stop("The file must contain a matrix with at least two rows and two columns.")
  }
  header_row <- any(ft_is_text(raw[1, -1]))
  r0 <- if (header_row) 2 else 1
  name_col <- any(ft_is_text(raw[r0:nrow(raw), 1]))
  c0 <- if (name_col) 2 else 1
  
  body <- raw[r0:nrow(raw), c0:ncol(raw), drop = FALSE]
  nm <- NULL
  if (name_col) {
    nm <- trimws(raw[r0:nrow(raw), 1])
  } else if (header_row) {
    nm <- trimws(raw[1, c0:ncol(raw)])
  }
  
  body <- gsub(",", ".", trimws(body), fixed = TRUE)
  body[body %in% c("", "-", "\u2013", "\u2014")] <- "0"
  v <- suppressWarnings(as.numeric(body))
  if (anyNA(v)) stop("The matrix contains a value that is not a number.")
  m <- matrix(v, nrow = nrow(body), ncol = ncol(body))
  if (nrow(m) != ncol(m)) {
    stop(sprintf("The matrix must be square (found %d rows and %d columns).",
                 nrow(m), ncol(m)))
  }
  list(m = m, names = nm)
}


from_to_chart_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    # ---- Styling (CSS) ----
    tags$head(tags$style(HTML("@import url('https://fonts.googleapis.com/css2?family=Poppins:wght@400;600&display=swap');

      .ft-module {
        font-family: 'Poppins', 'Segoe UI', sans-serif; color: #26324A;
        font-size: 13px; padding-top: 28px; padding-bottom: 80px;
      }

      /* Left settings box */
      .ft-module .well {
        background: #F1F4F9; border: 1px solid #CBD5E3; border-top: 4px solid #2C3E63;
        border-radius: 10px; padding: 14px; box-shadow: none;
      }
      .ft-module .control-label { font-weight: 600; color: #2C3E63; font-size: 13px; }
      .ft-module .form-group { margin-bottom: 12px; }
      .ft-module .form-control {
        height: 32px; padding: 4px 10px; font-size: 13px;
        border-radius: 6px; border: 1px solid #CBD5E3; box-shadow: none;
      }
      .ft-module .form-control:focus { border-color: #4A6FA5; }
      .ft-module textarea.form-control {
        height: auto; font-family: Consolas, 'Courier New', monospace; font-size: 12px;
        white-space: pre; overflow-x: auto; line-height: 1.5; padding: 6px 8px;
        tab-size: 4; -moz-tab-size: 4;
      }
      .ft-module .btn-default {
        background: #2C3E63; color: #fff; border: none;
        height: 32px; padding: 4px 12px; font-size: 13px; border-radius: 6px 0 0 6px;
      }
      .ft-module .progress { height: 18px; margin-bottom: 0; }
      .ft-module .progress-bar { background-color: #E76F51; font-size: 11px; line-height: 18px; }

      /* Section titles inside the settings box */
      .ft-module .ft-section {
        font-weight: 600; font-size: 13.5px; color: #2C3E63;
        border-bottom: 2px solid #E76F51; padding-bottom: 2px;
        margin: 18px 0 10px 0; display: table;
      }

      /* Headings */
      .ft-module h3 {
        font-family: 'Poppins', sans-serif; font-weight: 600; font-size: 18px;
        color: #2C3E63; background: #F1F4F9; border-left: 4px solid #E76F51;
        padding: 8px 14px; border-radius: 6px; margin: 0 0 10px 0;
      }
      .ft-module h4 {
        font-family: 'Poppins', sans-serif; font-weight: 600; font-size: 15px;
        color: #2C3E63; margin: 18px 0 8px 0;
        display: table; border-bottom: 2px solid #E76F51; padding-bottom: 2px;
      }

      /* Tables */
      .ft-module table {
        width: auto; min-width: 360px; background: #fff; font-size: 12.5px;
        border-collapse: separate; border-spacing: 0;
      }
      .ft-module table th {
        background: #2C3E63; color: #fff; font-weight: 600; padding: 5px 12px;
        text-align: center; position: sticky; top: 0;
      }
      .ft-module table th:first-child { border-top-left-radius: 6px; }
      .ft-module table th:last-child  { border-top-right-radius: 6px; }
      .ft-module table td {
        padding: 4px 12px; text-align: center; border-top: 1px solid #E1E8F1;
      }
      .ft-module table tr:nth-child(even) td { background: #F6F8FB; }
      .ft-module table tr:hover td { background: #FCEDE8; }

      /* One small box per department */
      .ft-module .ft-dept .form-group { margin-bottom: 6px; }
      .ft-module .ft-dept .control-label { font-weight: 400; font-size: 12px; margin-bottom: 1px; }

      /* Highlighted (largest) cells inside the cost matrix */
      .ft-module .ft-hi {
        display: block; margin: -4px -12px; padding: 4px 12px;
        background: #F6C9BB; color: #8A2E14; font-weight: 600;
      }

      /* Scrollable table box */
      .ft-scroll {
        max-height: 360px; overflow-y: auto; overflow-x: auto; display: block;
        width: fit-content; max-width: 100%;
        border: 1px solid #CBD5E3; border-radius: 8px;
      }

      /* The app theme pads every plot box; remove it so the plot stays inside its frame */
      .ft-module .shiny-plot-output {
        padding: 0; box-sizing: border-box; overflow: hidden; margin-bottom: 4px;
      }
      .ft-module .shiny-plot-output img { display: block; max-width: 100%; }
      .ft-module .shiny-plot-output + .ft-note { margin-top: 10px; margin-bottom: 14px; }

      /* Plot legend */
      .ft-legend { font-size: 12px; margin: 2px 0 4px 0; color: #26324A; }
      .ft-dot {
        display: inline-block; width: 10px; height: 10px; border-radius: 2px;
        margin: 0 5px 0 16px; vertical-align: middle;
      }
      .ft-legend .ft-dot:first-child { margin-left: 0; }

      /* Small note */
      .ft-note { font-size: 11.5px; color: #6B7A94; margin-top: 4px; }
      .ft-warn { font-size: 11.5px; color: #B5472B; margin: 4px 0 8px 0; }
    "))),
    
    # ---- Page layout ----
    div(class = "ft-module",
        sidebarLayout(
          sidebarPanel(width = 3,
                       
                       # ---- Data ----
                       fileInput(ns("file_trips"), "Trips file (.xlsx or .csv)",
                                 accept = c(".xlsx", ".csv")),
                       fileInput(ns("file_dist"), "Distances file (.xlsx or .csv)",
                                 accept = c(".xlsx", ".csv")),
                       div(class = "ft-note",
                           "Each file holds one square matrix. The first row and first column ",
                           "(department names) are optional. An Excel file with two sheets ",
                           "(sheet 1 = trips, sheet 2 = distances) can be uploaded once, in the ",
                           "trips box."),
                       
                       checkboxInput(ns("use_example"),
                                     "Use example data (Nahmias, Example 10.2: machine shop)",
                                     value = TRUE),
                       
                       # ---- Departments ----
                       div(class = "ft-section", "Departments"),
                       numericInput(ns("n_dept"), "Number of departments",
                                    value = length(ft_ex_names), min = 2, max = 20, step = 1),
                       div(class = "ft-dept", uiOutput(ns("dept_inputs"))),
                       div(class = "ft-note",
                           "Type the name of each department in its own box. When you change the ",
                           "number, the two matrices below are resized (extra cells start at 0)."),
                       
                       # ---- Trips ----
                       div(class = "ft-section", "Trips between departments"),
                       textAreaInput(ns("trips_txt"), "Trips per period (row = from, column = to)",
                                     value = ft_ex_trips, rows = 7, width = "100%",
                                     resize = "vertical"),
                       div(class = "ft-note",
                           "One line per department, numbers separated by spaces, commas or tabs ",
                           "(you can paste a block from Excel). Use 0 or - for no flow. ",
                           "The diagonal is ignored."),
                       
                       # ---- Distances ----
                       div(class = "ft-section", "Distances between departments"),
                       textAreaInput(ns("dist_txt"), "Distance (row = from, column = to)",
                                     value = ft_ex_dist, rows = 7, width = "100%",
                                     resize = "vertical"),
                       checkboxInput(ns("symmetric"),
                                     "Distances are symmetric (use the upper triangle for both directions)",
                                     value = FALSE),
                       div(class = "ft-note",
                           "Leave this off for one-way aisles or conveyors, ",
                           "where distance from A to B differs from B to A."),
                       
                       # ---- Cost ----
                       div(class = "ft-section", "Cost and highlighting"),
                       numericInput(ns("unit_cost"),
                                    "Cost of moving one load one unit of distance",
                                    value = 0.20, min = 0, step = 0.01),
                       numericInput(ns("top_k"), "Highlight the largest cells (how many?)",
                                    value = 3, min = 1, step = 1)
          ),
          
          mainPanel(width = 9,
                    h3(textOutput(ns("title"))),
                    
                    # Plot legend sits ABOVE the plot
                    div(class = "ft-legend",
                        span(class = "ft-dot", style = "background:#E76F51;"), "Highlighted (largest) cells",
                        span(class = "ft-dot", style = "background:#2C3E63;"), "Other department pairs"
                    ),
                    plotOutput(ns("top_plot"), height = "320px"),
                    div(class = "ft-note", textOutput(ns("plot_note"))),
                    
                    h4("Cost matrix (trips \u00D7 distance \u00D7 cost per unit distance)"),
                    div(class = "ft-note", textOutput(ns("formula_note"))),
                    div(class = "ft-scroll", tableOutput(ns("cost_table"))),
                    div(class = "ft-warn", textOutput(ns("check_note"))),
                    
                    h4("Where is the money? (largest cells)"),
                    tableOutput(ns("top_table")),
                    
                    h4("Input: trips"),
                    div(class = "ft-scroll", tableOutput(ns("trips_table"))),
                    
                    h4("Input: distances"),
                    div(class = "ft-scroll", tableOutput(ns("dist_table")))
          )
        )
    )
  )
}

from_to_chart_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    # ---- Department names live in one place; the boxes are drawn from it ----
    names_store <- reactiveVal(ft_ex_names)
    
    # ---- Example data fills every input of the sidebar ----
    observeEvent(input$use_example, {
      if (isTRUE(input$use_example)) {
        names_store(ft_ex_names)
        updateNumericInput(session, "n_dept", value = length(ft_ex_names))
        updateTextAreaInput(session, "trips_txt", value = ft_ex_trips)
        updateTextAreaInput(session, "dist_txt", value = ft_ex_dist)
        updateCheckboxInput(session, "symmetric", value = FALSE)
        updateNumericInput(session, "unit_cost", value = 0.20)
        updateNumericInput(session, "top_k", value = 3)
      }
    }, ignoreInit = TRUE)
    
    # ---- File upload (.xlsx or .csv) ----
    to_text <- ft_matrix_text
    
    current_n <- function() length(names_store())
    
    # Put a matrix read from a file into the matching text box
    set_matrix <- function(res, target, warn = TRUE) {
      n_new <- nrow(res$m)
      n_old <- current_n()
      updateCheckboxInput(session, "use_example", value = FALSE)
      if (!is.null(res$names) && length(res$names) == n_new && all(nzchar(res$names))) {
        names_store(res$names)
        updateNumericInput(session, "n_dept", value = n_new)
      } else if (n_new != n_old) {
        names_store(paste("Dept", seq_len(n_new)))
        updateNumericInput(session, "n_dept", value = n_new)
      }
      updateTextAreaInput(session, target, value = to_text(res$m))
      if (warn && n_new != n_old) {
        showNotification(
          paste0("The number of departments is now ", n_new,
                 ". Upload or type the other matrix with ", n_new, " rows too."),
          type = "warning", duration = 8)
      }
    }
    
    read_file <- function(f, sheet = 1) {
      ext <- tolower(tools::file_ext(f$name))
      if (!ext %in% c("xlsx", "csv")) stop("Please upload an .xlsx or .csv file.")
      ft_raw_to_matrix(ft_read_raw(f$datapath, ext, sheet))
    }
    
    observeEvent(input$file_trips, {
      tryCatch({
        f   <- input$file_trips
        res <- read_file(f)
        
        # An Excel file with two sheets also holds the distances (sheet 2)
        res2 <- NULL
        if (tolower(tools::file_ext(f$name)) == "xlsx" &&
            length(excel_sheets(f$datapath)) >= 2) {
          res2 <- tryCatch(read_file(f, sheet = 2), error = function(e) NULL)
          if (!is.null(res2) && nrow(res2$m) != nrow(res$m)) res2 <- NULL
        }
        
        set_matrix(res, "trips_txt", warn = is.null(res2))
        if (!is.null(res2)) {
          updateTextAreaInput(session, "dist_txt", value = to_text(res2$m))
        }
      }, error = function(e) {
        showNotification(paste("Could not read the trips file:", conditionMessage(e)),
                         type = "error", duration = 8)
      })
    })
    
    observeEvent(input$file_dist, {
      tryCatch({
        res <- read_file(input$file_dist)
        set_matrix(res, "dist_txt")
      }, error = function(e) {
        showNotification(paste("Could not read the distances file:", conditionMessage(e)),
                         type = "error", duration = 8)
      })
    })
    
    # ---- One text box per department ----
    output$dept_inputs <- renderUI({
      st <- names_store()
      tagList(lapply(seq_along(st), function(i) {
        textInput(session$ns(paste0("dept_", i)), paste("Department", i), value = st[i])
      }))
    })
    
    # ---- Number of departments changed by the user: resize names and matrices ----
    observeEvent(input$n_dept, {
      k <- input$n_dept
      if (is.null(k) || is.na(k)) return()
      k0 <- max(2, min(20, floor(k)))
      if (k0 != k) updateNumericInput(session, "n_dept", value = k0)
      old   <- names_store()
      n_old <- length(old)
      if (k0 == n_old) return()
      
      cur <- vapply(seq_len(n_old), function(i) {
        v <- input[[paste0("dept_", i)]]
        if (is.null(v) || !nzchar(trimws(v))) old[i] else trimws(v)
      }, character(1))
      new <- if (k0 < n_old) cur[seq_len(k0)] else c(cur, paste("Dept", (n_old + 1):k0))
      
      resize <- function(txt, label) {
        m <- ft_parse_matrix(txt, n_old, label)
        if (!is.matrix(m)) return(NULL)
        out <- matrix(0, k0, k0)
        q <- min(k0, n_old)
        out[seq_len(q), seq_len(q)] <- m[seq_len(q), seq_len(q)]
        ft_matrix_text(out)
      }
      tt <- resize(input$trips_txt, "Trips")
      if (!is.null(tt)) updateTextAreaInput(session, "trips_txt", value = tt)
      dd <- resize(input$dist_txt, "Distances")
      if (!is.null(dd)) updateTextAreaInput(session, "dist_txt", value = dd)
      
      names_store(new)
    })
    
    # ---- Department names (typed boxes, falling back to the stored names) ----
    dept_names <- reactive({
      st <- names_store()
      nm <- vapply(seq_along(st), function(i) {
        v <- input[[paste0("dept_", i)]]
        if (is.null(v)) st[i] else v
      }, character(1))
      nm <- trimws(nm)
      validate(need(length(nm) >= 2, "Enter at least two departments."),
               need(all(nzchar(nm)), "Every department needs a name."),
               need(!anyDuplicated(nm), "Department names must be different."))
      nm
    })
    
    # ---- Trips matrix ----
    trips <- reactive({
      n <- length(dept_names())
      r <- ft_parse_matrix(input$trips_txt, n, "Trips")
      validate(need(is.matrix(r), if (is.matrix(r)) "" else r))
      r
    })
    
    # ---- Distance matrix ----
    dist_m <- reactive({
      n <- length(dept_names())
      r <- ft_parse_matrix(input$dist_txt, n, "Distances")
      validate(need(is.matrix(r), if (is.matrix(r)) "" else r))
      if (isTRUE(input$symmetric)) {
        r[lower.tri(r)] <- t(r)[lower.tri(r)]
      }
      r
    })
    
    # ---- Cost per unit distance and number of highlighted cells ----
    unit_cost <- reactive({
      u <- input$unit_cost
      validate(need(is.numeric(u) && !is.na(u) && u >= 0,
                    "The cost per unit distance must be a number that is zero or positive."))
      u
    })
    
    top_k <- reactive({
      k <- input$top_k
      validate(need(is.numeric(k) && !is.na(k) && k >= 1,
                    "The number of highlighted cells must be at least 1."))
      floor(k)
    })
    
    # ---- Cost matrix:  cost[i, j] = trips[i, j] * distance[i, j] * unit cost ----
    cost_m <- reactive({
      cm <- trips() * dist_m() * unit_cost()
      diag(cm) <- 0
      dimnames(cm) <- list(dept_names(), dept_names())
      cm
    })
    
    row_tot <- reactive(rowSums(cost_m()))
    col_tot <- reactive(colSums(cost_m()))
    grand   <- reactive(sum(cost_m()))
    
    # ---- Largest cells (ties with the last highlighted cell are included) ----
    hi_m <- reactive({
      cm   <- cost_m()
      vals <- sort(cm[cm > 0], decreasing = TRUE)
      if (length(vals) == 0) return(cm > Inf)
      thr <- vals[min(top_k(), length(vals))]
      cm >= thr & cm > 0
    })
    
    # ---- All department pairs with flow, sorted by cost ----
    pairs_df <- reactive({
      cm <- cost_m()
      nm <- dept_names()
      idx <- which(cm > 0, arr.ind = TRUE)
      if (nrow(idx) == 0) {
        return(data.frame(From = character(0), To = character(0), Trips = numeric(0),
                          Distance = numeric(0), Cost = numeric(0), hi = logical(0)))
      }
      out <- data.frame(From = nm[idx[, 1]], To = nm[idx[, 2]],
                        Trips = trips()[idx], Distance = dist_m()[idx],
                        Cost = cm[idx], hi = hi_m()[idx],
                        stringsAsFactors = FALSE)
      out[order(-out$Cost), ]
    })
    
    # ---- Title at the top ----
    output$title <- renderText({
      paste0("From-to chart \u2014 total materials handling cost: ",
             ft_fmt_money(grand()), " per period")
    })
    
    # ---- Bar chart of the most expensive pairs ----
    output$top_plot <- renderPlot({
      pr <- pairs_df()
      validate(need(nrow(pr) > 0, "There is no flow between the departments."))
      pr   <- head(pr, 10)
      lab  <- paste0(pr$From, " -> ", pr$To)
      cols <- ifelse(pr$hi, "#E76F51", "#2C3E63")
      
      par(bg = "#FFFFFF", mar = c(4.5, 11, 2.5, 3), cex.main = 1,
          cex.lab = 0.9, cex.axis = 0.85, las = 1)
      bp <- barplot(rev(pr$Cost), horiz = TRUE, names.arg = rev(lab),
                    col = rev(cols), border = NA,
                    xlim = c(0, max(pr$Cost) * 1.18),
                    xlab = "Cost per period",
                    main = "Most expensive department pairs (top 10)")
      text(rev(pr$Cost), bp, labels = ft_fmt_money(rev(pr$Cost)),
           pos = 4, cex = 0.75, xpd = TRUE, col = "#26324A")
    })
    
    output$plot_note <- renderText({
      "Cost of a pair = trips \u00D7 distance \u00D7 cost per unit distance. Pairs that are far apart and exchange many loads cost the most."
    })
    
    # ---- Small formula note with a worked example ----
    output$formula_note <- renderText({
      pr <- pairs_df()
      if (nrow(pr) == 0) return("")
      nm <- dept_names()
      cm <- cost_m()
      idx <- which(cm > 0, arr.ind = TRUE)
      idx <- idx[order(idx[, 1], idx[, 2]), , drop = FALSE]
      i <- idx[1, 1]; j <- idx[1, 2]
      paste0("Example: ", nm[i], " \u2192 ", nm[j], ": ",
             ft_fmt_num(trips()[i, j]), " trips \u00D7 ",
             ft_fmt_num(dist_m()[i, j]), " distance \u00D7 ",
             ft_fmt_num(unit_cost()), " per unit = ",
             ft_fmt_money(cm[i, j]), ". Row = from, column = to; ",
             "the highlighted cells are the ", top_k(), " largest. A blank cell means there are no trips between that pair ",
             "(cost 0), as in the book's Figure 10-5.")
    })
    
    # ---- A pair with trips but no distance is probably a typing mistake ----
    output$check_note <- renderText({
      bad <- which(trips() > 0 & dist_m() == 0, arr.ind = TRUE)
      if (nrow(bad) == 0) return("")
      nm <- dept_names()
      pr <- paste0(nm[bad[, 1]], " \u2192 ", nm[bad[, 2]], collapse = ", ")
      paste0("Check: these pairs have trips but a distance of 0, so their cost is 0: ", pr, ".")
    })
    
    # ---- Matrix -> data frame of text (for the HTML tables) ----
    matrix_df <- function(m, nm, blank_zero, extra_totals = NULL, hi = NULL) {
      n <- length(nm)
      cell <- matrix("", n, n)
      for (i in seq_len(n)) {
        for (j in seq_len(n)) {
          if (i == j) {
            cell[i, j] <- "\u2014"
          } else if (blank_zero && m[i, j] == 0) {
            cell[i, j] <- ""
          } else {
            cell[i, j] <- if (is.null(extra_totals)) ft_fmt_num(m[i, j]) else ft_fmt_money(m[i, j])
            if (!is.null(hi) && hi[i, j]) {
              cell[i, j] <- paste0("<span class='ft-hi'>", cell[i, j], "</span>")
            }
          }
        }
      }
      out <- data.frame("From \\ To" = nm, cell, check.names = FALSE,
                        stringsAsFactors = FALSE)
      names(out) <- c("From \\ To", nm)
      out
    }
    
    # ---- Cost matrix with row totals, column totals and the grand total ----
    output$cost_table <- renderTable({
      nm  <- dept_names()
      out <- matrix_df(cost_m(), nm, blank_zero = TRUE,
                       extra_totals = TRUE, hi = hi_m())
      out[["Total"]] <- ft_fmt_money(row_tot())
      tot_row <- c("Total", ft_fmt_money(col_tot()),
                   paste0("<b>", ft_fmt_money(grand()), "</b>"))
      names(tot_row) <- names(out)
      rbind(out, tot_row)
    }, sanitize.text.function = function(x) x, align = "c")
    
    # ---- Largest cells ----
    output$top_table <- renderTable({
      pr <- pairs_df()
      validate(need(nrow(pr) > 0, "There is no flow between the departments."))
      pr <- pr[pr$hi, , drop = FALSE]
      data.frame(
        "Rank"     = seq_len(nrow(pr)),
        "From"     = pr$From,
        "To"       = pr$To,
        "Trips"    = ft_fmt_num(pr$Trips),
        "Distance" = ft_fmt_num(pr$Distance),
        "Cost"     = ft_fmt_money(pr$Cost),
        "Share of total" = sprintf("%.1f%%", 100 * pr$Cost / grand()),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    })
    
    # ---- Input matrices as read by the app ----
    output$trips_table <- renderTable({
      matrix_df(trips(), dept_names(), blank_zero = TRUE)
    }, sanitize.text.function = function(x) x, align = "c")
    
    output$dist_table <- renderTable({
      matrix_df(dist_m(), dept_names(), blank_zero = FALSE)
    }, sanitize.text.function = function(x) x, align = "c")
    
  })
}