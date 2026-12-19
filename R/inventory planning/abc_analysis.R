library(shiny)
library(readxl)
# The Excel download uses the 'writexl' package:  install.packages("writexl")

# =====================================================================
# Inventory Planning - ABC analysis
# Nahmias, Chapter 4 (ABC analysis); EMU 341 lecture notes, slides 49-51
#
#   annual $ volume = annual demand x unit cost
#   sort from high to low -> cumulative % -> classes A, B, C
#
# Items come from an .xlsx / .csv file, from the example data, or are
# typed (or pasted from Excel) as plain text: one line per item.
# =====================================================================

abc_cols <- c(A = "#E76F51", B = "#E9A23B", C = "#2A9D8F")

abc_control <- c(
  A = "Tight control: frequent counts, careful forecasts, work closely with suppliers",
  B = "Moderate control: regular review, standard EOQ rules",
  C = "Simple rules: larger lots, little monitoring"
)

# ---- Example data: 15 items of the lecture example (slide 51, total $47,935) ----
abc_ex <- data.frame(
  code   = c("106", "110", "115", "105", "111", "104", "114", "107",
             "101", "113", "103", "108", "112", "102", "109"),
  demand = c(5500, 2500, 900, 800, 450, 1000, 600, 500,
             480, 350, 250, 300, 200, 250, 100),
  cost   = c(3.00, 5.00, 5.00, 4.00, 5.00, 2.00, 2.00, 2.00,
             2.00, 2.50, 3.00, 2.00, 3.00, 2.00, 5.00),
  stringsAsFactors = FALSE
)
abc_ex <- abc_ex[order(abc_ex$code), ]
rownames(abc_ex) <- NULL

# ---- Small formatting helpers ----
abc_chr <- function(x) {
  vapply(x, function(v) format(v, scientific = FALSE, trim = TRUE, digits = 15), character(1))
}

abc_items_text <- function(d) {
  code <- formatC(d$code, width = -max(nchar(d$code)))
  dem  <- abc_chr(d$demand); dem <- formatC(dem, width = max(nchar(dem)))
  cst  <- abc_chr(d$cost);   cst <- formatC(cst, width = max(nchar(cst)))
  paste(paste0(code, ", ", dem, ", ", cst), collapse = "\n")
}

abc_fmt_money <- function(x) formatC(x, format = "f", digits = 2, big.mark = ",")

abc_fmt_cost <- function(x) {
  s <- formatC(x, format = "f", digits = 4, big.mark = ",")
  sub("0{1,2}$", "", s)
}

abc_fmt_num <- function(x) {
  vapply(x, function(v) {
    if (abs(v - round(v)) < 1e-9) formatC(round(v), format = "d", big.mark = ",")
    else formatC(v, format = "f", digits = 2, big.mark = ",")
  }, character(1))
}

abc_fmt_pct <- function(x) sprintf("%.1f%%", x)

abc_rows <- function(idx) {
  txt <- paste(head(idx, 8), collapse = ", ")
  if (length(idx) > 8) paste0(txt, ", ...") else txt
}

ok_num <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x)

# ---- Text -> number (decimal comma allowed, "-" and empty = missing) ----
abc_num <- function(x) {
  x <- gsub("[[:space:]]", "", as.character(x))
  x[is.na(x) | x %in% c("", "-", "\u2013", "\u2014")] <- NA
  suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE)))
}

# A cell counts as text when it is not empty, not a dash and not a number.
abc_is_text <- function(x) {
  x <- trimws(x)
  nzchar(x) & !(x %in% c("-", "\u2013", "\u2014")) &
    is.na(suppressWarnings(as.numeric(gsub(",", ".", x, fixed = TRUE))))
}

# ---- Typed / pasted text -> data frame (code, demand, cost) ----
# One line per item. Separators: tab (Excel), semicolon, comma or spaces.
# Values are NOT checked here; the checks are done later with clear messages.
abc_parse_text <- function(txt) {
  empty <- data.frame(code = character(0), demand = numeric(0), cost = numeric(0),
                      stringsAsFactors = FALSE)
  lines <- strsplit(if (is.null(txt)) "" else txt, "\r?\n")[[1]]
  lines <- lines[nzchar(trimws(lines))]
  if (length(lines) == 0) return(empty)
  
  rows <- lapply(lines, function(ln) {
    ws <- FALSE
    if (grepl("\t", ln, fixed = TRUE)) {
      p <- strsplit(ln, "\t", fixed = TRUE)[[1]]
    } else if (grepl(";", ln, fixed = TRUE)) {
      p <- strsplit(ln, ";", fixed = TRUE)[[1]]
    } else if (grepl(",", ln, fixed = TRUE)) {
      p <- strsplit(ln, ",", fixed = TRUE)[[1]]
    } else {
      ws <- TRUE
      p <- strsplit(trimws(ln), "[[:space:]]+")[[1]]
    }
    p <- trimws(p)
    # separated by spaces: the last two values are numbers, the rest is the item code
    if (ws && length(p) > 3) {
      n <- length(p)
      p <- c(paste(p[seq_len(n - 2)], collapse = " "), p[n - 1], p[n])
    }
    p <- c(p, rep("", max(0, 3 - length(p))))
    p[1:3]
  })
  m  <- do.call(rbind, rows)
  df <- data.frame(code = m[, 1], demand = abc_num(m[, 2]), cost = abc_num(m[, 3]),
                   stringsAsFactors = FALSE)
  # a first line with text instead of numbers is a header line
  if (is.na(df$demand[1]) && is.na(df$cost[1])) df <- df[-1, , drop = FALSE]
  rownames(df) <- NULL
  df
}


# ---- Helpers for reading .xlsx and .csv files ----
# Read a sheet (.xlsx) or a whole file (.csv, separator "," or ";")
# as a plain character matrix, exactly as it is in the file.
abc_read_raw <- function(path, ext, sheet = 1) {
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

abc_find_col <- function(hdr, pattern, exclude = integer(0)) {
  i <- setdiff(grep(pattern, hdr, ignore.case = TRUE), exclude)
  if (length(i)) i[1] else NA_integer_
}

# Turn the raw file content into a data frame (code, demand, cost).
# A header row is optional: if it exists, the columns are found by their names
# (code / item, demand, cost / price); otherwise the first three columns are used.
abc_raw_to_items <- function(raw) {
  keep_r <- apply(raw, 1, function(r) any(nzchar(trimws(r))))
  keep_c <- apply(raw, 2, function(cc) any(nzchar(trimws(cc))))
  raw <- raw[keep_r, keep_c, drop = FALSE]
  if (nrow(raw) < 1 || ncol(raw) < 3) {
    stop("The file needs at least three columns: item code, annual demand and unit cost.")
  }
  header <- any(abc_is_text(raw[1, -1]))
  body   <- if (header) raw[-1, , drop = FALSE] else raw
  if (nrow(body) == 0) stop("The file has a header row but no items.")
  
  ci <- 1; di <- 2; ki <- 3
  if (header) {
    hdr <- trimws(raw[1, ])
    d_i <- abc_find_col(hdr, "demand|usage|qty|quantity|units|sold")
    k_i <- abc_find_col(hdr, "cost|price", exclude = d_i)
    if (!is.na(d_i) && !is.na(k_i)) {
      c_i <- abc_find_col(hdr, "code|item|sku|part|name|number|product|^id$",
                          exclude = c(d_i, k_i))
      if (is.na(c_i)) c_i <- setdiff(seq_along(hdr), c(d_i, k_i))[1]
      ci <- c_i; di <- d_i; ki <- k_i
    }
  }
  data.frame(code   = trimws(body[, ci]),
             demand = abc_num(body[, di]),
             cost   = abc_num(body[, ki]),
             stringsAsFactors = FALSE)
}


abc_analysis_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    # ---- Styling (CSS) ----
    tags$head(tags$style(HTML("@import url('https://fonts.googleapis.com/css2?family=Poppins:wght@400;600&display=swap');

      .abc-module {
        font-family: 'Poppins', 'Segoe UI', sans-serif; color: #26324A;
        font-size: 13px; padding-top: 28px; padding-bottom: 80px;
      }

      /* Left settings box */
      .abc-module .well {
        background: #F1F4F9; border: 1px solid #CBD5E3; border-top: 4px solid #2C3E63;
        border-radius: 10px; padding: 14px; box-shadow: none;
      }
      .abc-module .control-label { font-weight: 600; color: #2C3E63; font-size: 13px; }
      .abc-module .form-group { margin-bottom: 12px; }
      .abc-module .form-control {
        height: 32px; padding: 4px 10px; font-size: 13px;
        border-radius: 6px; border: 1px solid #CBD5E3; box-shadow: none;
      }
      .abc-module .form-control:focus { border-color: #4A6FA5; }
      .abc-module select.form-control { padding-right: 4px; }
      .abc-module textarea.form-control {
        height: auto; font-family: Consolas, 'Courier New', monospace; font-size: 12px;
        white-space: pre; overflow-x: auto; line-height: 1.5; padding: 6px 8px;
        tab-size: 4; -moz-tab-size: 4;
      }
      .abc-module .radio label { font-weight: 400; font-size: 12.5px; color: #26324A; }
      .abc-module .btn-default {
        background: #2C3E63; color: #fff; border: none;
        height: 32px; padding: 4px 12px; font-size: 13px; border-radius: 6px 0 0 6px;
      }
      .abc-module .progress { height: 18px; margin-bottom: 0; }
      .abc-module .progress-bar { background-color: #E76F51; font-size: 11px; line-height: 18px; }

      /* Section titles inside the settings box */
      .abc-module .abc-section {
        font-weight: 600; font-size: 13.5px; color: #2C3E63;
        border-bottom: 2px solid #E76F51; padding-bottom: 2px;
        margin: 18px 0 10px 0; display: table;
      }

      /* Headings */
      .abc-module h3 {
        font-family: 'Poppins', sans-serif; font-weight: 600; font-size: 18px;
        color: #2C3E63; background: #F1F4F9; border-left: 4px solid #E76F51;
        padding: 8px 14px; border-radius: 6px; margin: 0 0 10px 0;
      }
      .abc-module h4 {
        font-family: 'Poppins', sans-serif; font-weight: 600; font-size: 15px;
        color: #2C3E63; margin: 18px 0 8px 0;
        display: table; border-bottom: 2px solid #E76F51; padding-bottom: 2px;
      }

      /* One-sentence summary of the result */
      .abc-module .abc-summary {
        background: #FCEDE8; border-left: 4px solid #E76F51; border-radius: 6px;
        padding: 8px 14px; margin: 0 0 12px 0; font-size: 13px; color: #26324A;
      }
      .abc-module .abc-summary:empty { display: none; }

      /* Tables */
      .abc-module table {
        width: auto; min-width: 360px; background: #fff; font-size: 12.5px;
        border-collapse: separate; border-spacing: 0;
      }
      .abc-module table th {
        background: #2C3E63; color: #fff; font-weight: 600; padding: 5px 12px;
        text-align: center; position: sticky; top: 0;
      }
      .abc-module table th:first-child { border-top-left-radius: 6px; }
      .abc-module table th:last-child  { border-top-right-radius: 6px; }
      .abc-module table td {
        padding: 4px 12px; text-align: center; border-top: 1px solid #E1E8F1;
      }
      .abc-module table tr:nth-child(even) td { background: #F6F8FB; }
      .abc-module table tr:hover td { background: #FCEDE8; }

      /* Class labels inside the tables */
      .abc-module .abc-badge {
        display: inline-block; min-width: 26px; padding: 1px 8px; border-radius: 10px;
        color: #fff; font-weight: 600; font-size: 12px;
      }
      .abc-module .abc-A { background: #E76F51; }
      .abc-module .abc-B { background: #E9A23B; }
      .abc-module .abc-C { background: #2A9D8F; }

      /* Scrollable table box */
      .abc-scroll {
        max-height: 380px; overflow-y: auto; overflow-x: auto; display: block;
        width: fit-content; max-width: 100%;
        border: 1px solid #CBD5E3; border-radius: 8px;
      }

      /* The app theme pads every plot box; remove it so the plot stays inside its frame */
      .abc-module .shiny-plot-output {
        padding: 0; box-sizing: border-box; overflow: hidden; margin-bottom: 4px;
      }
      .abc-module .shiny-plot-output img { display: block; max-width: 100%; }
      .abc-module .shiny-plot-output + .abc-note { margin-top: 10px; margin-bottom: 14px; }

      /* Plot legend */
      .abc-legend { font-size: 12px; margin: 2px 0 4px 0; color: #26324A; }
      .abc-dot {
        display: inline-block; width: 10px; height: 10px; border-radius: 2px;
        margin: 0 5px 0 16px; vertical-align: middle;
      }
      .abc-legend .abc-dot:first-child { margin-left: 0; }

      /* Download buttons */
      .abc-module a.abc-dl {
        background: #2C3E63; color: #fff; border: none; height: 32px;
        padding: 5px 14px; font-size: 13px; border-radius: 6px; margin: 0 8px 8px 0;
      }
      .abc-module a.abc-dl:hover { background: #E76F51; }

      /* Small notes and warnings */
      .abc-note { font-size: 11.5px; color: #6B7A94; margin-top: 4px; }
      .abc-warn { font-size: 11.5px; color: #B5472B; margin: 4px 0 8px 0; }
      .abc-module .shiny-output-error-validation {
        color: #B5472B; font-size: 12.5px; font-weight: 600; margin: 6px 0 10px 0;
      }
    "))),
    
    # ---- Page layout ----
    div(class = "abc-module",
        sidebarLayout(
          sidebarPanel(width = 3,
                       
                       # ---- Data ----
                       radioButtons(ns("source"), "Item data",
                                    choices = c("Example data (15 items with annual demand and unit cost)" = "example",
                                                "Upload a file (.xlsx or .csv)"   = "file",
                                                "Type or paste the items"         = "text"),
                                    selected = "example"),
                       
                       conditionalPanel(
                         condition = sprintf("input['%s'] == 'example'", ns("source")),
                         div(class = "abc-note",
                             "Total annual $ volume of the 15 items: $47,935. The class limits are ",
                             "set to 60% and 85%, which gives 2 items in class A, 4 in class B and ",
                             "9 in class C. For your own data the default limits are 80% and 95%.")
                       ),
                       
                       conditionalPanel(
                         condition = sprintf("input['%s'] == 'file'", ns("source")),
                         fileInput(ns("file"), "Item file", accept = c(".xlsx", ".csv")),
                         div(class = "abc-note",
                             "One row per item with three columns: item code, annual demand, ",
                             "unit cost. A header row is optional; if there is one, the columns ",
                             "are found by their names (code, demand, cost or price). Otherwise ",
                             "the first three columns are used. For an Excel file, the first sheet is read.")
                       ),
                       
                       conditionalPanel(
                         condition = sprintf("input['%s'] == 'text'", ns("source")),
                         textAreaInput(ns("items_txt"), "Items (code, demand, unit cost)",
                                       value = abc_items_text(abc_ex), rows = 10, width = "100%",
                                       resize = "vertical"),
                         div(class = "abc-note",
                             "One line per item: code, demand, unit cost, separated by commas, ",
                             "semicolons, tabs or spaces (you can paste a block from Excel). ",
                             "A header line is allowed.")
                       ),
                       
                       # ---- Time unit ----
                       div(class = "abc-section", "Demand time unit"),
                       selectInput(ns("demand_unit"), "Demand is given per",
                                   choices = c("Year" = "year", "Month" = "month",
                                               "Week" = "week", "Day" = "day"),
                                   selected = "year"),
                       conditionalPanel(
                         condition = sprintf("input['%s'] == 'day'", ns("demand_unit")),
                         numericInput(ns("work_days"), "Working days per year",
                                      value = 250, min = 1, max = 366, step = 1)
                       ),
                       div(class = "abc-note",
                           "Demand is converted to units per year before the analysis ",
                           "(year \u00D7 1, month \u00D7 12, week \u00D7 52, day \u00D7 working days)."),
                       
                       # ---- Class limits ----
                       div(class = "abc-section", "Class limits"),
                       numericInput(ns("lim_a"), "Class A: cumulative % of $ volume up to",
                                    value = 80, min = 1, max = 99, step = 1),
                       numericInput(ns("lim_b"), "Class B: cumulative % of $ volume up to",
                                    value = 95, min = 2, max = 100, step = 1),
                       div(class = "abc-note", "All remaining items are class C."),
                       radioButtons(ns("cross"), "An item that crosses a limit goes to",
                                    choices = c("The higher class (A before B before C)" = "higher",
                                                "The lower class" = "lower"),
                                    selected = "higher")
          ),
          
          mainPanel(width = 9,
                    h3(textOutput(ns("title"))),
                    
                    # Input problems (missing values, negative values, wrong limits) appear here
                    textOutput(ns("status")),
                    
                    div(class = "abc-summary", textOutput(ns("summary"))),
                    
                    # Plot legend sits ABOVE the plot
                    div(class = "abc-legend",
                        span(class = "abc-dot", style = "background:#E76F51;"), "Class A",
                        span(class = "abc-dot", style = "background:#E9A23B;"), "Class B",
                        span(class = "abc-dot", style = "background:#2A9D8F;"), "Class C",
                        span(class = "abc-dot", style = "background:#2C3E63; border-radius:5px;"),
                        "Cumulative % (right axis)"
                    ),
                    plotOutput(ns("pareto"), height = "360px"),
                    div(class = "abc-note", textOutput(ns("plot_note"))),
                    
                    h4("ABC table (sorted by annual $ volume)"),
                    div(class = "abc-note", textOutput(ns("method_note"))),
                    div(class = "abc-scroll", tableOutput(ns("abc_table"))),
                    div(class = "abc-warn", textOutput(ns("check_note"))),
                    
                    h4("Summary by class"),
                    tableOutput(ns("class_table")),
                    
                    h4("Download the results"),
                    downloadButton(ns("dl_csv"),  "Download table (.csv)",  class = "abc-dl"),
                    downloadButton(ns("dl_csv2"), "Download table (.csv, semicolon: Turkish Excel)",
                                   class = "abc-dl"),
                    downloadButton(ns("dl_xlsx"), "Download table (.xlsx)", class = "abc-dl")
          )
        )
    )
  )
}

abc_analysis_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    if (!requireNamespace("writexl", quietly = TRUE)) {
      showNotification(
        "The Excel download needs the 'writexl' package: install.packages(\"writexl\"). The csv download works without it.",
        type = "warning", duration = 10)
    }
    
    # ---- Choosing the example data sets the inputs of the sidebar ----
    # The lecture slide classifies the 15 items as A = 60%, B = 25%, C = 15% of the
    # $ volume, which is what the limits 60 and 85 give. The default limits for
    # the user's own data stay 80 and 95 (as in the assignment).
    was_example <- reactiveVal(FALSE)
    observeEvent(input$source, {
      if (identical(input$source, "example")) {
        updateSelectInput(session, "demand_unit", selected = "year")
        updateNumericInput(session, "lim_a", value = 60)
        updateNumericInput(session, "lim_b", value = 85)
        updateRadioButtons(session, "cross", selected = "higher")
        was_example(TRUE)
      } else if (was_example()) {
        updateNumericInput(session, "lim_a", value = 80)
        updateNumericInput(session, "lim_b", value = 95)
        was_example(FALSE)
      }
    })
    
    # ---- File upload (.xlsx or .csv) ----
    items_file <- reactiveVal(NULL)
    
    observeEvent(input$file, {
      tryCatch({
        f   <- input$file
        ext <- tolower(tools::file_ext(f$name))
        if (!ext %in% c("xlsx", "csv")) stop("Please upload an .xlsx or .csv file.")
        d <- abc_raw_to_items(abc_read_raw(f$datapath, ext))
        items_file(d)
        updateRadioButtons(session, "source", selected = "file")
        showNotification(paste0(nrow(d), " items read from ", f$name, "."),
                         type = "message", duration = 5)
      }, error = function(e) {
        items_file(NULL)
        showNotification(paste("Could not read the file:", conditionMessage(e)),
                         type = "error", duration = 8)
      })
    })
    
    # ---- Items as entered (values are checked below) ----
    items_in <- reactive({
      src <- input$source
      if (identical(src, "file")) {
        validate(need(!is.null(items_file()),
                      "Upload an .xlsx or .csv file with item code, annual demand and unit cost."))
        items_file()
      } else if (identical(src, "text")) {
        abc_parse_text(input$items_txt)
      } else {
        abc_ex
      }
    })
    
    # ---- Periods per year for the chosen demand unit ----
    periods <- reactive({
      u <- input$demand_unit
      if (identical(u, "year"))  return(1)
      if (identical(u, "month")) return(12)
      if (identical(u, "week"))  return(52)
      wd <- input$work_days
      validate(need(ok_num(wd) && wd > 0 && wd <= 366,
                    "Working days per year must be a number between 1 and 366."))
      wd
    })
    
    # ---- Class limits ----
    limits <- reactive({
      a <- input$lim_a
      b <- input$lim_b
      validate(need(ok_num(a) && ok_num(b), "Enter both class limits as numbers."))
      validate(need(a > 0 && a < b && b <= 100,
                    "Class limits must satisfy 0 < A limit < B limit \u2264 100 (default 80 and 95)."))
      c(a = a, b = b)
    })
    
    # ---- Checked item list ----
    items_clean <- reactive({
      d <- items_in()
      validate(need(nrow(d) >= 2, "Enter at least two items (code, annual demand, unit cost)."))
      
      miss <- which(is.na(d$code) | !nzchar(d$code) | is.na(d$demand) | is.na(d$cost))
      validate(need(length(miss) == 0,
                    paste0("Missing or non-numeric values in item row(s) ", abc_rows(miss),
                           ". Every item needs a code, a demand and a unit cost.")))
      
      neg <- which(d$demand < 0 | d$cost < 0)
      validate(need(length(neg) == 0,
                    paste0("Negative demand or unit cost in item row(s) ", abc_rows(neg), ".")))
      d
    })
    
    # ---- The ABC table ----
    abc_tab <- reactive({
      d   <- items_clean()
      ppy <- periods()
      lim <- limits()
      
      d$annual_demand <- d$demand * ppy
      d$volume        <- d$annual_demand * d$cost
      total <- sum(d$volume)
      validate(need(total > 0, "The total annual $ volume is zero, so there is nothing to classify."))
      
      d <- d[order(-d$volume, seq_len(nrow(d))), , drop = FALSE]   # ties keep the input order
      n <- nrow(d)
      d$share     <- 100 * d$volume / total
      d$cum       <- pmin(100, cumsum(d$share))
      d$cum_items <- 100 * seq_len(n) / n
      
      tol <- 1e-9
      if (identical(input$cross, "lower")) {
        cls <- ifelse(d$cum <= lim["a"] + tol, "A", ifelse(d$cum <= lim["b"] + tol, "B", "C"))
        cls[1] <- "A"                                   # the largest item is always class A
      } else {
        start <- d$cum - d$share                        # cumulative % BEFORE this item
        cls <- ifelse(start < lim["a"] - tol, "A", ifelse(start < lim["b"] - tol, "B", "C"))
      }
      d$class <- factor(cls, levels = c("A", "B", "C"))
      rownames(d) <- NULL
      d
    })
    
    # Same table, but NULL while the inputs are not valid
    # (the message is shown once, in the status line).
    tab_ok <- reactive(tryCatch(abc_tab(), error = function(e) NULL))
    
    output$status <- renderText({
      abc_tab()
      ""
    })
    
    # ---- Class summary ----
    summ_df <- reactive({
      d <- tab_ok(); req(d)
      n <- nrow(d); tot <- sum(d$volume)
      cl <- c("A", "B", "C")
      out <- data.frame(
        Class = cl,
        Items = vapply(cl, function(k) sum(d$class == k), numeric(1)),
        stringsAsFactors = FALSE)
      out[["% of items"]]         <- 100 * out$Items / n
      out[["Annual $ volume"]]    <- vapply(cl, function(k) sum(d$volume[d$class == k]), numeric(1))
      out[["% of $ volume"]]      <- 100 * out[["Annual $ volume"]] / tot
      out[["Suggested control"]]  <- unname(abc_control[cl])
      rownames(out) <- NULL
      out
    })
    
    # ---- Title at the top ----
    output$title <- renderText({
      d <- tab_ok()
      if (is.null(d)) return("ABC analysis")
      paste0("ABC analysis \u2014 ", nrow(d), " items, total annual $ volume: ",
             abc_fmt_money(sum(d$volume)))
    })
    
    # ---- One-sentence summary ----
    output$summary <- renderText({
      d <- tab_ok(); req(d)
      s <- summ_df()
      paste0("Class A: ", s$Items[1], " of ", nrow(d), " items (", abc_fmt_pct(s[["% of items"]][1]),
             ") carry ", abc_fmt_pct(s[["% of $ volume"]][1]),
             " of the annual $ volume and need the tightest control; class B: ", s$Items[2],
             " items (", abc_fmt_pct(s[["% of $ volume"]][2]), " of the $ volume); class C: ",
             s$Items[3], " items (", abc_fmt_pct(s[["% of $ volume"]][3]),
             " of the $ volume) can be managed with simple rules.")
    })
    
    # ---- Pareto chart: bars = % of $ volume, line = cumulative % ----
    output$pareto <- renderPlot({
      d <- tab_ok(); req(d)
      n   <- nrow(d)
      lim <- limits()
      
      top <- max(pretty(c(0, max(d$share) * 1.1)))      # left axis goes from 0 to 'top'
      sc  <- top / 100                                  # cumulative % -> left axis scale
      
      par(bg = "#FFFFFF", mar = c(6, 4.8, 2.5, 5.6), cex.main = 1,
          cex.lab = 0.9, cex.axis = 0.8, las = 1)
      bp <- barplot(d$share, col = abc_cols[as.character(d$class)], border = NA,
                    space = if (n > 60) 0.15 else 0.4, ylim = c(0, top), axes = FALSE,
                    ylab = "% of annual $ volume",
                    xlab = "",
                    main = "Pareto chart of the annual $ volume")
      axis(2, at = pretty(c(0, top)), las = 1)
      
      # item codes on the x axis (only some of them when there are many items)
      idx <- if (n <= 40) seq_len(n) else unique(round(seq(1, n, length.out = 25)))
      axis(1, at = bp[idx], labels = d$code[idx], las = 2, tick = FALSE, line = -0.5,
           cex.axis = if (n <= 25) 0.8 else 0.7)
      mtext(paste0("Items, sorted by annual $ volume (", n, " items)"),
            side = 1, line = 4.6, cex = 0.9)
      
      # class limits and the cumulative curve (right axis, 0-100 %)
      abline(h = lim * sc, lty = 2, col = "#9AA7BD")
      text(par("usr")[2], lim * sc, labels = paste0(c("A limit ", "B limit "), lim, "%"),
           adj = c(1.05, -0.4), cex = 0.75, col = "#6B7A94", xpd = TRUE)
      lines(bp, d$cum * sc, col = "#2C3E63", lwd = 2)
      if (n <= 60) points(bp, d$cum * sc, pch = 19, cex = 0.7, col = "#2C3E63")
      axis(4, at = seq(0, 100, 20) * sc, labels = paste0(seq(0, 100, 20), "%"), las = 1)
      mtext("Cumulative % of $ volume", side = 4, line = 3.6, cex = 0.9, las = 0)
    })
    
    output$plot_note <- renderText({
      "Bars: share of each item in the annual $ volume. Line: cumulative share. Dashed lines: the class limits."
    })
    
    # ---- Short explanation of the method (with the chosen settings) ----
    output$method_note <- renderText({
      d <- tab_ok(); req(d)
      lim <- limits()
      unit_txt <- switch(input$demand_unit,
                         year  = "Demand is already per year. ",
                         month = "Demand per month is multiplied by 12. ",
                         week  = "Demand per week is multiplied by 52. ",
                         day   = paste0("Demand per day is multiplied by ", periods(), " working days. "))
      rule_txt <- if (identical(input$cross, "lower")) {
        "An item stays in a class only if its cumulative % does not pass the limit."
      } else {
        "The item that crosses a limit stays in the higher class."
      }
      paste0("Annual $ volume = annual demand \u00D7 unit cost. ", unit_txt,
             "Items are sorted from the largest to the smallest $ volume. ",
             "Class A: cumulative % up to ", lim["a"], "; class B: up to ", lim["b"],
             "; class C: the rest. ", rule_txt)
    })
    
    # ---- Duplicated codes and items without $ volume ----
    output$check_note <- renderText({
      d <- tab_ok(); req(d)
      msg <- character(0)
      dup <- unique(d$code[duplicated(d$code)])
      if (length(dup) > 0) {
        msg <- c(msg, paste0("Check: these item codes appear more than once: ",
                             paste(head(dup, 8), collapse = ", "),
                             if (length(dup) > 8) ", ..." else "", "."))
      }
      zero <- sum(d$volume == 0)
      if (zero > 0) {
        msg <- c(msg, paste0("Note: ", zero, " item(s) have a demand or unit cost of 0, ",
                             "so their $ volume is 0 (class C)."))
      }
      paste(msg, collapse = " ")
    })
    
    # ---- Result table (for the screen) ----
    output$abc_table <- renderTable({
      d <- tab_ok(); req(d)
      data.frame(
        "Rank"            = seq_len(nrow(d)),
        "Item"            = htmltools::htmlEscape(d$code),
        "Annual demand"   = abc_fmt_num(d$annual_demand),
        "Unit cost"       = abc_fmt_cost(d$cost),
        "Annual $ volume" = abc_fmt_money(d$volume),
        "% of total"      = abc_fmt_pct(d$share),
        "Cumulative %"    = abc_fmt_pct(d$cum),
        "Cumulative % of items" = abc_fmt_pct(d$cum_items),
        "Class"           = sprintf("<span class='abc-badge abc-%s'>%s</span>", d$class, d$class),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, sanitize.text.function = function(x) x, align = "c")
    
    # ---- Class summary (for the screen) ----
    output$class_table <- renderTable({
      s <- summ_df()
      tot <- data.frame(Class = "Total", Items = sum(s$Items),
                        "% of items" = sum(s[["% of items"]]),
                        "Annual $ volume" = sum(s[["Annual $ volume"]]),
                        "% of $ volume" = sum(s[["% of $ volume"]]),
                        "Suggested control" = "", check.names = FALSE,
                        stringsAsFactors = FALSE)
      s <- rbind(s, tot)
      data.frame(
        "Class"             = ifelse(s$Class == "Total", "<b>Total</b>",
                                     sprintf("<span class='abc-badge abc-%s'>%s</span>", s$Class, s$Class)),
        "Items"             = abc_fmt_num(s$Items),
        "% of items"        = abc_fmt_pct(s[["% of items"]]),
        "Annual $ volume"   = abc_fmt_money(s[["Annual $ volume"]]),
        "% of $ volume"     = abc_fmt_pct(s[["% of $ volume"]]),
        "Suggested control" = s[["Suggested control"]],
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, sanitize.text.function = function(x) x, align = "c")
    
    # ---- Data for the downloads (plain numbers) ----
    result_df <- reactive({
      d <- tab_ok(); req(d)
      data.frame(
        "Rank"                  = seq_len(nrow(d)),
        "Item"                  = d$code,
        "Annual demand"         = d$annual_demand,
        "Unit cost"             = d$cost,
        "Annual $ volume"       = round(d$volume, 2),
        "% of total"            = round(d$share, 2),
        "Cumulative %"          = round(d$cum, 2),
        "Cumulative % of items" = round(d$cum_items, 2),
        "Class"                 = as.character(d$class),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    })
    
    summary_download_df <- reactive({
      s <- summ_df()
      s[["% of items"]]    <- round(s[["% of items"]], 2)
      s[["Annual $ volume"]] <- round(s[["Annual $ volume"]], 2)
      s[["% of $ volume"]] <- round(s[["% of $ volume"]], 2)
      s
    })
    
    settings_df <- reactive({
      lim <- limits()
      data.frame(
        Setting = c("Demand given per", "Periods per year", "Class A limit (cumulative %)",
                    "Class B limit (cumulative %)", "Item that crosses a limit goes to"),
        Value   = c(input$demand_unit, as.character(periods()), as.character(lim["a"]),
                    as.character(lim["b"]),
                    if (identical(input$cross, "lower")) "the lower class" else "the higher class"),
        stringsAsFactors = FALSE)
    })
    
    # Comma separated, decimal point (international Excel, R, Python)
    output$dl_csv <- downloadHandler(
      filename = function() paste0("abc_analysis_", format(Sys.Date(), "%Y%m%d"), ".csv"),
      content  = function(file) {
        op <- options(scipen = 999)          # 200000, not 2e+05
        on.exit(options(op))
        utils::write.csv(result_df(), file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )
    
    # Semicolon separated, decimal comma: opens in columns in Turkish / European Excel
    output$dl_csv2 <- downloadHandler(
      filename = function() paste0("abc_analysis_", format(Sys.Date(), "%Y%m%d"), "_semicolon.csv"),
      content  = function(file) {
        op <- options(scipen = 999)
        on.exit(options(op))
        utils::write.csv2(result_df(), file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )
    
    output$dl_xlsx <- downloadHandler(
      filename = function() paste0("abc_analysis_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content  = function(file) {
        if (!requireNamespace("writexl", quietly = TRUE)) {
          stop("Please install the 'writexl' package: install.packages(\"writexl\")")
        }
        writexl::write_xlsx(list("ABC analysis"  = result_df(),
                                 "Class summary" = summary_download_df(),
                                 "Settings"      = settings_df()),
                            path = file)
      }
    )
    
  })
}