library(shiny)
library(readxl)

# =============================================================================
# Facility Location: Weighted factor rating and locational break-even
#
#   UI     : location_weighted_breakeven_ui("loc_wb")
#   Server : location_weighted_breakeven_server("loc_wb")
#
# Packages: shiny, readxl (no other packages are needed)
# =============================================================================

location_weighted_breakeven_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    # ---- Styling (CSS) ----
    tags$head(tags$style(HTML("@import url('https://fonts.googleapis.com/css2?family=Poppins:wght@400;600&display=swap');

      .fl-module {
        font-family: 'Poppins', 'Segoe UI', sans-serif; color: #26324A;
        font-size: 13px; padding-top: 28px; padding-bottom: 80px;
      }

      /* Tabs (the two parts of this module) - Bootstrap 5 markup */
      .fl-module .nav-tabs { border-bottom: 2px solid #CBD5E3; }
      .fl-module .nav-tabs .nav-link {
        color: #2C3E63; font-weight: 600; font-size: 13.5px;
        border-radius: 6px 6px 0 0; border: 1px solid transparent;
      }
      .fl-module .nav-tabs .nav-link:hover { background: #F1F4F9; }
      .fl-module .nav-tabs .nav-link.active {
        color: #2C3E63; background: #FFFFFF; border: 1px solid #CBD5E3;
        border-top: 3px solid #E76F51; border-bottom-color: #FFFFFF;
      }

      /* Left settings box */
      .fl-module .well {
        background: #F1F4F9; border: 1px solid #CBD5E3; border-top: 4px solid #2C3E63;
        border-radius: 10px; padding: 14px; box-shadow: none;
      }
      .fl-module .control-label { font-weight: 600; color: #2C3E63; font-size: 13px; }
      .fl-module .form-group { margin-bottom: 12px; }
      .fl-module .form-control {
        height: 32px; padding: 4px 10px; font-size: 13px;
        border-radius: 6px; border: 1px solid #CBD5E3; box-shadow: none;
      }
      .fl-module .form-control:focus { border-color: #4A6FA5; }
      .fl-module .btn-default {
        background: #2C3E63; color: #fff; border: none;
        height: 32px; padding: 4px 12px; font-size: 13px; border-radius: 6px 0 0 6px;
      }
      .fl-module .progress { height: 18px; margin-bottom: 0; }
      .fl-module .progress-bar { background-color: #E76F51; font-size: 11px; line-height: 18px; }

      /* Section titles inside the settings box */
      .fl-module .fl-section {
        font-weight: 600; font-size: 13.5px; color: #2C3E63;
        border-bottom: 2px solid #E76F51; padding-bottom: 2px;
        margin: 18px 0 10px 0; display: table;
      }

      /* Headings */
      .fl-module h3 {
        font-family: 'Poppins', sans-serif; font-weight: 600; font-size: 18px;
        color: #2C3E63; background: #F1F4F9; border-left: 4px solid #E76F51;
        padding: 8px 14px; border-radius: 6px; margin: 0 0 10px 0;
      }
      .fl-module h4 {
        font-family: 'Poppins', sans-serif; font-weight: 600; font-size: 15px;
        color: #2C3E63; margin: 18px 0 8px 0;
        display: table; border-bottom: 2px solid #E76F51; padding-bottom: 2px;
      }

      /* Tables */
      .fl-module table {
        width: auto; min-width: 360px; background: #fff; font-size: 12.5px;
        border-collapse: separate; border-spacing: 0;
      }
      .fl-module table th {
        background: #2C3E63; color: #fff; font-weight: 600; padding: 5px 12px;
        text-align: center; position: sticky; top: 0;
      }
      .fl-module table th:first-child { border-top-left-radius: 6px; }
      .fl-module table th:last-child  { border-top-right-radius: 6px; }
      .fl-module table td {
        padding: 4px 12px; text-align: center; border-top: 1px solid #E1E8F1;
      }
      .fl-module table tr:nth-child(even) td { background: #F6F8FB; }
      .fl-module table tr:hover td { background: #FCEDE8; }

      /* Scrollable table box */
      .fl-scroll {
        max-height: 320px; overflow-y: auto; overflow-x: auto; display: block;
        width: fit-content; max-width: 100%;
        border: 1px solid #CBD5E3; border-radius: 8px;
      }

      /* Input grid (manual entry) */
      .fl-grid {
        background: #fff; border: 1px solid #CBD5E3; border-radius: 8px;
        padding: 10px 12px 2px 12px; margin-bottom: 8px; overflow-x: auto;
      }
      .fl-grid .form-group { margin-bottom: 6px; }
      .fl-grid .fl-grid-head {
        font-weight: 600; color: #2C3E63; font-size: 12.5px; margin-bottom: 4px;
        text-align: center; word-break: break-word;
      }

      /* Plot box: keeps the plot inside its own frame so nothing overlaps */
      .fl-plot-box {
        background: #fff; border: 1px solid #CBD5E3; border-radius: 8px;
        padding: 6px; overflow: hidden; position: relative;
        width: 100%; max-width: 100%; box-sizing: border-box;
      }
      .fl-plot-box .shiny-plot-output { max-width: 100%; }
      .fl-plot-box img { display: block; max-width: 100%; }

      /* Small notes */
      .fl-note { font-size: 11.5px; color: #6B7A94; margin-top: 4px; }
      .fl-note-plot { clear: both; display: block; margin-top: 12px; margin-bottom: 8px; }
      .fl-warn { font-size: 11.5px; color: #B5472B; margin: 4px 0 8px 0; }
    "))),
    
    # ---- Page layout ----
    div(class = "fl-module",
        tabsetPanel(
          id = ns("tabs"),
          
          # ================= (i) Weighted factor rating =================
          tabPanel(
            "Weighted factor rating", br(),
            sidebarLayout(
              sidebarPanel(width = 3,
                           
                           # ---- Data ----
                           radioButtons(
                             ns("wf_source"), "Data source",
                             choices = c("Example data (cookie factory)" = "example",
                                         "Enter manually"               = "manual",
                                         "Upload a file (.xlsx, .csv)"  = "file"),
                             selected = "example"
                           ),
                           conditionalPanel(
                             condition = sprintf("input['%s'] == 'file'", ns("wf_source")),
                             fileInput(ns("wf_file"), "Upload an Excel or CSV file (.xlsx, .csv)",
                                       accept = c(".xlsx", ".csv")),
                             div(class = "fl-note",
                                 "First column = factor names, second column = weights, ",
                                 "all other columns = scores of the candidate sites.")
                           ),
                           conditionalPanel(
                             condition = sprintf("input['%s'] == 'manual'", ns("wf_source")),
                             textInput(ns("wf_sites"), "Site names (comma-separated, max 6)",
                                       value = "The Neighborhood, Sesame Street, Ronald's Playhouse"),
                             numericInput(ns("wf_nf"), "Number of factors",
                                          value = 4, min = 1, max = 15, step = 1)
                           ),
                           
                           # ---- Options ----
                           div(class = "fl-section", "Scoring settings"),
                           checkboxInput(ns("wf_norm"), "Normalise weights (make them sum to 1)",
                                         value = FALSE),
                           numericInput(ns("wf_max"), "Maximum score of the rating scale",
                                        value = 10, min = 1, step = 1),
                           div(class = "fl-note",
                               "Weighted score of a site = sum over all factors of (weight \u00D7 score). ",
                               "The site with the largest weighted score is preferred.")
              ),
              
              mainPanel(width = 9,
                        h3(textOutput(ns("wf_title"))),
                        
                        conditionalPanel(
                          condition = sprintf("input['%s'] == 'manual'", ns("wf_source")),
                          h4("Inputs: factors, weights and scores"),
                          div(class = "fl-grid", uiOutput(ns("wf_grid")))
                        ),
                        uiOutput(ns("wf_msgs")),
                        
                        h4("Weight \u00D7 score"),
                        div(class = "fl-scroll", tableOutput(ns("wf_contrib"))),
                        
                        h4("Ranking of the sites"),
                        tableOutput(ns("wf_rank")),
                        
                        h4("Weighted score by site"),
                        div(class = "fl-plot-box",
                            plotOutput(ns("wf_plot"), height = "340px", width = "100%")
                        ),
                        div(class = "fl-note fl-note-plot", textOutput(ns("wf_note")))
              )
            )
          ),
          
          # ================= (ii) Locational break-even =================
          tabPanel(
            "Locational break-even", br(),
            sidebarLayout(
              sidebarPanel(width = 3,
                           
                           # ---- Data ----
                           radioButtons(
                             ns("bk_source"), "Data source",
                             choices = c("Example data (AC Delco)"      = "example",
                                         "Enter manually"               = "manual",
                                         "Upload a file (.xlsx, .csv)"  = "file"),
                             selected = "example"
                           ),
                           conditionalPanel(
                             condition = sprintf("input['%s'] == 'file'", ns("bk_source")),
                             fileInput(ns("bk_file"), "Upload an Excel or CSV file (.xlsx, .csv)",
                                       accept = c(".xlsx", ".csv")),
                             div(class = "fl-note",
                                 "Columns in this order: site name, fixed cost per year, ",
                                 "variable cost per unit.")
                           ),
                           conditionalPanel(
                             condition = sprintf("input['%s'] == 'manual'", ns("bk_source")),
                             numericInput(ns("bk_n"), "Number of sites",
                                          value = 3, min = 2, max = 8, step = 1)
                           ),
                           
                           # ---- Volume and price ----
                           div(class = "fl-section", "Volume and price"),
                           numericInput(ns("bk_q"), "Expected annual volume Q",
                                        value = 2000, min = 0, step = 100),
                           numericInput(ns("bk_price"), "Selling price per unit (optional)",
                                        value = 120, min = 0, step = 1),
                           numericInput(ns("bk_qmax"), "Maximum volume shown on the chart",
                                        value = 3000, min = 1, step = 100),
                           div(class = "fl-note",
                               "Total cost of site j: TC = F + v \u00D7 Q. ",
                               "Crossover of two sites (A has the lower fixed cost): ",
                               "Q = (F_B \u2212 F_A) / (v_A \u2212 v_B).")
              ),
              
              mainPanel(width = 9,
                        h3(textOutput(ns("bk_title"))),
                        
                        conditionalPanel(
                          condition = sprintf("input['%s'] == 'manual'", ns("bk_source")),
                          h4("Inputs: fixed and variable cost of each site"),
                          div(class = "fl-grid", uiOutput(ns("bk_grid")))
                        ),
                        uiOutput(ns("bk_msgs")),
                        
                        h4("Total cost at the expected volume"),
                        tableOutput(ns("bk_cost")),
                        
                        h4("Total cost lines"),
                        div(class = "fl-plot-box",
                            plotOutput(ns("bk_plot"), height = "360px", width = "100%")
                        ),
                        div(class = "fl-note fl-note-plot", textOutput(ns("bk_note"))),
                        
                        h4("Crossover volumes"),
                        tableOutput(ns("bk_cross")),
                        
                        h4("Cheapest site by volume range"),
                        tableOutput(ns("bk_env"))
              )
            )
          )
        )
    )
  )
}

location_weighted_breakeven_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    ns <- session$ns
    pal <- c("#2C3E63", "#E76F51", "#4A6FA5", "#2A9D8F", "#E9C46A", "#8E5572", "#6B7A94", "#B5472B")
    
    # ---- Small helpers ----
    # Number as text: no trailing zeros, thousands separator
    fmt_n <- function(x, digits = 2) {
      vapply(x, function(z) {
        if (is.na(z)) "-" else format(round(z, digits), big.mark = ",",
                                      scientific = FALSE, trim = TRUE)
      }, character(1))
    }
    
    # Reads an .xlsx or .csv file
    read_any <- function(f) {
      ext <- tolower(tools::file_ext(f$name))
      validate(need(ext %in% c("xlsx", "csv"), "Please upload an .xlsx or .csv file."))
      if (ext == "csv") {
        df <- read.csv(f$datapath, check.names = FALSE)
        # If only one column was found, the file probably uses ";" as separator
        if (ncol(df) == 1) df <- read.csv2(f$datapath, check.names = FALSE)
        df
      } else {
        as.data.frame(read_excel(f$datapath), check.names = FALSE)
      }
    }
    
    # Table as HTML: text is escaped, selected rows are bold
    html_table <- function(tab, bold = integer(0)) {
      out <- tab
      for (k in seq_along(out)) {
        out[[k]] <- htmltools::htmlEscape(as.character(out[[k]]))
        if (length(bold) > 0) out[[k]][bold] <- paste0("<b>", out[[k]][bold], "</b>")
      }
      names(out) <- htmltools::htmlEscape(names(tab))
      out
    }
    keep_html <- function(x) x
    
    # Keeps what the user already typed when an input grid is redrawn
    keep_val <- function(id, default) {
      v <- isolate(input[[id]])
      if (is.null(v) || (length(v) == 1 && !is.character(v) && is.na(v))) default else v
    }
    
    # =====================================================================
    # (i) WEIGHTED FACTOR RATING
    # =====================================================================
    
    # ---- Example data: cookie factory (lecture slides) ----
    wf_example <- data.frame(
      Factor = c("Material supply", "Quality of life", "Mild climate", "Labor skills"),
      Weight = c(0.1, 0.2, 0.3, 0.4),
      "The Neighborhood"   = c(5, 9, 10, 3),
      "Sesame Street"      = c(9, 8, 6, 4),
      "Ronald's Playhouse" = c(8, 4, 8, 7),
      check.names = FALSE, stringsAsFactors = FALSE
    )
    
    # ---- Site names typed by the user ----
    wf_sites_v <- reactive({
      s <- trimws(strsplit(if (is.null(input$wf_sites)) "" else input$wf_sites, ",")[[1]])
      s <- s[nzchar(s)]
      if (length(s) == 0) s <- "Site 1"
      s <- head(s, 6)
      make.unique(s)
    })
    
    # ---- Input grid for manual entry ----
    output$wf_grid <- renderUI({
      req(input$wf_nf, !is.na(input$wf_nf))
      nF    <- max(1, min(15, as.integer(input$wf_nf)))
      sites <- wf_sites_v()
      nS    <- length(sites)
      sw    <- max(1, floor(7 / nS))
      
      ex_rows <- nrow(wf_example)
      ex_cols <- ncol(wf_example) - 2
      
      head_row <- fluidRow(
        column(3, div(class = "fl-grid-head", "Factor")),
        column(2, div(class = "fl-grid-head", "Weight")),
        lapply(seq_len(nS), function(j) column(sw, div(class = "fl-grid-head", sites[j])))
      )
      
      body_rows <- lapply(seq_len(nF), function(i) {
        fluidRow(
          column(3, textInput(ns(paste0("wf_f_", i)), NULL, width = "100%",
                              value = keep_val(paste0("wf_f_", i),
                                               if (i <= ex_rows) wf_example$Factor[i] else paste("Factor", i)))),
          column(2, numericInput(ns(paste0("wf_w_", i)), NULL, width = "100%", step = 0.05,
                                 value = keep_val(paste0("wf_w_", i),
                                                  if (i <= ex_rows) wf_example$Weight[i] else 0))),
          lapply(seq_len(nS), function(j) {
            column(sw, numericInput(ns(paste0("wf_s_", i, "_", j)), NULL, width = "100%", step = 1,
                                    value = keep_val(paste0("wf_s_", i, "_", j),
                                                     if (i <= ex_rows && j <= ex_cols) wf_example[i, 2 + j] else 1)))
          })
        )
      })
      
      tagList(head_row, body_rows)
    })
    
    # ---- Read the data (example, manual grid or file) ----
    wf_data <- reactive({
      req(input$wf_source)
      
      if (input$wf_source == "example") {
        d <- wf_example
        list(factors = d$Factor, w = d$Weight,
             S = as.matrix(d[, -(1:2), drop = FALSE]), sites = names(d)[-(1:2)])
        
      } else if (input$wf_source == "manual") {
        req(input$wf_nf, !is.na(input$wf_nf))
        nF    <- max(1, min(15, as.integer(input$wf_nf)))
        sites <- wf_sites_v()
        nS    <- length(sites)
        req(!is.null(input[["wf_w_1"]]))
        
        factors <- vapply(seq_len(nF), function(i) {
          v <- input[[paste0("wf_f_", i)]]
          if (is.null(v) || !nzchar(v)) paste("Factor", i) else v
        }, character(1))
        w <- vapply(seq_len(nF), function(i) {
          v <- input[[paste0("wf_w_", i)]]
          if (is.null(v)) NA_real_ else as.numeric(v)
        }, numeric(1))
        S <- matrix(NA_real_, nrow = nF, ncol = nS)
        for (i in seq_len(nF)) for (j in seq_len(nS)) {
          v <- input[[paste0("wf_s_", i, "_", j)]]
          if (!is.null(v)) S[i, j] <- as.numeric(v)
        }
        colnames(S) <- sites
        list(factors = factors, w = w, S = S, sites = sites)
        
      } else {
        req(input$wf_file)
        df <- read_any(input$wf_file)
        validate(need(ncol(df) >= 3,
                      "The file needs at least 3 columns: factor, weight and one site."))
        S <- suppressWarnings(as.matrix(df[, -(1:2), drop = FALSE]))
        suppressWarnings(storage.mode(S) <- "double")
        list(factors = as.character(df[[1]]),
             w = suppressWarnings(as.numeric(df[[2]])),
             S = S, sites = names(df)[-(1:2)])
      }
    })
    
    # ---- Weighted scores ----
    wf_calc <- reactive({
      d <- wf_data()
      validate(need(!anyNA(d$w) && !anyNA(d$S),
                    "Fill every weight and score with a number."),
               need(all(d$w >= 0), "Weights cannot be negative."),
               need(sum(d$w) > 0, "The sum of the weights must be positive."))
      w_used  <- if (isTRUE(input$wf_norm)) d$w / sum(d$w) else d$w
      contrib <- d$S * w_used            # factors x sites (column-wise recycling)
      total   <- round(colSums(contrib), 10)
      c(d, list(w_used = w_used, contrib = contrib, total = total))
    })
    
    # ---- Title at the top ----
    output$wf_title <- renderText({
      r    <- wf_calc()
      best <- r$sites[r$total == max(r$total)]
      paste0("Weighted factor rating \u2014 preferred site: ",
             paste(best, collapse = " / "),
             " (score ", fmt_n(max(r$total), 3), ")")
    })
    
    # ---- Messages: sum of weights and score scale ----
    output$wf_msgs <- renderUI({
      d <- wf_data()
      msgs <- list()
      if (!anyNA(d$w)) {
        s  <- sum(d$w)
        ok <- isTRUE(all.equal(s, 1)) || isTRUE(all.equal(s, 100))
        if (ok) {
          msgs[[length(msgs) + 1]] <- div(class = "fl-note", paste0("Sum of weights = ", fmt_n(s, 3)))
        } else {
          msgs[[length(msgs) + 1]] <- div(
            class = "fl-warn",
            paste0("Sum of weights = ", fmt_n(s, 3), " (not 1 or 100). ",
                   "Fix the weights or tick \"Normalise weights\"."))
        }
      }
      mx <- input$wf_max
      if (!is.null(mx) && !is.na(mx) && !anyNA(d$S) && (any(d$S > mx) || any(d$S < 0))) {
        msgs[[length(msgs) + 1]] <- div(
          class = "fl-warn", paste0("Some scores are outside the scale 0 to ", mx, "."))
      }
      tagList(msgs)
    })
    
    # ---- Weight x score table ----
    output$wf_contrib <- renderTable({
      r   <- wf_calc()
      tab <- data.frame(Factor = r$factors, Weight = fmt_n(r$w_used, 3),
                        stringsAsFactors = FALSE, check.names = FALSE)
      for (j in seq_along(r$sites)) tab[[r$sites[j]]] <- fmt_n(r$contrib[, j], 3)
      tot <- c("Total", fmt_n(sum(r$w_used), 3), fmt_n(r$total, 3))
      tab <- rbind(tab, setNames(as.list(tot), names(tab)))
      html_table(tab, bold = nrow(tab))
    }, sanitize.text.function = keep_html)
    
    # ---- Ranking table ----
    output$wf_rank <- renderTable({
      r   <- wf_calc()
      tab <- data.frame(Rank = rank(-r$total, ties.method = "min"),
                        Site = r$sites,
                        "Weighted score" = fmt_n(r$total, 3),
                        check.names = FALSE, stringsAsFactors = FALSE)
      tab <- tab[order(tab$Rank), , drop = FALSE]
      html_table(tab, bold = which(tab$Rank == 1))
    }, sanitize.text.function = keep_html)
    
    # ---- Stacked bar chart: contribution of each factor ----
    output$wf_plot <- renderPlot({
      r    <- wf_calc()
      ord  <- order(-r$total)
      M    <- r$contrib[, ord, drop = FALSE]
      tot  <- colSums(M)
      cols <- colorRampPalette(c("#2C3E63", "#4A6FA5", "#9DB4D3", "#E9C46A", "#E76F51"))(nrow(M))
      
      par(bg = "#FFFFFF", mar = c(5, 4.5, 3, 11), cex.main = 1, cex.lab = 0.9, cex.axis = 0.85)
      bp <- barplot(M, names.arg = r$sites[ord], col = cols, border = "white",
                    ylim = c(0, max(tot) * 1.15), ylab = "Weighted score",
                    main = "Weighted score by site (stacked by factor)")
      grid(nx = NA, ny = NULL, col = "#E1E8F1")
      text(bp, tot, labels = fmt_n(tot, 2), pos = 3, font = 2, cex = 0.9, col = "#26324A")
      legend(par("usr")[2], par("usr")[4], legend = r$factors, fill = cols,
             bty = "n", cex = 0.8, xpd = TRUE)
    }, res = 96)
    
    output$wf_note <- renderText({
      paste0("Bar height = weighted score of the site; the coloured parts show how much ",
             "each factor contributes (weight \u00D7 score). Weights and scores are subjective, ",
             "so check how sensitive the ranking is to them.")
    })
    
    # =====================================================================
    # (ii) LOCATIONAL BREAK-EVEN
    # =====================================================================
    
    # ---- Example data: AC Delco (lecture slides) ----
    bk_example <- data.frame(
      Site     = c("Akron", "Bowling Green", "Chicago"),
      Fixed    = c(30000, 60000, 110000),
      Variable = c(75, 45, 25),
      stringsAsFactors = FALSE
    )
    
    # ---- Input grid for manual entry ----
    output$bk_grid <- renderUI({
      req(input$bk_n, !is.na(input$bk_n))
      n <- max(2, min(8, as.integer(input$bk_n)))
      
      head_row <- fluidRow(
        column(4, div(class = "fl-grid-head", "Site")),
        column(4, div(class = "fl-grid-head", "Fixed cost F (per year)")),
        column(4, div(class = "fl-grid-head", "Variable cost v (per unit)"))
      )
      body_rows <- lapply(seq_len(n), function(i) {
        fluidRow(
          column(4, textInput(ns(paste0("bk_s_", i)), NULL, width = "100%",
                              value = keep_val(paste0("bk_s_", i),
                                               if (i <= 3) bk_example$Site[i] else paste("Site", i)))),
          column(4, numericInput(ns(paste0("bk_f_", i)), NULL, width = "100%", min = 0, step = 1000,
                                 value = keep_val(paste0("bk_f_", i),
                                                  if (i <= 3) bk_example$Fixed[i] else 0))),
          column(4, numericInput(ns(paste0("bk_v_", i)), NULL, width = "100%", min = 0, step = 1,
                                 value = keep_val(paste0("bk_v_", i),
                                                  if (i <= 3) bk_example$Variable[i] else 0)))
        )
      })
      tagList(head_row, body_rows)
    })
    
    # ---- Read the data (example, manual grid or file) ----
    bk_data <- reactive({
      req(input$bk_source)
      
      if (input$bk_source == "example") {
        list(site = bk_example$Site, F = bk_example$Fixed, v = bk_example$Variable)
        
      } else if (input$bk_source == "manual") {
        req(input$bk_n, !is.na(input$bk_n))
        n <- max(2, min(8, as.integer(input$bk_n)))
        req(!is.null(input[["bk_f_1"]]))
        site <- vapply(seq_len(n), function(i) {
          v <- input[[paste0("bk_s_", i)]]
          if (is.null(v) || !nzchar(v)) paste("Site", i) else v
        }, character(1))
        num <- function(prefix) vapply(seq_len(n), function(i) {
          v <- input[[paste0(prefix, i)]]
          if (is.null(v)) NA_real_ else as.numeric(v)
        }, numeric(1))
        list(site = site, F = num("bk_f_"), v = num("bk_v_"))
        
      } else {
        req(input$bk_file)
        df <- read_any(input$bk_file)
        validate(need(ncol(df) >= 3,
                      "The file needs 3 columns: site, fixed cost and variable cost."))
        list(site = as.character(df[[1]]),
             F = suppressWarnings(as.numeric(df[[2]])),
             v = suppressWarnings(as.numeric(df[[3]])))
      }
    })
    
    bk_calc <- reactive({
      d <- bk_data()
      validate(need(length(d$site) >= 2, "Enter at least two sites."),
               need(!anyNA(d$F) && !anyNA(d$v), "Fill every fixed and variable cost with a number."),
               need(all(d$F >= 0) && all(d$v >= 0), "Costs cannot be negative."),
               need(!is.null(input$bk_q) && !is.na(input$bk_q) && input$bk_q >= 0,
                    "Volume Q must be a non-negative number."))
      list(site = make.unique(d$site), F = d$F, v = d$v, Q = input$bk_q)
    })
    
    # ---- Crossover volume of every pair of sites ----
    # Site A is the one with the lower fixed cost:  Q = (F_B - F_A) / (v_A - v_B)
    crossovers <- function(site, F, v) {
      out <- list()
      n <- length(site)
      for (i in seq_len(n - 1)) for (j in (i + 1):n) {
        a <- i; b <- j
        if (F[a] > F[b]) { a <- j; b <- i }
        if (isTRUE(all.equal(v[a], v[b]))) {
          q  <- NA_real_
          cm <- if (isTRUE(all.equal(F[a], F[b]))) "Identical cost lines"
          else "Parallel lines: never cross"
        } else {
          q  <- (F[b] - F[a]) / (v[a] - v[b])
          cm <- if (q > 0) "Crossover" else "No crossover for Q > 0"
        }
        out[[length(out) + 1]] <- data.frame(A = site[a], B = site[b], Q = q,
                                             Comment = cm, stringsAsFactors = FALSE)
      }
      do.call(rbind, out)
    }
    
    # ---- Cheapest site along the volume axis (lower envelope) ----
    envelope <- function(site, F, v) {
      cx    <- crossovers(site, F, v)
      qs    <- cx$Q[!is.na(cx$Q) & cx$Q > 0]
      bp    <- sort(unique(c(0, qs)))
      upper <- c(bp[-1], Inf)
      best  <- character(length(bp))
      for (k in seq_along(bp)) {
        test <- if (is.finite(upper[k])) (bp[k] + upper[k]) / 2 else bp[k] + max(1, abs(bp[k]))
        best[k] <- site[which.min(round(F + v * test, 8))]
      }
      grp <- cumsum(c(TRUE, best[-1] != best[-length(best)]))
      data.frame(from = as.vector(tapply(bp, grp, min)),
                 to   = as.vector(tapply(upper, grp, max)),
                 site = as.vector(tapply(best, grp, function(x) x[1])),
                 stringsAsFactors = FALSE)
    }
    
    price_on <- reactive(!is.null(input$bk_price) && !is.na(input$bk_price) && input$bk_price > 0)
    
    # ---- Title at the top ----
    output$bk_title <- renderText({
      k    <- bk_calc()
      tc   <- k$F + k$v * k$Q
      best <- k$site[round(tc, 8) == round(min(tc), 8)]
      paste0("Locational break-even \u2014 cheapest site at Q = ", fmt_n(k$Q, 0), ": ",
             paste(best, collapse = " / "), " (total cost ", fmt_n(min(tc), 2), ")")
    })
    
    output$bk_msgs <- renderUI({
      k <- bk_calc()
      if (price_on()) {
        tc <- k$F + k$v * k$Q
        div(class = "fl-note",
            paste0("The price is the same at every site, so the sites are compared on cost only. ",
                   "Profit at the cheapest site = ", fmt_n(input$bk_price * k$Q - min(tc), 2), "."))
      }
    })
    
    # ---- Cost table at the expected volume ----
    output$bk_cost <- renderTable({
      k   <- bk_calc()
      tc  <- k$F + k$v * k$Q
      tab <- data.frame(Site = k$site,
                        "Fixed cost F" = fmt_n(k$F),
                        "Variable cost v" = fmt_n(k$v),
                        "Total cost" = fmt_n(tc),
                        Rank = rank(round(tc, 8), ties.method = "min"),
                        check.names = FALSE, stringsAsFactors = FALSE)
      names(tab)[4] <- paste0("Total cost at Q = ", fmt_n(k$Q, 0))
      if (price_on()) {
        p <- input$bk_price
        tab[["Profit = p\u00D7Q \u2212 TC"]] <- fmt_n(p * k$Q - tc)
        be <- ifelse(p > k$v, k$F / (p - k$v), NA_real_)
        tab[["Revenue break-even volume"]] <- ifelse(is.na(be), "never (p \u2264 v)", fmt_n(be, 1))
      }
      tab <- tab[order(tab$Rank), , drop = FALSE]
      html_table(tab, bold = which(tab$Rank == 1))
    }, sanitize.text.function = keep_html)
    
    # ---- Cost lines ----
    output$bk_plot <- renderPlot({
      k    <- bk_calc()
      n    <- length(k$site)
      cols <- rep_len(pal, n)
      qm   <- if (is.null(input$bk_qmax) || is.na(input$bk_qmax)) 0 else input$bk_qmax
      qmax <- max(qm, k$Q * 1.1, 1)
      ymax <- max(k$F + k$v * qmax) * 1.05
      tc   <- k$F + k$v * k$Q
      best <- round(tc, 8) == round(min(tc), 8)
      
      par(bg = "#FFFFFF", mar = c(5, 8, 3, 1.5), cex.main = 1, cex.lab = 0.9, cex.axis = 0.85)
      plot(NA, xlim = c(0, qmax), ylim = c(0, ymax), xaxt = "n", yaxt = "n",
           xaxs = "i", yaxs = "i", xlab = "Annual volume Q", ylab = "",
           main = "Total cost lines:  TC = F + v \u00D7 Q")
      mtext("Total annual cost", side = 2, line = 6, cex = 0.9)
      ax <- axTicks(1); axis(1, at = ax, labels = format(ax, big.mark = ",", scientific = FALSE, trim = TRUE))
      ay <- axTicks(2); axis(2, at = ay, las = 1,
                             labels = format(ay, big.mark = ",", scientific = FALSE, trim = TRUE))
      grid(col = "#E1E8F1")
      
      # Cost lines
      for (j in seq_len(n)) abline(a = k$F[j], b = k$v[j], col = cols[j], lwd = 2.2)
      
      # Crossover volumes where the cheapest site changes
      en <- envelope(k$site, k$F, k$v)
      qs <- en$from[-1]
      qs <- qs[qs <= qmax]
      for (q in qs) {
        y <- min(k$F + k$v * q)
        segments(q, 0, q, y, lty = 2, col = "#6B7A94")
        text(q, 0, labels = paste0("Q = ", fmt_n(q, 0)),
             srt = 90, adj = c(-0.15, -0.5), cex = 0.8, col = "#6B7A94")
      }
      
      # Expected volume
      abline(v = k$Q, lwd = 1.6, col = "#26324A")
      points(rep(k$Q, n), tc, pch = 19, col = cols, cex = ifelse(best, 1.9, 1.1))
      
      legend("topleft", legend = k$site, col = cols, lwd = 2.2, bty = "n", cex = 0.9)
    }, res = 96)
    
    output$bk_note <- renderText({
      "Dashed lines: volumes where the cheapest site changes. Black line: expected volume. The larger dot is the cheapest site at that volume."
    })
    
    # ---- Crossover table ----
    output$bk_cross <- renderTable({
      k   <- bk_calc()
      cx  <- crossovers(k$site, k$F, k$v)
      bp  <- envelope(k$site, k$F, k$v)$from[-1]
      on_env <- !is.na(cx$Q) & vapply(cx$Q, function(q) any(abs(bp - q) < 1e-6), logical(1))
      cm <- ifelse(on_env, "Cheapest site changes here", cx$Comment)
      cm[!on_env & !is.na(cx$Q) & cx$Q > 0] <- "Crossover, but not on the lowest-cost envelope"
      tab <- data.frame("Site A (lower F)" = cx$A, "Site B" = cx$B,
                        "Crossover volume" = fmt_n(cx$Q, 2), Comment = cm,
                        check.names = FALSE, stringsAsFactors = FALSE)
      html_table(tab, bold = which(on_env))
    }, sanitize.text.function = keep_html)
    
    # ---- Cheapest site by volume range ----
    output$bk_env <- renderTable({
      k   <- bk_calc()
      en  <- envelope(k$site, k$F, k$v)
      tab <- data.frame("Volume from" = fmt_n(en$from, 2),
                        "Volume to" = ifelse(is.finite(en$to), fmt_n(en$to, 2), "and above"),
                        "Cheapest site" = en$site,
                        check.names = FALSE, stringsAsFactors = FALSE)
      html_table(tab)
    }, sanitize.text.function = keep_html)
    
  })
}