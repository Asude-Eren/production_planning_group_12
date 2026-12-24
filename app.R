library(shiny)
library(bslib)
library(forecast)

for (f in list.files("R", pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE)) {
  source(f, local = TRUE)
}

navy  <- "#17284B"
page  <- "#EEF1F6"
edge  <- "#C9D1E0"
focus <- "#2F6FED"

app_theme <- bs_theme(
  version = 5,
  bg = page, fg = "#1B2433",
  primary = navy, secondary = "#5B6780",
  base_font    = font_google("IBM Plex Sans"),
  heading_font = font_google("IBM Plex Serif", wght = c(500, 600)),
  "border-radius" = "2px"
)

app_css <- sprintf("
  /* Top bar: solid navy, active item becomes a folder tab that sits on the bottom edge */
  .navbar { background: %1$s !important; box-shadow: none; border: 0;
            padding: 16px 24px 0 24px; min-height: 72px; }
  .navbar > .container-fluid { flex-wrap: wrap; align-items: flex-end;
                               padding: 0; margin: 0; }
  .navbar-brand { font-family: 'IBM Plex Serif', serif; font-weight: 600;
                  font-size: 1.3rem; line-height: 1.2; color: #FFFFFF !important;
                  padding: 0 0 13px 0; margin: 0 36px 0 0; }

  /* Menu always in one row, never collapsed */
  .navbar-toggler { display: none !important; }
  .navbar .navbar-collapse { display: flex !important; flex-basis: auto; flex-grow: 1;
                             align-items: flex-end; }
  .navbar .navbar-nav { flex-direction: row !important; flex-wrap: wrap;
                        align-items: flex-end; margin: 0; padding: 0; gap: 2px; }
  .navbar .navbar-nav .nav-item { margin: 0; }
  .navbar .navbar-nav .dropdown-menu { position: absolute !important; }

  .navbar .nav-link { color: rgba(255,255,255,.88) !important; font-weight: 500;
                      line-height: 1.2; padding: .8rem 1.25rem;
                      border-radius: 4px 4px 0 0; }
  .navbar .nav-link:hover { background: rgba(255,255,255,.12); color: #FFFFFF !important; }
  .navbar .nav-link.active,
  .navbar .nav-link.show { background: %2$s; color: %1$s !important; font-weight: 600; }
  /* No clipped focus ring on the tabs: keyboard focus is shown as an inner underline */
  .navbar .nav-link:focus, .navbar .nav-link:focus-visible { outline: none; box-shadow: none; }
  .navbar .nav-link:focus-visible { box-shadow: inset 0 -3px 0 %4$s; }

  .dropdown-menu { background: #FFFFFF; border: 1px solid %3$s; border-top: 3px solid %1$s;
                   border-radius: 0 0 3px 3px; box-shadow: none; padding: 6px 0;
                   min-width: 270px; margin-top: 0; }
  .dropdown-header { color: #5B6780; font-size: .85rem; font-weight: 600; padding-top: 10px; }
  .dropdown-divider { border-color: %3$s; }
  .dropdown-item { color: %1$s; padding: 6px 18px; }
  .dropdown-item:hover { background: %2$s; color: %1$s; }
  .dropdown-item.active { background: %1$s; color: #FFFFFF; }

  /* Working area */
  .container-fluid { padding-top: 20px; padding-bottom: 32px; }
  .navbar > .container-fluid { padding-top: 0; padding-bottom: 0; }
  h1, h2, h3, h4 { color: %1$s; }
  .well { background: #FFFFFF; border: 1px solid %3$s; border-radius: 2px; box-shadow: none; }
  .shiny-plot-output { background: #FFFFFF; border: 1px solid %3$s;
                       border-radius: 2px; padding: 6px; }
  .btn { border-radius: 2px; font-weight: 500; }
  .btn-primary { background: %1$s; border-color: %1$s; }
  .btn-primary:hover { background: #0F1B36; border-color: #0F1B36; }
  .form-control, .selectize-input { border-radius: 2px !important; border-color: #AAB4C8; }
  a:focus-visible, button:focus-visible, .form-control:focus {
    outline: 3px solid %4$s; outline-offset: 2px; }
  .navbar a:focus-visible { outline: none; }
  table.dataTable thead th, .table thead th { border-bottom: 2px solid %1$s; }
", navy, page, edge, focus)

ui <- navbarPage(
  title = "Production Planning & Control I",
  id = "nav",
  theme = app_theme,
  header = tags$head(tags$style(HTML(app_css))),
  collapsible = FALSE,
  
  navbarMenu("Basic Tools",
             tabPanel("Learning Curve", learning_curve_ui("learning_curve"))
  ),
  
  navbarMenu("Forecasting",
             
             "Stationary series",
             tabPanel("Moving Average",
                      moving_average_ui("moving_average")),
             tabPanel("Weighted Moving Average",
                      weighted_moving_average_ui("weighted_moving_average")),
             tabPanel("Simple Exponential Smoothing",
                      simple_exponential_ui("ses_mod")),
             tabPanel("Seasonal Factors (Quick & Dirty)",
                      seasonal_quick_ui("seasonal_quick")),
             
             "----",
             
             "Trend series",
             tabPanel("Holt's Method",
                      holts_method_ui("holts1")),
             
             "----",
             
             "Seasonal series",
             
             tabPanel("Seasonal Decomposition (MA)",
                      seasonal_decomp_ui("seasonal_decomp")),
             tabPanel("Winters' Method",
                      winters_method_ui("winters1")),
             
             
             "----",
             
             "Box-Jenkins",
             tabPanel("Box-Jenkins",
                      box_jenkins_ui("box_jenkins"))
  ),
  
  navbarMenu("Aggregate Planning",
             tabPanel("Heuristic Plans",
                      heuristicPlansUI("heuristic_plans")),
             tabPanel("Linear Programming",
                      linear_programming_ui("linear_programming")),
             tabPanel("Transportation Method",
                      transportation_ui("transportation")),
             tabPanel("Disaggregation (Square-Root Rule)",
                      disaggregation_ui("disaggregation"))
  ),
  
  navbarMenu("Facility Layout",
             tabPanel("From-to Chart",
                      from_to_chart_ui("from_to_chart")),
             tabPanel("Assignment Model",
                      assignment_model_ui("assignment_model")),
             tabPanel("Pairwise Exchange (CRAFT)", 
                      pairwise_exchange_ui("pairwise_exchange"))
  ),
  
  navbarMenu("Facility Location",
             tabPanel("Weighted Factor & Break-even",
                      location_weighted_breakeven_ui("loc_wb")),
             tabPanel("Load-Distance & Centre of Gravity",
                      load_distance_cog_ui("load_distance_cog")),
             tabPanel("Single Facility Minisum (Rectilinear & Weiszfeld)",
                      single_facility_minisum_ui("single_facility_minisum"))
             
             
  ),
  
  navbarMenu("Inventory Planning",
             tabPanel("ABC Analysis",
                      abc_analysis_ui("abc")),
             tabPanel("EOQ and Reorder Point",
                      eoq_reorder_point_ui("eoq_rop")),
             tabPanel("Production Lot Size (EPQ)", production_lot_size_epq_ui("production_lot_size_epq"))
  )
)

server <- function(input, output, session) {
  learning_curve_server("learning_curve")
  
  moving_average_server("moving_average")
  weighted_moving_average_server("weighted_moving_average")
  simple_exponential_server("ses_mod")
  holts_method_server("holts1")
  seasonal_quick_server("seasonal_quick")
  seasonal_decomp_server("seasonal_decomp")
  winters_method_server("winters1")
  box_jenkins_server("box_jenkins")
  
  heuristicPlansServer("heuristic_plans")
  linear_programming_server("linear_programming")
  transportation_server("transportation")
  disaggregation_server("disaggregation")
  
  from_to_chart_server("from_to_chart")
  assignment_model_server("assignment_model")
  pairwise_exchange_server("pairwise_exchange")
  
  location_weighted_breakeven_server("loc_wb")
  load_distance_cog_server("load_distance_cog")
  single_facility_minisum_server("single_facility_minisum")
  
  abc_analysis_server("abc")
  eoq_reorder_point_server("eoq_rop")
  production_lot_size_epq_server("production_lot_size_epq")
  
}

shinyApp(ui, server)
