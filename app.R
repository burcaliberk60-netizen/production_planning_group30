library(shiny)

# --- Cohesive Executive Color Palette ---
# Primary Navy:   #1B2A4A
# Accent Copper:  #B85028
# Steel Blue:     #4A7C9B
# Emerald Teal:   #2E7D6B
# Canvas Light:   #F7F8FA

app_css <- "
  body {
    background-color: #F7F8FA;
    color: #1E293B;
    font-family: 'Segoe UI', -apple-system, BlinkMacSystemFont, Roboto, sans-serif;
  }
  .navbar-default {
    background-color: #1B2A4A;
    border-color: #131E36;
    box-shadow: 0 2px 6px rgba(27, 42, 74, 0.15);
  }
  .navbar-default .navbar-brand {
    color: #FFFFFF !important;
    font-weight: 700;
    letter-spacing: 0.3px;
  }
  .navbar-default .navbar-nav > li > a {
    color: #CBD5E1 !important;
    font-weight: 500;
    transition: all 0.2s ease;
  }
  .navbar-default .navbar-nav > li > a:hover {
    color: #FFFFFF !important;
    background-color: rgba(255, 255, 255, 0.08) !important;
  }
  .navbar-default .navbar-nav > .active > a,
  .navbar-default .navbar-nav > .active > a:focus,
  .navbar-default .navbar-nav > .active > a:hover {
    color: #FFFFFF !important;
    background-color: #B85028 !important;
    font-weight: 600;
  }
  .well {
    background-color: #FFFFFF;
    border: 1px solid #E2E8F0;
    border-radius: 8px;
    box-shadow: 0 1px 3px rgba(0, 0, 0, 0.04);
  }
  .pp-card {
    background-color: #FFFFFF;
    border: 1px solid #E2E8F0;
    border-radius: 8px;
    padding: 20px;
    margin-bottom: 18px;
    box-shadow: 0 1px 4px rgba(0, 0, 0, 0.04);
  }
  .pp-banner {
    background-color: #FFFFFF;
    border-left: 5px solid #B85028;
    border-top: 1px solid #E2E8F0;
    border-right: 1px solid #E2E8F0;
    border-bottom: 1px solid #E2E8F0;
    border-radius: 6px;
    padding: 14px 18px;
    margin-bottom: 18px;
    font-size: 15px;
    font-weight: 600;
    color: #1B2A4A;
  }
  .pp-section-title {
    color: #1B2A4A;
    font-size: 16px;
    font-weight: 700;
    margin-top: 0;
    margin-bottom: 12px;
    padding-bottom: 6px;
    border-bottom: 2px solid #E2E8F0;
  }
  .control-label {
    color: #1B2A4A;
    font-weight: 600;
    font-size: 13px;
  }
  .btn-primary {
    background-color: #1B2A4A;
    border-color: #1B2A4A;
  }
  .btn-primary:hover {
    background-color: #B85028;
    border-color: #B85028;
  }
  table.table {
    background-color: #FFFFFF;
    font-size: 13.5px;
  }
  table.table th {
    background-color: #1B2A4A;
    color: #FFFFFF;
    font-weight: 600;
    border-bottom: none !important;
  }
"

ui <- navbarPage(
  title = "Production Planning",
  header = tags$head(tags$style(HTML(app_css))),
  tabPanel("Learning Curve", learning_ui("learning")),
  tabPanel("Forecasting", forecasting_ui("forecasting")),
  tabPanel("Aggregate Planning", aggregate_planning_ui("aggregate_planning")),
  tabPanel("Facility Layout", facility_layout_ui("facility_layout")),
  tabPanel("Facility Location", facility_location_ui("facility_location"))
)

server <- function(input, output, session) {
  learning_server("learning")
  forecasting_server("forecasting")
  aggregate_planning_server("aggregate_planning")
  facility_layout_server("facility_layout")
  facility_location_server("facility_location")
}

shinyApp(ui, server)
