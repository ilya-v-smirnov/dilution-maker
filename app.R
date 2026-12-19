# ==============================================================================
# app.R
# Laboratory Dilution & Solution Preparation Application
# ==============================================================================

library(shiny)
library(shinyjs)

# Source all modules
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) {
  source(f, local = TRUE)
}

# Create missing database files (first run, or private files not in git)
init_data_files("data")

# ==============================================================================
# UI
# ==============================================================================

ui <- tagList(
  useShinyjs(),
  tags$head(tags$style(HTML(SERIES_TOTAL_CSS))),
  navbarPage(
    title = "Lab Dilution Planner",
    theme = bslib::bs_theme(version = 5, bootswatch = "flatly"),

    # --- Tab 1: Single Dilution ---
    tabPanel("Single Dilution",
      icon = icon("flask"),
      single_dilution_ui("single_dil")
    ),

    # --- Tab 2: Multi-Step Planner ---
    tabPanel("Multi-Step Planner",
      icon = icon("layer-group"),
      multistep_dilution_ui("multi_dil")
    ),

    # --- Tab 3: MW-Based Preparation ---
    tabPanel("MW-Based Preparation",
      icon = icon("atom"),
      mw_based_ui("mw_based")
    ),

    # --- Tab 4: Dry Substance ---
    tabPanel("Dry Substance",
      icon = icon("weight-hanging"),
      dry_substance_ui("dry_sub")
    ),

    # --- Tab 5: Dilution Series (from a saved recipe) ---
    tabPanel("Dilution Series",
      icon = icon("vials"),
      dilution_series_ui("dil_series")
    ),

    # --- Tab 6: Saved Recipes ---
    tabPanel("Saved Recipes",
      icon = icon("bookmark"),
      saved_recipes_ui("recipes")
    ),

    # --- Tab 7: Databases (MW, stocks; module in R/ui_mw_database.R) ---
    tabPanel("Databases",
      icon = icon("database"),
      mw_database_ui("mw_db")
    )
  ),

  # Slide-out history of saved recipes (right edge, over the page)
  history_panel_ui("history")
)

# ==============================================================================
# Server
# ==============================================================================

server <- function(input, output, session) {

  # --- Databases as reactives (so updates propagate everywhere) ---
  proteins_db   <- reactiveVal(load_proteins_db("data"))
  substances_db <- reactiveVal(load_substances_db("data"))
  stocks_db     <- reactiveVal(load_stocks_db("data"))
  pipettes_db   <- reactiveVal(load_pipettes_db("data"))

  # --- Session memory ---
  memory <- reactiveVal(init_memory())

  # --- Module servers ---
  single_dilution_server("single_dil", memory, stocks_db, pipettes_db)
  multistep_dilution_server("multi_dil", memory, stocks_db, pipettes_db)
  mw_based_server("mw_based", memory, proteins_db, stocks_db, pipettes_db)
  dry_substance_server("dry_sub", memory, substances_db)
  dilution_series_server("dil_series", memory, pipettes_db)
  saved_recipes_server("recipes", memory, data_dir = "data")
  history_panel_server("history", memory)
  mw_database_server("mw_db", proteins_db, substances_db, stocks_db, pipettes_db,
                     data_dir = "data")
}

# ==============================================================================
# Run
# ==============================================================================

shinyApp(ui = ui, server = server)
