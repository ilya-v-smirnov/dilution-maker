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

# Logo next to the app name in the navbar (files are served from www/)
APP_LOGO_CSS <- "
.app-brand { display: inline-flex; align-items: center; gap: 0.5rem; }
.app-logo  { height: 1.9rem; width: 1.9rem; }
.buffer-source .form-group { margin-bottom: 0; }
/* nine tabs in one row on laptop screens */
@media (min-width: 1200px) and (max-width: 1700px) {
  .navbar .navbar-nav { font-size: 0.88rem; }
  .navbar .navbar-nav .nav-link { padding-left: 0.4rem; padding-right: 0.4rem; }
  .navbar .navbar-brand { font-size: 1.1rem; margin-right: 0.5rem; }
}
@media (min-width: 1200px) and (max-width: 1530px) {
  .navbar .navbar-nav .nav-link i { display: none; }
}
@media (min-width: 1200px) and (max-width: 1330px) {
  .navbar .navbar-nav { font-size: 0.82rem; }
  .navbar .navbar-nav .nav-link { padding-left: 0.3rem; padding-right: 0.3rem; }
  .navbar .navbar-brand { font-size: 1rem; }
}
/* Russian tab names are longer */
@media (min-width: 1200px) and (max-width: 1800px) {
  html[lang=ru] .navbar .navbar-nav .nav-link i { display: none; }
}
@media (min-width: 1200px) and (max-width: 1430px) {
  html[lang=ru] .navbar .navbar-nav { font-size: 0.8rem; }
  html[lang=ru] .navbar .navbar-nav .nav-link { padding-left: 0.3rem; padding-right: 0.3rem; }
  html[lang=ru] .navbar .navbar-brand { font-size: 1rem; }
}
@media (min-width: 1200px) and (max-width: 1330px) {
  html[lang=ru] .navbar .navbar-nav { font-size: 0.75rem; }
  html[lang=ru] .navbar .navbar-nav .nav-link { padding-left: 0.2rem; padding-right: 0.2rem; }
}
"

# A function, so that every page load uses the current saved settings.
# The texts here are always English; language_script() translates the page
ui <- function(req) {
  settings <- load_app_settings("data")
  ask <- function(tab) ask_precision_setting(settings, tab)
  tagList(
  useShinyjs(),
  tags$head(
    tags$style(HTML(SERIES_TOTAL_CSS)),
    tags$style(HTML(APP_LOGO_CSS)),
    tags$style(HTML(LANGUAGE_CSS)),
    tags$link(rel = "icon", type = "image/svg+xml", href = "logo.svg"),
    tags$link(rel = "icon", type = "image/png", sizes = "32x32", href = "favicon-32.png"),
    tags$link(rel = "apple-touch-icon", href = "apple-touch-icon.png")
  ),
  add_language_switch(navbarPage(
    title = tags$span(class = "app-brand",
                      tags$img(src = "logo.svg", alt = "", class = "app-logo"),
                      "Lab Dilution Planner"),
    windowTitle = "Lab Dilution Planner",
    theme = bslib::bs_theme(version = 5, bootswatch = "flatly"),

    # --- Tab 1: Single Dilution ---
    tabPanel("Single Dilution",
      icon = icon("flask"),
      single_dilution_ui("single_dil", tab_defaults(settings, "single"), ask("single"))
    ),

    # --- Tab 2: Multi-Step Planner ---
    tabPanel("Multi-Step Planner",
      icon = icon("layer-group"),
      multistep_dilution_ui("multi_dil", tab_defaults(settings, "multi"), ask("multi"))
    ),

    # --- Tab 3: MW-Based Preparation ---
    tabPanel("MW-Based Preparation",
      icon = icon("atom"),
      mw_based_ui("mw_based", tab_defaults(settings, "mw"), ask("mw"))
    ),

    # --- Tab 4: Dry Substance ---
    tabPanel("Dry Substance",
      icon = icon("weight-hanging"),
      dry_substance_ui("dry_sub", tab_defaults(settings, "dry"))
    ),

    # --- Tab 5: Dilution Series (from a saved recipe) ---
    tabPanel("Dilution Series",
      icon = icon("vials"),
      dilution_series_ui("dil_series", tab_defaults(settings, "series"), ask("series"))
    ),

    # --- Tab 6: Buffers & Solutions (prepares recipes from the database) ---
    tabPanel("Buffers & Solutions",
      icon = icon("flask-vial"),
      buffers_ui("buffers")
    ),

    # --- Tab 7: Saved Results (everything saved to memory; export) ---
    tabPanel("Saved Results",
      icon = icon("bookmark"),
      saved_recipes_ui("recipes")
    ),

    # --- Tab 8: Databases (MW, stocks, liquid stocks, buffer recipes) ---
    tabPanel("Databases",
      icon = icon("database"),
      mw_database_ui("mw_db")
    ),

    # --- Tab 9: Settings (defaults kept between sessions) ---
    tabPanel("Settings",
      icon = icon("gear"),
      settings_ui("settings", settings)
    )
  )),

  # Slide-out history of saved results (right edge, over the page)
  history_panel_ui("history"),

  # Translates the page; must come after everything above
  language_script(settings$language)
  )
}

# ==============================================================================
# Server
# ==============================================================================

server <- function(input, output, session) {

  # --- Interface language (buttons at the right end of the navbar) ---
  language_server(input, session, data_dir = "data")

  # --- Databases as reactives (so updates propagate everywhere) ---
  proteins_db   <- reactiveVal(load_proteins_db("data"))
  substances_db <- reactiveVal(load_substances_db("data"))
  stocks_db     <- reactiveVal(load_stocks_db("data"))
  liquid_stocks_db <- reactiveVal(load_liquid_stocks_db("data"))
  buffer_recipes_db <- reactiveVal(load_buffer_recipes_db("data"))
  pipettes_db   <- reactiveVal(load_pipettes_db("data"))

  # --- Saved settings (defaults of the tabs, precision dialog switch) ---
  app_settings <- reactiveVal(load_app_settings("data"))
  defaults_of <- function(tab) reactive(tab_defaults(app_settings(), tab))
  ask_precision <- function(tab) reactive(ask_precision_setting(app_settings(), tab))

  # --- Session memory ---
  memory <- reactiveVal(init_memory())

  # --- Module servers ---
  single_dilution_server("single_dil", memory, stocks_db, pipettes_db,
                         defaults_of("single"), ask_precision("single"))
  multistep_dilution_server("multi_dil", memory, stocks_db, pipettes_db,
                            defaults_of("multi"), ask_precision("multi"))
  mw_based_server("mw_based", memory, proteins_db, stocks_db, pipettes_db,
                  defaults_of("mw"), ask_precision("mw"))
  dry_substance_server("dry_sub", memory, substances_db, defaults_of("dry"))
  dilution_series_server("dil_series", memory, pipettes_db,
                         defaults_of("series"), ask_precision("series"))
  buffers_server("buffers", memory, buffer_recipes_db, substances_db, liquid_stocks_db)
  settings_server("settings", app_settings, pipettes_db, data_dir = "data")
  saved_recipes_server("recipes", memory, data_dir = "data")
  history_panel_server("history", memory)
  mw_database_server("mw_db", proteins_db, substances_db, stocks_db, liquid_stocks_db,
                     buffer_recipes_db, pipettes_db, data_dir = "data")
}

# ==============================================================================
# Run
# ==============================================================================

shinyApp(ui = ui, server = server)
