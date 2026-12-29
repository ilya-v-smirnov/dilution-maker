# ==============================================================================
# ui_dilution_series.R
# UI and server logic for the Dilution Series tab: a series of dilutions made
# from a recipe saved in memory (calculations in R/dilution_series.R). The
# series is saved into the stock recipe, in its own Saved Recipes section.
# ==============================================================================

dilution_series_ui <- function(id, defaults = tab_defaults(list(), "series"),
    ask_precision = TRUE) {
  ns <- NS(id)
  d <- defaults
  mode_is <- function(m) paste0("input['", ns("series_mode"), "'] == '", m, "'")

  tagList(
    fluidRow(
      column(4, id = ns("inputs_panel"),
        wellPanel(
          h4("Stock Solution"),
          selectInput(ns("stock_id"), "Saved result", choices = character(0),
                      width = "100%"),
          uiOutput(ns("stock_info")),
          hr(),

          h4("Series"),
          radioButtons(ns("series_mode"), label = NULL,
                       choices = c("Fixed dilution factor" = "factor",
                                   "Target concentrations" = "targets"),
                       selected = d$series_mode, width = "100%"),
          conditionalPanel(
            condition = mode_is("factor"),
            fluidRow(
              column(6, numericInput(ns("factor"), "Dilution factor",
                                     value = d$factor, min = 1, step = 0.5)),
              column(6, numericInput(ns("n_dilutions"), "Number of dilutions",
                                     value = d$n_dilutions, min = 1, step = 1))
            ),
            fluidRow(
              column(9, numericInput(ns("remain_vol"), "Remaining volume",
                                     value = d$remain_vol, min = 0)),
              column(3, selectInput(ns("remain_vol_unit"), "\u00a0",
                                    choices = VOLUME_UNITS, selected = d$remain_vol_unit))
            ),
            tags$small(class = "text-muted d-block mb-2",
              "Volume left of every solution after the next one is taken from it. ",
              "Concentrations are given in the units of the stock solution.")
          ),
          conditionalPanel(
            condition = mode_is("targets"),
            fluidRow(
              column(9, textInput(ns("targets"), "Target concentrations",
                                  placeholder = "e.g. 30, 10, 6, 3")),
              column(3, selectInput(ns("target_unit"), "\u00a0",
                                    choices = ALL_CONC_UNITS))
            ),
            fluidRow(
              column(9, numericInput(ns("min_vol"), "Minimum remaining volume",
                                     value = d$min_vol, min = 0)),
              column(3, selectInput(ns("min_vol_unit"), "\u00a0",
                                    choices = VOLUME_UNITS, selected = d$min_vol_unit))
            ),
            tags$small(class = "text-muted d-block mb-2",
              "Decreasing concentrations separated by commas; every solution is made ",
              "from the previous one. At least the minimum volume remains of each.")
          ),
          textInput(ns("diluent"), "Diluent", value = ""),
          checkboxInput(ns("ignore_insufficient"),
                        "Ignore insufficient stock volume (stock is an intermediate)",
                        value = d$ignore_insufficient)
        ),
        volume_precision_ui(ns, defaults = d, ask = ask_precision)
      ),
      column(8,
        wellPanel(
          h4("Result"),
          uiOutput(ns("errors_ui")),
          uiOutput(ns("warnings_ui")),
          verbatimTextOutput(ns("instruction_text")),
          uiOutput(ns("replace_note")),
          hr(),
          fluidRow(
            column(4, actionButton(ns("save_btn"), "Save to Result",
                                   class = "btn-success", width = "100%")),
            column(4, actionButton(ns("clear_btn"), "Clear",
                                   class = "btn-default", width = "100%"))
          )
        ),
        wellPanel(
          h4("Details"),
          tableOutput(ns("details_table"))
        )
      )
    )
  )
}

dilution_series_server <- function(id, memory, pipettes_db,
                                   defaults = reactive(tab_defaults(list(), "series")),
                                   ask_precision = reactive(TRUE)) {
  moduleServer(id, function(input, output, session) {

    # --- Volume precision settings (shared panel) ---
    precision <- volume_precision_server(input, output, pipettes_db,
                                         tab_title = "Dilution Series",
                                         defaults = isolate(defaults()),
                                         ask = ask_precision)

    # --- Stock recipes from memory; keep the selection when memory changes ---
    observe({
      choices <- series_stock_choices(memory())
      ids <- unlist(choices, use.names = FALSE)
      current <- isolate(input$stock_id)
      selected <- if (!is.null(current) && current %in% ids) current
                  else if (length(ids) > 0) ids[1] else character(0)
      updateSelectInput(session, "stock_id",
                        choices = if (length(choices) > 0) choices else character(0),
                        selected = selected)
    })

    stock_recipe <- reactive({
      id <- input$stock_id
      if (is.null(id) || !nzchar(id)) return(NULL)
      find_recipe(memory(), id)
    })

    stock_info <- reactive({
      r <- stock_recipe()
      if (is.null(r)) NULL else series_stock_info(r)
    })

    # New stock: diluent and target unit follow it (the user may edit them)
    observeEvent(input$stock_id, {
      s <- stock_info()
      req(s)
      updateTextInput(session, "diluent", value = s$diluent %||% "")
      same_kind <- if (identical(s$conc_type, "molar")) MOLAR_CONC_UNITS else MASS_CONC_UNITS
      updateSelectInput(session, "target_unit", choices = same_kind, selected = s$unit)
    })

    output$stock_info <- renderUI({
      if (length(series_stock_choices(memory())) == 0) {
        return(tags$div(class = "alert alert-info py-2 small",
          tr(paste("No saved results yet. Calculate a solution on another tab and use",
                   "\u201cSave to Memory\u201d; it can then be the stock of a series."))))
      }
      s <- stock_info()
      req(s)
      tags$div(class = "small",
        tags$div(tags$strong(paste0(tr("Concentration"), ": ")), paste(num_plain(s$conc_val), s$unit)),
        tags$div(tags$strong(paste0(tr("Prepared volume"), ": ")), format_volume(s$volume_L)),
        tags$div(tags$strong(paste0(tr("Diluent"), ": ")), s$diluent %||% ""),
        if (!identical(s$base_df, 1)) {
          tags$div(tags$strong(paste0(tr("DF from original stock"), ": ")), format_df(s$base_df))
        }
      )
    })

    # --- Calculation: series object, or the error that prevents it ---
    calc <- reactive({
      r <- stock_recipe()
      if (is.null(r)) return(list(series = NULL, errors = character(0)))
      mode <- input$series_mode %||% "factor"
      targets <- NULL
      if (identical(mode, "targets")) {
        parsed <- parse_value_list(input$targets, "Target concentrations")
        if (!parsed$ok) return(list(series = NULL, errors = parsed$error))
        targets <- parsed$values
      }
      tryCatch(
        list(series = in_every_language(function() calculate_dilution_series(
               r, mode,
               factor = input$factor, n_dilutions = input$n_dilutions,
               targets = targets, target_unit = input$target_unit,
               volume = if (identical(mode, "factor")) input$remain_vol else input$min_vol,
               volume_unit = if (identical(mode, "factor")) input$remain_vol_unit
                             else input$min_vol_unit,
               diluent = input$diluent,
               ignore_insufficient = isTRUE(input$ignore_insufficient),
               precision = precision())),
             errors = character(0)),
        error = function(e) list(series = NULL, errors = conditionMessage(e)))
    })

    series <- reactive({
      s <- calc()$series
      req(s)
      s
    })

    # Instruction: the stock recipe followed by the new series
    output$instruction_text <- renderText({
      r <- stock_recipe()
      req(r)
      r$series <- series()
      recipe_text(r, isTRUE(precision()$show_pipettes))
    })

    output$errors_ui <- renderUI({
      messages_alert(calc()$errors, tr("Cannot calculate:"), "alert-danger")
    })

    output$warnings_ui <- renderUI({
      messages_alert(localized(series())$warnings, tr("Warnings:"), "alert-warning")
    })

    output$replace_note <- renderUI({
      r <- stock_recipe()
      req(r, !is.null(r$series))
      tags$small(class = "text-muted",
        tr("This result already has a dilution series; saving replaces it."))
    })

    output$details_table <- renderTable({
      dilution_series_table(series())
    }, striped = TRUE, hover = TRUE, width = "100%")

    observeEvent(input$save_btn, {
      s <- calc()$series
      if (is.null(s)) {
        showNotification(tr("Nothing to save: the series cannot be calculated."),
                         type = "error", duration = 4)
        return()
      }
      mem <- tryCatch(attach_series(memory(), s$stock_id, s), error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 5)
        NULL
      })
      req(mem)
      memory(mem)
      showNotification(tr("Dilution series saved to the result."), type = "message", duration = 2)
    })

    # Restore the series inputs; the selected stock recipe is kept and its
    # diluent restored
    observeEvent(input$clear_btn, {
      for (id in c("series_mode", "factor", "n_dilutions", "remain_vol", "remain_vol_unit",
                   "targets", "min_vol", "min_vol_unit", "ignore_insufficient")) {
        shinyjs::reset(id)
      }
      apply_tab_defaults(session, "series", defaults())
      s <- stock_info()
      if (!is.null(s)) {
        updateTextInput(session, "diluent", value = s$diluent %||% "")
        updateSelectInput(session, "target_unit", selected = s$unit)
      }
    })
  })
}
