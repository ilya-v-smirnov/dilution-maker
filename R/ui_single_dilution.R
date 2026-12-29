# ==============================================================================
# ui_single_dilution.R
# UI and server logic for Single Dilution tab.
# Supports "Use available stock": pulls a substance + variant from the
# stocks DB, autofills and locks Stock concentration & unit.
# ==============================================================================

single_dilution_ui <- function(id, defaults = tab_defaults(list(), "single"),
    ask_precision = TRUE) {
  ns <- NS(id)
  d <- defaults

  use_stock_off <- paste0("!input['", ns("use_stock"), "']")
  use_stock_on  <- paste0("input['", ns("use_stock"), "']")

  tagList(
    fluidRow(
      column(4,
        wellPanel(id = ns("inputs_panel"),
          h4("Input Parameters"),

          # Solution name (default) OR substance + variant selector (when checked)
          conditionalPanel(
            condition = use_stock_off,
            textInput(ns("solution_name"), "Solution name (optional)",
                      placeholder = "e.g. Anti-CD3 antibody")
          ),
          conditionalPanel(
            condition = use_stock_on,
            selectInput(ns("stock_substance"), "Substance (from stocks)",
                        choices = character(0)),
            selectInput(ns("stock_variant"), "Stock variant",
                        choices = character(0))
          ),

          checkboxInput(ns("use_stock"), "Use available stock", value = FALSE),
          hr(),

          fluidRow(
            column(9, numericInput(ns("stock_val"), "Stock concentration",
                                   value = d$stock_val, min = 0, step = 0.1)),
            column(3, selectInput(ns("stock_unit"), "\u00a0",
                                  choices = ALL_CONC_UNITS, selected = d$stock_unit))
          ),
          fluidRow(
            column(9, series_text_input(ns("target_val"), "Target concentration", d$target_val)),
            column(3, selectInput(ns("target_unit"), "\u00a0",
                                  choices = ALL_CONC_UNITS, selected = d$target_unit))
          ),
          fluidRow(
            column(9, series_text_input(ns("final_vol"), "Final volume", d$final_vol)),
            column(3, selectInput(ns("final_vol_unit"), "\u00a0",
                                  choices = VOLUME_UNITS, selected = d$final_vol_unit))
          ),
          tags$small(class = "text-muted d-block mb-2", SERIES_HINT),
          textInput(ns("diluent"), "Diluent", value = d$diluent),
          checkboxInput(ns("use_approx"),
                        paste0("Use approximation when DF > ", APPROX_DF_THRESHOLD),
                        value = d$use_approx)
        ),
        volume_precision_ui(ns, defaults = d, ask = ask_precision)
      ),
      column(8,
        wellPanel(
          h4("Result"),
          uiOutput(ns("errors_ui")),
          uiOutput(ns("warnings_ui")),
          verbatimTextOutput(ns("instruction_text")),
          hr(),
          fluidRow(
            column(4, actionButton(ns("save_btn"), "Save to Memory",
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

single_dilution_server <- function(id, memory, stocks_db, pipettes_db,
                                   defaults = reactive(tab_defaults(list(), "single")),
                                   ask_precision = reactive(TRUE)) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # --- Volume precision settings (shared panel) ---
    precision <- volume_precision_server(input, output, pipettes_db,
                                       tab_title = "Single Dilution",
                                       defaults = isolate(defaults()),
                                       ask = ask_precision)

    # --- Populate substance dropdown when stocks change or checkbox toggles ---
    observe({
      if (!isTRUE(input$use_stock)) return()
      subs <- get_unique_stock_substances(stocks_db())
      sel  <- if (length(subs) > 0) {
        if (!is.null(input$stock_substance) && input$stock_substance %in% subs) {
          input$stock_substance
        } else {
          subs[1]
        }
      } else character(0)
      updateSelectInput(session, "stock_substance", choices = subs, selected = sel)
    })

    # --- Populate variant dropdown ---
    observe({
      if (!isTRUE(input$use_stock)) return()
      req(input$stock_substance)
      if (!nzchar(input$stock_substance)) return()
      v <- get_stock_variants(stocks_db(), input$stock_substance)
      sel <- if (length(v$labels) > 0) v$labels[1] else character(0)
      updateSelectInput(session, "stock_variant",
                        choices = v$labels, selected = sel)
    })

    # --- Resolve currently-selected stock row (or NULL) ---
    selected_stock <- reactive({
      if (!isTRUE(input$use_stock)) return(NULL)
      if (is.null(input$stock_substance) || !nzchar(input$stock_substance)) return(NULL)
      if (is.null(input$stock_variant) || !nzchar(input$stock_variant)) return(NULL)
      get_stock_by_variant(stocks_db(), input$stock_substance, input$stock_variant)
    })

    # --- Push stock values into the locked fields, toggle disabled state ---
    observeEvent(list(input$use_stock, selected_stock()), {
      if (isTRUE(input$use_stock)) {
        s <- selected_stock()
        if (!is.null(s)) {
          updateNumericInput(session, "stock_val", value = s$conc)
          updateSelectInput(session, "stock_unit", selected = s$units)
        }
        shinyjs::disable("stock_val")
        shinyjs::disable("stock_unit")
      } else {
        shinyjs::enable("stock_val")
        shinyjs::enable("stock_unit")
      }
    }, ignoreInit = FALSE)

    # --- Stock concentration actually used in the calculation ---
    # With "Use available stock" the values come straight from the database
    # row, not from the (locked) input fields: those are filled through a
    # browser round trip and may briefly lag behind, and a unit the dropdown
    # does not offer could not be shown in them at all.
    stock_input <- reactive({
      s <- selected_stock()
      if (isTRUE(input$use_stock) && !is.null(s)) {
        list(val = s$conc, unit = s$units)
      } else {
        list(val = input$stock_val, unit = input$stock_unit)
      }
    })

    # --- Effective solution name passed into calculation ---
    effective_solution_name <- reactive({
      if (isTRUE(input$use_stock)) {
        s <- selected_stock()
        base <- input$stock_substance %||% ""
        if (is.null(s)) return(base)
        augment_name_with_stock(base, s)
      } else {
        input$solution_name %||% ""
      }
    })

    # --- Series: every target x volume combination ---
    series <- reactive({
      series_grid(input$target_val, input$target_unit,
                  input$final_vol, input$final_vol_unit)
    })

    # --- Input validation (errors are shown to the user) ---
    validation <- reactive({
      validate_series(series(), function(target, volume) {
        validate_single_dilution(
          stock_input()$val, stock_input()$unit,
          target, input$target_unit,
          volume, input$final_vol_unit
        )
      })
    })

    # --- Reactive calculation: one result per combination ---
    results <- reactive({
      val <- validation()
      req(val$ok)

      # When using a stock, we need at least one valid variant selected
      if (isTRUE(input$use_stock)) {
        req(selected_stock())
      }

      g <- series()$grid
      lapply(seq_len(nrow(g)), function(i) {
        in_every_language(function() calculate_single_dilution(
          stock_val      = stock_input()$val,
          stock_unit     = stock_input()$unit,
          target_val     = g$target[i],
          target_unit    = input$target_unit,
          final_vol      = g$volume[i],
          final_vol_unit = input$final_vol_unit,
          diluent        = input$diluent,
          solution_name  = effective_solution_name(),
          use_approximation = input$use_approx,
          precision      = precision()
        ))
      })
    })

    output$instruction_text <- renderText({
      req(results())
      series_instruction_text(results(), precision()$show_pipettes)
    })

    # Show why nothing is calculated (e.g. stock below target, incompatible units)
    output$errors_ui <- renderUI({
      val <- validation()
      if (isTRUE(val$ok)) return(NULL)
      messages_alert(val$errors, tr("Cannot calculate:"), "alert-danger")
    })

    output$warnings_ui <- renderUI({
      req(results())
      messages_alert(series_warnings(results(), series()$grid$label),
                     tr("Warnings:"), "alert-warning")
    })

    output$details_table <- renderTable({
      req(results())
      show_pip <- isTRUE(precision()$show_pipettes)
      mark_series_total("details_table", results())
      if (is_series(results())) return(series_details_table(results(), show_pip))
      res <- results()[[1]]
      s <- res$steps[[1]]
      vol_txt <- function(text, pipette) {
        if (show_pip) volume_with_pipette(list(text = text, pipette = pipette)) else text
      }
      tr_columns(data.frame(
        Parameter = tr(c("Dilution Factor", "Stock Volume", "Diluent Volume",
                         "Final Volume", "Approximation")),
        Value = c(
          format_df(s$dilution_factor),
          vol_txt(s$stock_volume_fmt, s$stock_pipette),
          vol_txt(s$diluent_volume_fmt, s$diluent_pipette),
          format_volume(res$normalized_parameters$final_vol_L),
          if (res$technical_metadata$approximation_used) tr("Yes") else tr("No")
        ),
        stringsAsFactors = FALSE
      ))
    }, striped = TRUE, hover = TRUE, width = "100%")

    observeEvent(input$save_btn, {
      req(results())
      save_series_to_memory(memory, results())
    })

    # Reset recipe inputs to the defaults from Settings, preserving the
    # chosen precision.
    observeEvent(input$clear_btn, {
      shinyjs::reset("inputs_panel")
      apply_tab_defaults(session, "single", defaults())
    })
  })
}
