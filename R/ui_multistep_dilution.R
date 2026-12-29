# ==============================================================================
# ui_multistep_dilution.R
# UI and server logic for Multi-Step Dilution Planner tab.
# Supports "Use available stock" (substance + variant from stocks DB).
# ==============================================================================

multistep_dilution_ui <- function(id, defaults = tab_defaults(list(), "multi"),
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

          conditionalPanel(
            condition = use_stock_off,
            textInput(ns("solution_name"), "Solution name (optional)",
                      placeholder = "e.g. Serial dilution of Ab")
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
          hr(),
          h5("Planner Settings"),
          selectInput(ns("n_steps"), "Number of steps",
                      choices = STEP_COUNT_CHOICES, selected = d$n_steps),
          tags$small(class = "text-muted d-block mb-2",
            "Automatic: as few steps as the maximum DF and the minimum ",
            "pipetting volume allow. A chosen number is always kept."),
          numericInput(ns("max_df"), "Max DF per step",
                       value = d$max_df, min = 2, max = 10000, step = 10),
          numericInput(ns("min_pipette"), "Min pipetting volume (\u00b5l)",
                       value = d$min_pipette, min = 0.1, max = 10, step = 0.1),
          numericInput(ns("intermediate_vol"), "Preferred intermediate volume (\u00b5l)",
                       value = d$intermediate_vol, min = 50, max = 50000, step = 50)
        ),
        volume_precision_ui(ns, defaults = d, ask = ask_precision)
      ),
      column(8,
        wellPanel(
          h4("Dilution Plan"),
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
          h4("Step Details"),
          tableOutput(ns("steps_table"))
        )
      )
    )
  )
}

multistep_dilution_server <- function(id, memory, stocks_db, pipettes_db,
                                      defaults = reactive(tab_defaults(list(), "multi")),
                                      ask_precision = reactive(TRUE)) {
  moduleServer(id, function(input, output, session) {

    # --- Volume precision settings (shared panel) ---
    precision <- volume_precision_server(input, output, pipettes_db,
                                       tab_title = "Multi-Step Planner",
                                       defaults = isolate(defaults()),
                                       ask = ask_precision)

    # In pipette mode the minimum pipetting volume is taken from the
    # smallest enabled pipette and the field is locked
    observe({
      p <- precision()
      current <- input$min_pipette   # also re-syncs after Clear resets the field
      if (is_pipette_mode(p) && nrow(p$pipettes) > 0) {
        smallest <- min(p$pipettes$min_volume)
        if (!isTRUE(all.equal(current, smallest))) {
          updateNumericInput(session, "min_pipette", value = smallest)
        }
        shinyjs::disable("min_pipette")
      } else {
        shinyjs::enable("min_pipette")
      }
    })

    # --- Populate substance dropdown ---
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

    selected_stock <- reactive({
      if (!isTRUE(input$use_stock)) return(NULL)
      if (is.null(input$stock_substance) || !nzchar(input$stock_substance)) return(NULL)
      if (is.null(input$stock_variant) || !nzchar(input$stock_variant)) return(NULL)
      get_stock_by_variant(stocks_db(), input$stock_substance, input$stock_variant)
    })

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

    # Name and details of the stock, separate in the header of the plan
    header_stock <- reactive({
      s <- selected_stock()
      if (isTRUE(input$use_stock) && !is.null(s)) {
        list(name = input$stock_substance, note = stock_variant_label(s$date, s$comments))
      } else {
        list(name = effective_solution_name(), note = "")
      }
    })

    # --- Series: every target x volume combination ---
    series <- reactive({
      series_grid(input$target_val, input$target_unit,
                  input$final_vol, input$final_vol_unit)
    })

    # --- Input validation (errors are shown to the user) ---
    validation <- reactive({
      val <- validate_series(series(), function(target, volume) {
        validate_single_dilution(
          stock_input()$val, stock_input()$unit,
          target, input$target_unit,
          volume, input$final_vol_unit
        )
      })
      errors <- val$errors
      if (is.null(input$max_df) || is.na(input$max_df) || input$max_df <= 1) {
        errors <- c(errors, tr("Max DF per step must be greater than 1."))
      }
      for (check in list(
        validate_positive(input$min_pipette, "Min pipetting volume"),
        validate_positive(input$intermediate_vol, "Preferred intermediate volume")
      )) {
        if (!check$ok) errors <- c(errors, check$msg)
      }
      list(ok = length(errors) == 0, errors = errors)
    })

    # Pipette mode: smallest enabled pipette's minimum; otherwise the field
    effective_min_pipette <- reactive({
      p <- precision()
      if (is_pipette_mode(p) && nrow(p$pipettes) > 0) min(p$pipettes$min_volume)
      else input$min_pipette
    })

    results <- reactive({
      val <- validation()
      req(val$ok)

      if (isTRUE(input$use_stock)) {
        req(selected_stock())
      }

      g <- series()$grid
      lapply(seq_len(nrow(g)), function(i) {
        in_every_language(function() plan_multistep_dilution(
          stock_val      = stock_input()$val,
          stock_unit     = stock_input()$unit,
          target_val     = g$target[i],
          target_unit    = input$target_unit,
          final_vol      = g$volume[i],
          final_vol_unit = input$final_vol_unit,
          diluent        = input$diluent,
          solution_name  = effective_solution_name(),
          stock_name     = header_stock()$name,
          stock_note     = header_stock()$note,
          n_steps        = parse_step_count(input$n_steps),
          max_df_per_step             = input$max_df,
          min_pipette_vol_ul          = effective_min_pipette(),
          preferred_intermediate_vol_ul = input$intermediate_vol,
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

    output$steps_table <- renderTable({
      req(results())
      show_pip <- isTRUE(precision()$show_pipettes)
      mark_series_total("steps_table", results())
      if (is_series(results())) return(series_details_table(results(), show_pip))
      steps <- localized(results()[[1]])$steps
      conc_type <- results()[[1]]$normalized_parameters$conc_type
      vol_txt <- function(text, pipette) {
        if (show_pip) volume_with_pipette(list(text = text, pipette = pipette)) else text
      }

      tr_columns(do.call(rbind, lapply(steps, function(s) {
        data.frame(
          Step = s$step,
          Source = s$source_label,
          `Take` = vol_txt(s$stock_volume_fmt, s$stock_pipette),
          `Add Diluent` = vol_txt(s$diluent_volume_fmt, s$diluent_pipette),
          `Step DF` = format_df(s$dilution_factor),
          `Result Conc` = format_concentration(s$result_conc_internal, conc_type),
          stringsAsFactors = FALSE,
          check.names = FALSE
        )
      })))
    }, striped = TRUE, hover = TRUE, width = "100%")

    observeEvent(input$save_btn, {
      req(results())
      save_series_to_memory(memory, results())
    })

    # Reset recipe inputs to the defaults from Settings, preserving the
    # chosen precision.
    observeEvent(input$clear_btn, {
      shinyjs::reset("inputs_panel")
      apply_tab_defaults(session, "multi", defaults())
    })
  })
}
