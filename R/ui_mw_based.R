# ==============================================================================
# ui_mw_based.R
# UI and server logic for MW-Based Preparation tab.
# MW lookup: Common / Custom proteins databases (see R/mw_database.R).
# Supports "Use available stock": variant dropdown filtered by the
# currently-selected substance; autofills and locks Stock concentration.
# ==============================================================================

mw_based_ui <- function(id, defaults = tab_defaults(list(), "mw"),
    ask_precision = TRUE) {
  ns <- NS(id)
  d <- defaults

  use_stock_on <- paste0("input['", ns("use_stock"), "']")

  tagList(
    fluidRow(
      column(4,
        wellPanel(
          h4("Substance & Molecular Weight"),
          # slightly wider gap between the inline MW source options
          inline_radio_gap(ns("mw_source"), "1rem"),
          radioButtons(ns("mw_source"), "MW source:",
            choices = c("Common proteins" = "Common proteins",
                        "Custom proteins" = "Custom proteins",
                        "Manual entry"    = "manual"),
            selected = "Common proteins", inline = TRUE
          ),
          conditionalPanel(
            condition = paste0("input['", ns("mw_source"), "'] != 'manual'"),

            selectizeInput(ns("substance_db"), "Select substance",
              choices = NULL,
              options = list(placeholder = "Type to search..."))
          ),
          conditionalPanel(
            condition = paste0("input['", ns("mw_source"), "'] == 'manual'"),

            textInput(ns("substance_manual"), "Substance name",
                      placeholder = "e.g. My protein"),
            numericInput(ns("mw_manual"), "Molecular weight (Da)",
                         value = NA, min = 0, step = 0.01)
          ),
          uiOutput(ns("mw_display")),

          hr(),
          checkboxInput(ns("use_stock"), "Use available stock", value = FALSE),
          conditionalPanel(
            condition = use_stock_on,
            selectInput(ns("stock_variant"), "Stock variant",
                        choices = character(0)),
            uiOutput(ns("stock_match_msg"))
          )
        ),
          wellPanel(id = ns("conc_panel"),
          h4("Concentration & Volume"),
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
          textInput(ns("diluent"), "Diluent", value = d$diluent)
        ),
        volume_precision_ui(ns, defaults = d, ask = ask_precision)
      ),
      column(8,
        wellPanel(
          h4("Result"),
          uiOutput(ns("errors_ui")),
          uiOutput(ns("negative_diluent_ui")),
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

mw_based_server <- function(id, memory, mw_db, stocks_db, pipettes_db,
                            defaults = reactive(tab_defaults(list(), "mw")),
                            ask_precision = reactive(TRUE)) {
  moduleServer(id, function(input, output, session) {

    # --- Volume precision settings (shared panel) ---
    precision <- volume_precision_server(input, output, pipettes_db,
                                       tab_title = "MW-Based Preparation",
                                       defaults = isolate(defaults()),
                                       ask = ask_precision)

    # Update MW source radio buttons from real sheet names
    observe({
      db <- mw_db()
      sheet_names <- db$sheet_names
      choices <- setNames(sheet_names, sheet_names)
      choices <- tr_choices(c(choices, "Manual entry" = "manual"))
      # Keep the user's current source when the DB is edited in another tab
      current <- isolate(input$mw_source)
      selected <- if (!is.null(current) && current %in% choices) current else sheet_names[1]
      updateRadioButtons(session, "mw_source",
                         choices = choices, selected = selected, inline = TRUE)
    })

    # Update substance dropdown when DB or selected sheet changes
    observe({
      db <- mw_db()
      src <- input$mw_source
      if (is.null(src) || src == "manual") return()
      choices <- get_substance_names_from_sheet(db, src)
      # Keep the current substance if it is still listed (e.g. after a DB edit)
      current <- isolate(input$substance_db)
      selected <- if (!is.null(current) && current %in% choices) {
        current
      } else if (length(choices) > 0) {
        choices[1]
      } else {
        NULL
      }
      updateSelectizeInput(session, "substance_db", choices = choices, selected = selected)
    })

    # Substance/MW info from the MW database (or manual entry)
    current_mw <- reactive({
      src <- input$mw_source
      if (is.null(src)) return(list(substance = "", mw = NA, source = ""))

      if (src == "manual") {
        list(substance = input$substance_manual %||% "",
             mw = input$mw_manual,
             source = "manual")
      } else {
        req(input$substance_db)
        req(nzchar(input$substance_db))
        db <- mw_db()
        mw <- lookup_mw(input$substance_db, db, sheet = src)
        list(substance = input$substance_db, mw = mw, source = src)
      }
    })

    output$mw_display <- renderUI({
      info <- current_mw()
      if (is.null(info$mw) || is.na(info$mw)) {
        tags$div(class = "alert alert-info", tr("Select a substance or enter MW manually."))
      } else {
        tags$div(class = "alert alert-success",
          tags$strong(info$substance), ": ", tr("MW"), " = ", format(info$mw, big.mark = ","), " Da"
        )
      }
    })

    # --- Stock variant dropdown filtered by current substance ---
    observe({
      if (!isTRUE(input$use_stock)) return()
      info <- current_mw()
      if (is.null(info$substance) || !nzchar(info$substance)) {
        updateSelectInput(session, "stock_variant",
                          choices = character(0), selected = character(0))
        return()
      }
      v <- get_stock_variants(stocks_db(), info$substance)
      sel <- if (length(v$labels) > 0) v$labels[1] else character(0)
      updateSelectInput(session, "stock_variant",
                        choices = v$labels, selected = sel)
    })

    output$stock_match_msg <- renderUI({
      if (!isTRUE(input$use_stock)) return(NULL)
      info <- current_mw()
      if (is.null(info$substance) || !nzchar(info$substance)) {
        return(tags$div(class = "alert alert-info text-muted small",
          tr("Select a substance first.")))
      }
      v <- get_stock_variants(stocks_db(), info$substance)
      if (length(v$labels) == 0) {
        return(tags$div(class = "alert alert-warning small",
          tr("No stocks found for '{name}'. Add one in the Databases tab.",
             name = info$substance)))
      }
      s <- selected_stock()
      if (!is.null(s) && get_conc_type(s$units) == "unknown") {
        return(tags$div(class = "alert alert-danger small",
          tr(paste("Stock concentration unit '{unit}' is not recognised.",
                   "Correct the stock in the Databases tab."), unit = s$units)))
      }
      NULL
    })

    selected_stock <- reactive({
      if (!isTRUE(input$use_stock)) return(NULL)
      info <- current_mw()
      if (is.null(info$substance) || !nzchar(info$substance)) return(NULL)
      if (is.null(input$stock_variant) || !nzchar(input$stock_variant)) return(NULL)
      get_stock_by_variant(stocks_db(), info$substance, input$stock_variant)
    })

    # --- Lock / unlock stock fields, push values from selected stock ---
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

    # --- Effective substance label (with stock suffix when applicable) ---
    effective_substance_label <- reactive({
      info <- current_mw()
      base <- info$substance %||% ""
      if (isTRUE(input$use_stock)) {
        s <- selected_stock()
        if (!is.null(s)) return(augment_name_with_stock(base, s))
      }
      base
    })

    # --- Series: every target x volume combination ---
    series <- reactive({
      series_grid(input$target_val, input$target_unit,
                  input$final_vol, input$final_vol_unit)
    })

    # Errors in the target / volume fields (stock problems are reported in
    # stock_match_msg, a missing MW in mw_display)
    output$errors_ui <- renderUI({
      sr <- series()
      if (isTRUE(sr$ok)) return(NULL)
      messages_alert(sr$errors, tr("Cannot calculate:"), "alert-danger")
    })

    results <- reactive({
      info <- current_mw()
      req(info$mw)
      req(!is.na(info$mw), info$mw > 0)
      if (isTRUE(input$use_stock)) {
        # Only proceed when a stock is actually resolved
        req(selected_stock())
      }
      stock <- stock_input()
      req(get_conc_type(stock$unit) != "unknown")   # reported in stock_match_msg
      req(stock$val, stock$val > 0)
      sr <- series()
      req(sr$ok)
      prec <- precision()

      g <- sr$grid
      lapply(seq_len(nrow(g)), function(i) {
        in_every_language(function() calculate_mw_based_preparation(
          substance         = effective_substance_label(),
          mw                = info$mw,
          mw_source         = info$source,
          stock_val         = stock$val,
          stock_unit        = stock$unit,
          target_val        = g$target[i],
          target_unit       = input$target_unit,
          final_vol         = g$volume[i],
          final_vol_unit    = input$final_vol_unit,
          diluent           = input$diluent,
          precision         = prec
        ))
      })
    })

    # Combinations whose diluent volume is negative (stock below target)
    negative_labels <- reactive({
      neg <- vapply(results(), function(r)
        isTRUE(r$steps[[1]]$diluent_volume_L < 0), logical(1))
      series()$grid$label[neg]
    })

    output$instruction_text <- renderText({
      req(results())
      series_instruction_text(results(), precision()$show_pipettes)
    })

    # Prominent visual alert if diluent volume is negative
    output$negative_diluent_ui <- renderUI({
        req(results())
        neg <- negative_labels()
        if (length(neg) == 0) return(NULL)
        what <- if (is_series(results())) {
          paste0(" ", tr("for"), " ", paste(neg, collapse = "; "))
        } else {
          paste0(" (", format_volume(results()[[1]]$steps[[1]]$diluent_volume_L), ")")
        }
        tags$div(class = "alert alert-danger",
                 tags$strong(tr("Impossible dilution:")),
                 paste0(tr("diluent volume is negative"), what, "."),
                 tr("Stock concentration is lower than target \u2014 a more concentrated stock is required.")
        )
    })

    output$warnings_ui <- renderUI({
      req(results())
      # Skip the negative-diluent warning here (already shown in red alert above)
      w <- lapply(results(), function(r) {
        w <- localized(r)$warnings
        w[!startsWith(w, tr(NEGATIVE_DILUENT_WARNING))]
      })
      messages_alert(group_series_messages(w, series()$grid$label),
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
        Parameter = tr(c("Substance", "MW (Da)", "MW Source",
                         "Dilution Factor", "Stock Volume", "Diluent Volume")),
        Value = c(
          res$input_parameters$substance,
          format(res$technical_metadata$mw, big.mark = ","),
          tr(res$technical_metadata$mw_source),
          format_df(s$dilution_factor),
          vol_txt(s$stock_volume_fmt, s$stock_pipette),
          vol_txt(s$diluent_volume_fmt, s$diluent_pipette)
        ),
        stringsAsFactors = FALSE
      ))
    }, striped = TRUE, hover = TRUE, width = "100%")

    observeEvent(input$save_btn, {
      req(results())
      if (length(negative_labels()) > 0) {
        showNotification(tr("Impossible dilution \u2014 result not saved."),
                         type = "error", duration = 4)
        return()
      }
      save_series_to_memory(memory, results())
    })

    # Restore concentrations, volumes and stock/manual inputs to their
    # defaults; the selected MW source, substance and the volume precision
    # chosen for this tab are kept
    observeEvent(input$clear_btn, {
      for (id in c("conc_panel", "use_stock",
                   "substance_manual", "mw_manual")) {
        shinyjs::reset(id)
      }
      apply_tab_defaults(session, "mw", defaults())
    })
  })
}
