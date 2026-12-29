# ==============================================================================
# ui_dry_substance.R
# UI and server logic for Dry Substance Preparation tab
# MW lookup: Common / Custom substances databases (see R/mw_database.R)
# ==============================================================================

dry_substance_ui <- function(id, defaults = tab_defaults(list(), "dry")) {
  ns <- NS(id)
  d <- defaults

  tagList(
    fluidRow(
      column(4,
        wellPanel(
          h4("Substance"),
          # MW source choices will be updated dynamically from sheet names
          # slightly wider gap between the inline MW source options
          inline_radio_gap(ns("mw_source"), "1rem"),
          radioButtons(ns("mw_source"), "MW source:",
            choices = c("Common substances" = "Common substances",
                        "Custom substances" = "Custom substances",
                        "Manual entry" = "manual"),
            selected = "Common substances", inline = TRUE
          ),
          conditionalPanel(
            condition = paste0("input['", ns("mw_source"), "'] != 'manual'"),
            selectizeInput(ns("substance_db"), "Select substance",
              choices = NULL, options = list(placeholder = "Type to search..."))
          ),
          conditionalPanel(
            condition = paste0("input['", ns("mw_source"), "'] == 'manual'"),
            textInput(ns("substance_manual"), "Substance name", placeholder = "e.g. NaCl"),
            numericInput(ns("mw_manual"), "Molecular weight (Da)", value = NA, min = 0, step = 0.01),
            numericInput(ns("purity_manual"), "Purity, % (optional; empty = 100%)",
                         value = NA, min = 0, max = 100, step = 0.1)
          ),
          uiOutput(ns("mw_display"))
        ),
        wellPanel(id = ns("target_panel"),
          h4("Target Solution"),
          fluidRow(
            column(9, series_text_input(ns("target_val"), "Target concentration", d$target_val)),
            column(3, selectInput(ns("target_unit"), " ", choices = ALL_CONC_UNITS, selected = d$target_unit))
          ),
          fluidRow(
            column(9, series_text_input(ns("final_vol"), "Final volume", d$final_vol)),
            column(3, selectInput(ns("final_vol_unit"), " ", choices = VOLUME_UNITS, selected = d$final_vol_unit))
          ),
          tags$small(class = "text-muted d-block mb-2", SERIES_HINT),
          textInput(ns("solvent"), "Solvent", value = d$solvent)
        )
      ),
      column(8,
        wellPanel(
          h4("Preparation Instruction"),
          uiOutput(ns("errors_ui")),
          uiOutput(ns("warnings_ui")),
          htmlOutput(ns("instruction_text"), container = tags$pre,
                     style = "white-space: pre-wrap;"),
          hr(),
          fluidRow(
            column(4, actionButton(ns("save_btn"), "Save to Memory", class = "btn-success", width = "100%")),
            column(4, actionButton(ns("clear_btn"), "Clear", class = "btn-default", width = "100%"))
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

dry_substance_server <- function(id, memory, mw_db,
                                 defaults = reactive(tab_defaults(list(), "dry"))) {
  moduleServer(id, function(input, output, session) {

    # Update radio button labels from actual sheet names
    observe({
      db <- mw_db()
      sheet_names <- db$sheet_names
      choices <- setNames(sheet_names, sheet_names)
      choices <- tr_choices(c(choices, "Manual entry" = "manual"))
      # Keep the user's current source when the DB is edited in another tab
      current <- isolate(input$mw_source)
      selected <- if (!is.null(current) && current %in% choices) current else sheet_names[1]
      updateRadioButtons(session, "mw_source", choices = choices, selected = selected, inline = TRUE)
    })

    # Update substance dropdown based on selected sheet
    observe({
      db <- mw_db()
      src <- input$mw_source
      if (is.null(src) || src == "manual") return()
      # Custom substances are listed as "substance supplier purity%"
      choices <- get_substance_labels_from_sheet(db, src)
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

    current_mw <- reactive({
      src <- input$mw_source
      empty <- list(substance = "", label = "", mw = NA, source = "",
                    supplier = "", purity = NA_real_, cat = "")
      if (is.null(src)) return(empty)

      if (src == "manual") {
        name <- trimws(input$substance_manual %||% "")
        purity <- input$purity_manual
        if (is.null(purity)) purity <- NA_real_
        list(substance = name,
             label = if (nzchar(name)) substance_label(name, "", purity) else "",
             mw = input$mw_manual, source = "manual",
             supplier = "", purity = purity, cat = "")
      } else {
        req(input$substance_db)
        req(nzchar(input$substance_db))
        entry <- lookup_substance_entry(mw_db(), src, input$substance_db)
        req(entry)
        list(substance = entry$substance, label = entry$label, mw = entry$MW,
             source = src, supplier = entry$supplier, purity = entry$purity,
             cat = entry$cat, location = entry$location)
      }
    })

    output$mw_display <- renderUI({
      info <- current_mw()
      if (is.null(info$mw) || is.na(info$mw)) {
        return(tags$div(class = "alert alert-info", tr("Select a substance or enter MW manually.")))
      }
      purity_err <- validate_purity(info$purity)
      if (!is.null(purity_err)) {
        return(tags$div(class = "alert alert-danger", purity_err))
      }
      extras <- c(
        if (!is.na(info$purity)) paste(tr("Purity"), "=", format_purity(info$purity)),
        if (nzchar(info$cat)) paste0("Cat# ", info$cat),
        if (nzchar(info$location %||% "")) paste0(tr("Location"), ": ", info$location)
      )
      tags$div(class = "alert alert-success",
        tags$strong(if (nzchar(info$label)) info$label else info$substance),
        ": ", tr("MW"), " = ", format(info$mw, big.mark = ","), " Da",
        if (length(extras) > 0) tagList(tags$br(), paste(extras, collapse = "; "))
      )
    })

    # --- Series: every target x volume combination ---
    series <- reactive({
      series_grid(input$target_val, input$target_unit,
                  input$final_vol, input$final_vol_unit)
    })

    output$errors_ui <- renderUI({
      sr <- series()
      if (isTRUE(sr$ok)) return(NULL)
      messages_alert(sr$errors, tr("Cannot calculate:"), "alert-danger")
    })

    results <- reactive({
      info <- current_mw()
      req(info$mw)
      req(!is.na(info$mw), info$mw > 0)
      req(is.null(validate_purity(info$purity)))
      sr <- series()
      req(sr$ok)

      g <- sr$grid
      lapply(seq_len(nrow(g)), function(i) {
        in_every_language(function() calculate_dry_substance(
          substance = info$substance,
          mw = info$mw,
          target_val = g$target[i],
          target_unit = input$target_unit,
          final_vol = g$volume[i],
          final_vol_unit = input$final_vol_unit,
          solvent = input$solvent,
          purity = info$purity,
          supplier = info$supplier,
          cat = info$cat,
          location = info$location,
          label = info$label
        ))
      })
    })

    output$instruction_text <- renderUI({
      req(results())
      series_instruction_html(results())
    })

    output$warnings_ui <- renderUI({
      req(results())
      messages_alert(series_warnings(results(), series()$grid$label),
                     tr("Warnings:"), "alert-warning")
    })

    output$details_table <- renderTable({
      req(results())
      mark_series_total("details_table", results())
      if (is_series(results())) return(series_details_table(results()))
      res <- results()[[1]]
      ip <- res$input_parameters
      tm <- res$technical_metadata
      dash <- function(x) if (is.null(x) || is.na(x) || !nzchar(x)) "\u2014" else x
      # Only Custom substances record where the jar is kept
      custom <- identical(input$mw_source, "Custom substances")
      tr_columns(data.frame(
        Parameter = tr(c("Substance", "Supplier", "Purity", "Cat#",
                         if (custom) "Location", "MW (Da)",
                         "Required Mass", "Mass at 100% purity",
                         "Target Concentration", "Final Volume", "Solvent")),
        Value = c(
          ip$substance,
          dash(ip$supplier),
          if (is.na(ip$purity)) tr("100% (assumed)") else format_purity(ip$purity),
          dash(ip$cat),
          if (custom) dash(ip$location),
          format(tm$mw, big.mark = ","),
          format_mass(tm$mass_g),
          format_mass(tm$mass_pure_g),
          paste0(num_plain(ip$target_concentration), " ", ip$target_unit),
          format_volume(res$normalized_parameters$final_vol_L),
          ip$solvent
        ),
        stringsAsFactors = FALSE
      ))
    }, striped = TRUE, hover = TRUE, width = "100%")

    observeEvent(input$save_btn, {
      req(results())
      save_series_to_memory(memory, results())
    })

    # Restore target/volume/solvent and manual inputs to their defaults;
    # the selected MW source and substance are kept
    observeEvent(input$clear_btn, {
      for (id in c("target_panel", "substance_manual", "mw_manual", "purity_manual")) {
        shinyjs::reset(id)
      }
      apply_tab_defaults(session, "dry", defaults())
    })
  })
}
