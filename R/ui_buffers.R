# ==============================================================================
# ui_buffers.R
# Buffers & Solutions tab: prepares a ready recipe for the bench. The user
# chooses the recipe, volume, factor and pH (within what the recipe allows)
# and the reagent for every component; the app calculates masses and volumes
# (R/buffer_preparation.R). Recipes are written in the Databases tab
# (R/ui_recipe_editor.R).
# ==============================================================================

buffers_ui <- function(id) {
  ns <- NS(id)
  fluidRow(
    column(4,
      wellPanel(
        h4("Recipe"),
        selectInput(ns("group"), "Group", choices = character(0), width = "100%"),
        selectInput(ns("recipe"), "Recipe", choices = character(0), width = "100%"),
        uiOutput(ns("recipe_info"))
      ),
      wellPanel(
        h4("Solution"),
        fluidRow(
          column(8, numericInput(ns("volume"), "Final volume", value = 1, min = 0)),
          column(4, selectInput(ns("volume_units"), "\u00a0", choices = VOLUME_UNITS,
                                selected = "L"))
        ),
        uiOutput(ns("choices_ui"))
      ),
      wellPanel(
        h4("Reagents"),
        radioButtons(ns("mode"), label = NULL,
                     choices = c("My reagents (powders and liquid stocks)" = "reagents",
                                 "General recipe (pure substances)" = "general")),
        conditionalPanel(paste0("input['", ns("mode"), "'] == 'reagents'"),
          checkboxInput(ns("use_purity"), "Correct weighed masses for purity", value = TRUE))
      )
    ),
    column(8,
      wellPanel(
        h4("Components", tags$small(class = "text-muted fs-6", "concentrations at 1x")),
        uiOutput(ns("sources_ui")),
        uiOutput(ns("mw_ui"))
      ),
      wellPanel(
        h4("Preparation Instruction"),
        uiOutput(ns("errors_ui")),
        uiOutput(ns("warnings_ui")),
        verbatimTextOutput(ns("instruction_text")),
        hr(),
        fluidRow(
          column(4, actionButton(ns("save_btn"), "Save to Memory", class = "btn-success",
                                 width = "100%")),
          column(5, actionButton(ns("to_stocks_btn"), "Add to Liquid stocks",
                                 icon = icon("bottle-droplet"), width = "100%"))
        ),
        tags$small(class = "text-muted d-block mt-2",
          "Once the solution is made, add it to Liquid stocks to use it in other recipes.")
      ),
      wellPanel(
        h4("Composition"),
        tableOutput(ns("composition_table"))
      )
    )
  )
}

#' Input id part made of a name with any characters (hex of its bytes), so
#' that inputs of different recipes and substances never share a value
id_part <- function(x) paste(as.character(charToRaw(enc2utf8(x))), collapse = "")

buffers_server <- function(id, memory, recipes_db, substances_db, liquid_stocks_db,
                           data_dir = "data") {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    fail <- function(msg) showNotification(msg, type = "error", duration = 5)

    # ---- Recipe ---------------------------------------------------------------
    observe({
      groups <- recipes_db()$groups
      groups <- groups[groups %in% recipes_db()$recipes$group]    # not the empty ones
      g <- isolate(input$group)
      if (is.null(g) || !g %in% groups) g <- if (length(groups) > 0) groups[1] else character(0)
      updateSelectInput(session, "group", choices = groups, selected = g)
    })

    observe({
      req(input$group)
      choices <- recipe_names(recipes_db(), input$group)
      r <- isolate(input$recipe)
      if (is.null(r) || !r %in% choices) r <- if (length(choices) > 0) choices[1] else character(0)
      updateSelectInput(session, "recipe", choices = choices, selected = r)
    })

    header <- reactive({
      req(input$recipe)
      h <- get_recipe_header(recipes_db(), input$recipe)
      req(h)
      h
    })
    items <- reactive(get_recipe_items(recipes_db(), header()$recipe))

    output$recipe_info <- renderUI({
      if (nrow(recipes_db()$recipes) == 0) {
        return(tags$div(class = "alert alert-info mb-0",
          "No recipes yet. Write one in Databases \u2192 Buffer recipes."))
      }
      h <- header()
      tags$div(class = "small text-muted",
        if (nzchar(h$description)) tags$div(h$description),
        if (nzchar(h$source)) tags$div("Source: ", h$source))
    })

    # Another recipe starts with its own default volume
    observeEvent(header()$recipe, {
      updateNumericInput(session, "volume", value = header()$volume)
      updateSelectInput(session, "volume_units", selected = header()$volume_units)
    })

    # ---- Choices within the limits of the recipe ----------------------------------
    recipe_id <- function(what, i = "") paste(what, id_part(header()$recipe), i, sep = "_")

    # One value: text; a set: list; a range: number with 0.1 steps
    spec_input <- function(id, label, spec, default, suffix = "") {
      if (!is.null(spec$error)) return(tags$div(class = "alert alert-danger", spec$error))
      current <- suppressWarnings(as.numeric(isolate(input[[id]])))
      if (!spec_allows(spec, current)) current <- default
      if (spec$kind == "value") {
        return(tags$p(tags$strong(paste0(label, ":")), paste0(num_plain(spec$values), suffix)))
      }
      if (spec$kind == "set") {
        values <- vapply(spec$values, num_plain, character(1))
        return(selectInput(ns(id), label, choices = setNames(values, paste0(values, suffix)),
                           selected = num_plain(current)))
      }
      numericInput(ns(id), paste0(label, " (", describe_spec(spec, suffix), ")"),
                   value = current, min = spec$values[1], max = spec$values[2], step = 0.1)
    }

    output$choices_ui <- renderUI({
      h <- header()
      it <- items()
      sol <- solvent_sources(h, dbs(), input$mode)
      tagList(
        spec_input(recipe_id("factor"), "Concentration factor", recipe_factors(h), h$factor, "x"),
        lapply(which(it$type == "ph"), function(i) {
          spec <- parse_ph_targets(it$ph_targets[i])
          spec_input(recipe_id("ph", i), "pH", spec,
                     if (is.null(spec$error)) default_ph(spec) else NA)
        }),
        if (length(sol) > 1) source_input(recipe_id("solvent"), "Solvent", sol)
        else tags$p(class = "mb-0", tags$strong("Solvent:"), h$solvent)
      )
    })

    # ---- Reagent for every component ------------------------------------------
    dbs <- reactive(list(substances = substances_db(), liquid_stocks = liquid_stocks_db(),
                         recipes = recipes_db()))

    source_input <- function(id, label, sources) {
      keys <- vapply(sources, function(s) s$key, character(1))
      labels <- vapply(sources, function(s) s$label, character(1))
      selectInput(ns(id), label, choices = setNames(keys, labels),
                  selected = pick_source(sources, isolate(input[[id]]))$key, width = "100%")
    }

    sources <- reactive({
      it <- items()
      lapply(seq_len(nrow(it)), function(i) {
        if (it$type[i] == "component") component_sources(it[i, ], dbs(), input$mode) else NULL
      })
    })

    output$sources_ui <- renderUI({
      it <- items()
      src <- sources()
      comp <- which(it$type == "component")
      if (length(comp) == 0) return(tags$p(class = "text-muted", "The recipe has no components."))
      lapply(comp, function(i) {
        s <- src[[i]]
        fluidRow(class = "align-items-center mb-2",
          column(5, tags$strong(it$substance[i]), " ",
                 tags$span(class = "text-muted", format_value_unit(it$conc[i], it$units[i]),
                           if (!isTRUE(it$scales[i])) " (not scaled)")),
          column(7, class = "buffer-source",
            if (length(s) > 1) source_input(recipe_id("src", i), NULL, s)
            else if (length(s) == 1) tags$span(s[[1]]$label)
            else tags$span(class = "text-danger", "no suitable stock in the databases"))
        )
      })
    })

    # ---- Calculation -----------------------------------------------------------
    number <- function(x) if (is.null(x)) NULL else suppressWarnings(as.numeric(x))
    collect <- function(what, type, convert = identity) {
      idx <- which(items()$type == type)
      vals <- lapply(idx, function(i) convert(input[[recipe_id(what, i)]]))
      names(vals) <- as.character(idx)
      vals[!vapply(vals, is.null, logical(1))]
    }

    mw_names <- reactiveVal(character(0))      # substances that were asked for their MW
    observeEvent(header()$recipe, mw_names(character(0)), priority = 10)
    mw_id <- function(name) paste0("mw_", id_part(name))
    manual_mw <- reactive({
      vals <- vapply(mw_names(), function(n) number(input[[mw_id(n)]]) %||% NA_real_, numeric(1))
      setNames(vals, mw_names())
    })

    result <- reactive({
      h <- header()
      spec <- recipe_factors(h)
      prepare_buffer(dbs(), h$recipe, input$volume, input$volume_units,
                     factor = if (identical(spec$kind, "value")) spec$values
                              else number(input[[recipe_id("factor")]]),
                     ph = collect("ph", "ph", number),
                     sources = collect("src", "component"),
                     mode = input$mode, use_purity = isTRUE(input$use_purity),
                     manual_mw = manual_mw(),
                     solvent_source = input[[recipe_id("solvent")]])
    })
    ok <- reactive(is.null(result()$errors))

    # MW fields appear for substances without a MW and stay while the recipe
    # is shown, so that an entered value can be corrected
    observe({
      missing <- setdiff(result()$needs_mw, mw_names())
      if (length(missing) > 0) mw_names(c(isolate(mw_names()), missing))
    })

    output$mw_ui <- renderUI({
      known <- vapply(mw_names(), function(n) !is.na(substance_mw(n, substances_db())), logical(1))
      ask <- mw_names()[!known]
      if (length(ask) == 0) return(NULL)
      tags$div(class = "alert alert-info mt-3 mb-0",
        tags$p("No molecular weight in the databases. Enter it to calculate the mass:"),
        lapply(ask, function(n) {
          numericInput(ns(mw_id(n)), paste0(n, ", MW (Da)"),
                       value = isolate(input[[mw_id(n)]]) %||% NA, min = 0, step = 0.01)
        }),
        tags$small("To keep the MW for next time, save the substance in ",
                   "Databases \u2192 Custom substances under the same name."))
    })

    output$errors_ui <- renderUI({
      r <- result()
      msgs <- c(r$errors, if (length(r$needs_mw) > 0) {
        paste0("Enter the molecular weight of ", paste(r$needs_mw, collapse = ", "), " above.")
      })
      messages_alert(msgs, "Cannot calculate:", "alert-danger")
    })

    output$warnings_ui <- renderUI({
      req(ok())
      messages_alert(result()$warnings, "Warnings:", "alert-warning")
    })

    output$instruction_text <- renderText({
      req(ok())
      result()$instruction_text
    })

    output$composition_table <- renderTable({
      req(ok())
      result()$technical_metadata$composition
    }, striped = TRUE, hover = TRUE, width = "100%")

    # ---- Save -------------------------------------------------------------------
    observeEvent(input$save_btn, {
      if (!ok()) return(fail("Nothing to save: the recipe cannot be calculated."))
      save_series_to_memory(memory, list(result()))
    })

    observeEvent(input$to_stocks_btn, {
      if (!ok()) return(fail("The recipe cannot be calculated."))
      ip <- result()$input_parameters
      ph <- suppressWarnings(as.numeric(tail(ip$ph, 1)))
      res <- add_liquid_stock(liquid_stocks_db()$data, ip$recipe, ip$factor, "x",
                              solvent = ip$solvent, pH = ph,
                              date = format(Sys.Date(), "%d.%m.%Y"))
      if (!is.null(res$error)) return(fail(res$error))
      new_db <- list(data = res$data, sheet_name = LIQUID_STOCKS_SHEET)
      saved <- try(save_liquid_stocks_db(new_db, data_dir), silent = TRUE)
      if (inherits(saved, "try-error")) {
        return(fail(paste("Could not save liquid stocks file:", attr(saved, "condition")$message)))
      }
      liquid_stocks_db(new_db)
      showNotification(paste0(num_plain(ip$factor), "x ", ip$recipe, " added to Liquid stocks."),
                       type = "message", duration = 3)
    })
  })
}
