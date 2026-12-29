# ==============================================================================
# ui_mw_database.R
# Databases tab: left panel selector + add form + edit/remove of an existing
# entry (edited in a dialog), right panel shows the currently selected
# database table. The form fields are shared by the add form (input ids start
# with "new_") and the edit dialog ("edit_").
# Operates on six reactives: proteins_db, substances_db, stocks_db,
# liquid_stocks_db, buffer_recipes_db, pipettes_db. Buffer recipes have
# their own editor in the right panel (R/ui_recipe_editor.R). Saves changes
# back to the corresponding xlsx files (only the edited database file is
# rewritten).
# ==============================================================================

# Database selector groups: group title -> c(label = value).
# Add a new group/entry here to make it appear in the selector.
DB_SELECTOR_GROUPS <- list(
  "Dry substances" = c(
    "Common substances" = "subst_common",
    "Custom substances" = "subst_custom"
  ),
  "Proteins" = c(
    "Common proteins"   = "prot_common",
    "Custom proteins"   = "prot_custom",
    "Available stocks"  = "stocks"
  ),
  "Solutions" = c(
    "Liquid stocks"     = "liquid_stocks",
    "Buffer recipes"    = "buffer_recipes"
  ),
  "Equipment" = c(
    "Pipettes"          = "pipettes"
  )
)

# A single Shiny radio-button input whose options are visually split into
# titled groups. Markup mirrors shiny::radioButtons(), so the standard
# radio input binding reads it and input[[inputId]] behaves as usual.
grouped_radio_buttons <- function(inputId, groups, selected = NULL) {
  all_values <- unlist(groups, use.names = FALSE)
  if (is.null(selected)) selected <- all_values[1]

  option_tag <- function(label, value) {
    tags$div(class = "radio ms-3",
      tags$label(
        tags$input(type = "radio", name = inputId, value = value,
                   checked = if (identical(value, selected)) "checked" else NULL),
        tags$span(label)
      )
    )
  }

  group_tags <- lapply(seq_along(groups), function(i) {
    opts <- groups[[i]]
    tagList(
      tags$div(class = paste("fw-bold text-muted small text-uppercase",
                             if (i > 1) "mt-3" else ""),
               names(groups)[i]),
      mapply(option_tag, names(opts), unname(opts), SIMPLIFY = FALSE)
    )
  })

  tags$div(id = inputId,
           class = "form-group shiny-input-radiogroup shiny-input-container",
           role = "radiogroup",
           tags$div(class = "shiny-options-group", group_tags))
}

# --- Form fields ---------------------------------------------------------------
# `p` is the prefix of the input ids, `v` the entry to show (one-row data
# frame or list; empty for a new entry).

entry_text <- function(x, default = "") if (length(x) == 0 || is.na(x)) default else x

# A unit the app does not know (typed in Excel) stays visible instead of being
# replaced by the first unit of the list; saving asks for a known one
unit_field <- function(id, units, current) {
  if (!current %in% units) {
    units <- c(setNames(current, if (nzchar(current)) current else tr("(not set)")), units)
  }
  selectInput(id, "\u00a0", choices = units, selected = current)
}

substance_name_field <- function(ns, p, v = list()) {
  textInput(ns(paste0(p, "substance")), tr("Substance name"), value = entry_text(v$substance),
            placeholder = tr("e.g. NaCl"), width = "100%")
}

# All volumes in µl
pipette_fields <- function(ns, p, v = list()) {
  id <- function(x) ns(paste0(p, "pip_", x))
  tagList(
    textInput(id("name"), tr("Pipette name"), value = entry_text(v$name), placeholder = tr("e.g. P20"),
              width = "100%"),
    fluidRow(
      column(6, numericInput(id("min"), tr("Min volume (\u00b5l)"),
                             value = v$min_volume %||% NA_real_, min = 0, step = 0.1,
                             width = "100%")),
      column(6, numericInput(id("max"), tr("Max volume (\u00b5l)"),
                             value = v$max_volume %||% NA_real_, min = 0, step = 0.1,
                             width = "100%"))
    ),
    numericInput(id("inc"), tr("Increment (\u00b5l)"),
                 value = v$increment %||% NA_real_, min = 0, step = 0.001, width = "100%")
  )
}

mw_field <- function(ns, p, v = list()) {
  numericInput(ns(paste0(p, "mw")), tr("Molecular weight (Da)"),
               value = v$MW %||% NA_real_, min = 0, step = 0.01, width = "100%")
}

# Optional supplier / purity / catalogue number / location
custom_substance_fields <- function(ns, p, v = list()) {
  id <- function(x) ns(paste0(p, x))
  tagList(
    textInput(id("supplier"), tr("Supplier (optional)"), value = entry_text(v$supplier),
              placeholder = tr("e.g. Merck"), width = "100%"),
    fluidRow(
      column(6, numericInput(id("purity"), tr("Purity, % (optional)"),
                             value = v$purity %||% NA_real_, min = 0, max = 100, step = 0.1,
                             width = "100%")),
      column(6, textInput(id("cat"), tr("Cat# (optional)"), value = entry_text(v$cat),
                          placeholder = tr("e.g. E5134"), width = "100%"))
    ),
    textInput(id("location"), tr("Location (optional)"), value = entry_text(v$location),
              placeholder = tr("e.g. room 12, shelf 3"), width = "100%"),
    tags$small(class = "text-muted d-block mb-2",
      tr("Empty purity is treated as 100%. The mass to weigh is corrected for purity."))
  )
}

stock_fields <- function(ns, p, v = list(units = "mg/ml")) {
  id <- function(x) ns(paste0(p, x))
  tagList(
    textInput(id("date"), tr("Date"), value = entry_text(v$date), placeholder = tr("e.g. 12.10.2025"),
              width = "100%"),
    fluidRow(
      column(8, numericInput(id("conc"), tr("Concentration"),
                             value = v$conc %||% NA_real_, min = 0, step = 0.01, width = "100%")),
      column(4, unit_field(id("units"), ALL_CONC_UNITS, entry_text(v$units)))
    ),
    textInput(id("comments"), tr("Comments (optional)"), value = entry_text(v$comments),
              placeholder = tr("e.g. AF647 DOL 1.67"), width = "100%")
  )
}

# Reagent stock solutions made in the lab
liquid_stock_fields <- function(ns, p, v = list(units = "M", solvent = "water")) {
  id <- function(x) ns(paste0(p, "liq_", x))
  tagList(
    fluidRow(
      column(8, numericInput(id("conc"), tr("Concentration"),
                             value = v$conc %||% NA_real_, min = 0, step = 0.01, width = "100%")),
      column(4, unit_field(id("units"), SOLUTION_CONC_UNITS, entry_text(v$units)))
    ),
    fluidRow(
      column(8, textInput(id("solvent"), tr("Solvent"), value = entry_text(v$solvent),
                          placeholder = tr("e.g. water, DMSO"), width = "100%")),
      column(4, numericInput(id("ph"), tr("pH (optional)"),
                             value = v$pH %||% NA_real_, min = 0, max = 14, step = 0.1,
                             width = "100%"))
    ),
    textInput(id("date"), tr("Date (optional)"), value = entry_text(v$date),
              placeholder = tr("e.g. 12.10.2025"), width = "100%"),
    textInput(id("comments"), tr("Comments (optional)"), value = entry_text(v$comments),
              placeholder = tr("e.g. fridge 2, shelf B"), width = "100%"),
    tags$small(class = "text-muted d-block mb-2",
      tr(paste("Use the substance name as in Dry substances, so that buffer recipes",
               "can offer this stock instead of weighing.")))
  )
}

#' Dialog for editing one entry, filled in with its current values.
#' @param type database type (see db_info in mw_database_server)
#' @param entry one-row data frame
edit_entry_dialog <- function(ns, type, sheet, entry) {
  p <- "edit_"
  modalDialog(
    title = paste(tr("Edit entry"), "\u2014", tr(sheet)),
    if (type != "pipettes") substance_name_field(ns, p, entry),
    switch(type,
      pipettes      = pipette_fields(ns, p, entry),
      stocks        = stock_fields(ns, p, entry),
      liquid_stocks = liquid_stock_fields(ns, p, entry),
      tagList(mw_field(ns, p, entry),
              if ("purity" %in% names(entry)) custom_substance_fields(ns, p, entry))
    ),
    footer = tagList(
      modalButton(tr("Cancel")),
      actionButton(ns("edit_save"), tr("Save Changes"), class = "btn-success")
    ),
    easyClose = FALSE
  )
}

mw_database_ui <- function(id) {
  ns <- NS(id)

  sel_js <- paste0("input['", ns("db_selector"), "']")
  is_stocks_js     <- paste0(sel_js, " == 'stocks'")
  is_liquid_js     <- paste0(sel_js, " == 'liquid_stocks'")
  has_variants_js  <- paste0(is_stocks_js, " || ", is_liquid_js)
  is_recipes_js    <- paste0(sel_js, " == 'buffer_recipes'")
  not_recipes_js   <- paste0(sel_js, " != 'buffer_recipes'")
  is_pipettes_js   <- paste0(sel_js, " == 'pipettes'")
  not_pipettes_js  <- paste0(sel_js, " != 'pipettes'")
  is_mw_js         <- paste0(sel_js, " != 'stocks' && ", sel_js, " != 'pipettes' && ",
                             sel_js, " != 'liquid_stocks'")
  is_subst_custom_js <- paste0(sel_js, " == 'subst_custom'")

  fluidRow(
    # ----- Left panel: navigation + add/edit/remove -------------------------------
    column(4,
      wellPanel(
        h4("Database"),
        grouped_radio_buttons(ns("db_selector"), DB_SELECTOR_GROUPS,
                              selected = "subst_common")
      ),

      # Pipette groups: choose / create / delete (pipettes only)
      conditionalPanel(
        condition = is_pipettes_js,
        wellPanel(
          h4("Pipette Group"),
          selectInput(ns("pip_group"), label = NULL, choices = character(0)),
          fluidRow(class = "g-2",
            column(8, textInput(ns("new_group_name"), label = NULL,
                                placeholder = "New group name")),
            column(4, actionButton(ns("create_group"), "Create", width = "100%"))
          ),
          actionButton(ns("delete_group"), "Delete group",
                       class = "btn-outline-danger btn-sm", width = "100%"),
          tags$small(class = "text-muted d-block mt-2",
            "Add, edit, remove and enable/disable below apply to the selected group.")
        )
      ),

      conditionalPanel(condition = not_recipes_js,
        wellPanel(
          h4("Add Entry"),
          conditionalPanel(condition = not_pipettes_js, substance_name_field(ns, "new_")),
          conditionalPanel(condition = is_pipettes_js, pipette_fields(ns, "new_")),
          conditionalPanel(condition = is_mw_js, mw_field(ns, "new_")),
          conditionalPanel(condition = is_subst_custom_js, custom_substance_fields(ns, "new_")),
          conditionalPanel(condition = is_stocks_js, stock_fields(ns, "new_")),
          conditionalPanel(condition = is_liquid_js, liquid_stock_fields(ns, "new_")),

          actionButton(ns("add_btn"), "Add Entry",
                       class = "btn-success", width = "100%")
        )
      ),

      # Existing entry: edited in a dialog, or removed
      conditionalPanel(condition = not_recipes_js,
        wellPanel(
          h4("Edit or Remove Entry"),
          selectInput(ns("entry"),
                      label = textOutput(ns("entry_label"), inline = TRUE),
                      choices = character(0)),
          # Variant selector for stocks (multiple variants per substance)
          conditionalPanel(
            condition = has_variants_js,
            selectInput(ns("entry_variant"), "Variant", choices = character(0))
          ),
          fluidRow(class = "g-2",
            column(6, actionButton(ns("edit_btn"), "Edit Entry",
                                   class = "btn-primary", width = "100%")),
            column(6, actionButton(ns("remove_btn"), "Remove Entry",
                                   class = "btn-danger", width = "100%"))
          )
        )
      ),

      # Enable / disable pipettes without deleting them (saved to the file)
      conditionalPanel(
        condition = is_pipettes_js,
        wellPanel(
          h4("Enabled Pipettes"),
          tags$small(class = "text-muted",
            "Only enabled pipettes are used for pipette-based volume precision. ",
            "Changes are saved immediately."),
          checkboxGroupInput(ns("enabled_pipettes"), label = NULL,
                             choices = character(0))
        )
      )
    ),

    # ----- Right panel: current table ---------------------------------------
    column(8,
      conditionalPanel(condition = not_recipes_js,
        wellPanel(
          h3(textOutput(ns("current_db_title"))),
          tableOutput(ns("current_db_table"))
        )
      ),
      # Buffer recipes: groups, recipes, details and steps
      conditionalPanel(condition = is_recipes_js,
        recipe_editor_ui(ns("recipes"))
      )
    )
  )
}

mw_database_server <- function(id, proteins_db, substances_db, stocks_db,
                               liquid_stocks_db, buffer_recipes_db, pipettes_db,
                               data_dir = "data") {
  moduleServer(id, function(input, output, session) {

    recipe_editor_server("recipes", buffer_recipes_db, substances_db, liquid_stocks_db,
                         data_dir = data_dir)

    # Map the selector value to (type, sheet) pair
    db_info <- reactive({
      switch(input$db_selector,
        "subst_common" = list(type = "substances", sheet = "Common substances"),
        "subst_custom" = list(type = "substances", sheet = "Custom substances"),
        "prot_common"  = list(type = "proteins",   sheet = "Common proteins"),
        "prot_custom"  = list(type = "proteins",   sheet = "Custom proteins"),
        "stocks"       = list(type = "stocks",     sheet = "Available stocks"),
        "liquid_stocks" = list(type = "liquid_stocks", sheet = LIQUID_STOCKS_SHEET),
        "buffer_recipes" = list(type = "buffer_recipes", sheet = "Buffer recipes"),
        "pipettes"     = list(type = "pipettes",   sheet = "Pipettes"),
        list(type = "substances", sheet = "Common substances")
      )
    })

    # Get the current dataframe
    # ---- Pipette groups --------------------------------------------------------
    # Selected group if it exists, else the first one (creation order)
    current_pip_group <- reactive({
      groups <- pipettes_db()$groups
      g <- input$pip_group
      if (!is.null(g) && g %in% groups) g else if (length(groups) > 0) groups[1] else NULL
    })

    # Group selector follows the database. A handler that wants a specific
    # group selected after its save (create/delete) sets `pending_group`
    # before committing; the sync below applies it once.
    pending_group <- NULL
    observeEvent(pipettes_db()$groups, {
      groups <- pipettes_db()$groups
      g <- pending_group %||% isolate(input$pip_group)
      pending_group <<- NULL
      if (is.null(g) || !g %in% groups) g <- if (length(groups) > 0) groups[1] else character(0)
      updateSelectInput(session, "pip_group",
                        choices = if (length(groups) > 0) groups else character(0),
                        selected = g)
    }, ignoreNULL = FALSE)

    current_df <- reactive({
      info <- db_info()
      if (info$type == "substances") {
        substances_db()[[info$sheet]]
      } else if (info$type == "proteins") {
        proteins_db()[[info$sheet]]
      } else if (info$type == "pipettes") {
        df <- group_pipettes(pipettes_db(), current_pip_group())
        df[, setdiff(names(df), "group"), drop = FALSE]
      } else if (info$type == "liquid_stocks") {
        liquid_stocks_db()$data
      } else if (info$type == "buffer_recipes") {
        NULL                        # shown by the recipe editor instead
      } else {
        stocks_db()$data
      }
    })

    output$current_db_title <- renderText({
      info <- db_info()
      if (info$type == "pipettes") {
        g <- current_pip_group()
        if (is.null(g)) tr("Pipettes (no groups)") else paste(tr("Pipettes"), "\u2014", g)
      } else {
        tr(info$sheet)
      }
    })

    output$current_db_table <- renderTable({
      df <- current_df()
      if (is.null(df) || nrow(df) == 0) {
        return(tr_columns(data.frame(Note = tr("No entries."))))
      }
      out <- df
      if (db_info()$type == "pipettes") {
        for (col in c("min_volume", "max_volume", "increment")) {
          out[[col]] <- vapply(out[[col]], num_plain, character(1))
        }
        out$enabled <- ifelse(out$enabled, tr("Yes"), tr("No"))
        names(out) <- c("name", "min_volume, \u00b5l", "max_volume, \u00b5l",
                        "increment, \u00b5l", "enabled")
        return(tr_columns(out))
      }
      # Format each value on its own: format() on a whole column pads every
      # number to the same width and decimals ("58.44" -> "   58.44")
      fmt_each <- function(x, ...) vapply(x, function(v) {
        if (is.na(v)) "" else trimws(format(v, digits = 15, scientific = FALSE,
                                             drop0trailing = TRUE, ...))
      }, character(1), USE.NAMES = FALSE)
      if ("MW" %in% names(out)) out$MW <- fmt_each(out$MW, big.mark = ",")
      if ("purity" %in% names(out)) {
        out$purity <- sub("%$", "", format_purity(out$purity))
        names(out)[names(out) == "purity"] <- "purity, %"
        names(out)[names(out) == "cat"] <- "cat#"
      }
      if ("conc" %in% names(out)) out$conc <- fmt_each(out$conc)
      if ("pH" %in% names(out)) out$pH <- fmt_each(out$pH)
      tr_columns(out)
    }, striped = TRUE, hover = TRUE, width = "100%")

    output$entry_label <- renderText({
      tr(if (db_info()$type == "pipettes") "Pipette" else "Substance")
    })

    # ---- Entry selector (edit / remove) --------------------------------------
    # The selection is kept while the entry exists. After an edit these hold the
    # entry's new name and variant, which the updated lists then select.
    pending_entry <- NULL
    pending_variant <- NULL      # list(substance, label)

    keep_or_first <- function(value, choices) {
      if (length(choices) == 0) character(0)
      else if (!is.null(value) && value %in% choices) value
      else choices[1]
    }

    observe({
      df <- current_df()
      is_pip <- db_info()$type == "pipettes"
      # Pipettes keep their volume order; Custom substances are listed by their
      # full label; other databases are alphabetical
      entries <- if (is.null(df) || nrow(df) == 0) {
        character(0)
      } else if (is_pip) {
        df$name
      } else if ("purity" %in% names(df)) {
        sheet_labels(sort_mw_sheet(df))
      } else {
        u <- unique(df$substance)
        u[order(tolower(u))]
      }
      selected <- keep_or_first(pending_entry %||% isolate(input$entry), entries)
      pending_entry <<- NULL
      updateSelectInput(session, "entry", choices = entries, selected = selected)
    })

    # Variant dropdown only for stocks (available and liquid)
    observe({
      info <- db_info()
      if (!info$type %in% c("stocks", "liquid_stocks")) return()
      req(input$entry)
      v <- if (info$type == "stocks") get_stock_variants(stocks_db(), input$entry)
           else get_liquid_stock_variants(liquid_stocks_db(), input$entry)
      wanted <- isolate(input$entry_variant)
      if (identical(pending_variant$substance, input$entry)) {
        wanted <- pending_variant$label
        pending_variant <<- NULL
      }
      updateSelectInput(session, "entry_variant", choices = v$labels,
                        selected = keep_or_first(wanted, v$labels))
    })

    # ---- Saving --------------------------------------------------------------
    notify_error <- function(msg) {
      showNotification(msg, type = "error", duration = 5)
      FALSE
    }

    # Write a database file, then update the app; FALSE (with a message) when
    # the file cannot be written
    commit <- function(save, db, new_db, what) {
      ok <- try(save(new_db), silent = TRUE)
      if (inherits(ok, "try-error")) {
        return(notify_error(paste0(tr("Could not save the file:"), " ", tr(what), ". ",
                                   attr(ok, "condition")$message)))
      }
      db(new_db)
      TRUE
    }

    commit_pipettes <- function(df, msg, groups = isolate(pipettes_db()$groups)) {
      new_db <- list(data = sort_pipettes(df, groups), groups = groups,
                     sheet_name = "Pipettes")
      ok <- commit(function(x) save_pipettes_db(x, data_dir), pipettes_db, new_db, "Pipettes")
      if (ok && !is.null(msg)) showNotification(msg, type = "message", duration = 2)
      ok
    }

    # Whole table of the selected database (pipettes: all groups)
    entry_table <- function(info) {
      switch(info$type,
        pipettes      = pipettes_db()$data,
        stocks        = stocks_db()$data,
        liquid_stocks = liquid_stocks_db()$data,
        substances    = substances_db()[[info$sheet]],
        proteins      = proteins_db()[[info$sheet]]
      )
    }

    commit_table <- function(info, df) {
      switch(info$type,
        pipettes = commit_pipettes(df, NULL),
        stocks = commit(function(x) save_stocks_db(x, data_dir), stocks_db,
                        list(data = sort_stocks(df), sheet_name = "Available stocks"),
                        "Available stocks"),
        liquid_stocks = commit(function(x) save_liquid_stocks_db(x, data_dir), liquid_stocks_db,
                               list(data = sort_liquid_stocks(df),
                                    sheet_name = LIQUID_STOCKS_SHEET), LIQUID_STOCKS_SHEET),
        {
          is_subst <- info$type == "substances"
          rv <- if (is_subst) substances_db else proteins_db
          save <- if (is_subst) save_substances_db else save_proteins_db
          db <- rv()
          db[[info$sheet]] <- df
          # Only the edited sheet's file is rewritten
          commit(function(x) save(x, data_dir, sheets = info$sheet), rv, rebuild_mw_all(db),
                 info$sheet)
        }
      )
    }

    # The table with the entry of a form added, or put in place of row `replace`
    # @param p prefix of the form's input ids
    # @return list(data, label) or list(error)
    table_with_form <- function(info, p, replace = NULL) {
      df <- entry_table(info)
      f <- function(x) input[[paste0(p, x)]]
      switch(info$type,
        pipettes = add_pipette(df, current_pip_group(), f("pip_name"), f("pip_min"),
                               f("pip_max"), f("pip_inc"), replace = replace),
        stocks = add_stock(df, f("substance"), f("date"), f("conc"), f("units"),
                           f("comments"), replace = replace),
        liquid_stocks = add_liquid_stock(df, f("substance"), f("liq_conc"), f("liq_units"),
                                         solvent = f("liq_solvent"), pH = f("liq_ph"),
                                         date = f("liq_date"), comments = f("liq_comments"),
                                         replace = replace),
        add_mw_entry(df, info$sheet, f("substance"), f("mw"), supplier = f("supplier"),
                     purity = f("purity"), cat = f("cat"), location = f("location"),
                     replace = replace)
      )
    }

    # Row of an entry in entry_table(), NA when there is none
    find_entry <- function(info, entry, variant) {
      df <- entry_table(info)
      entry <- entry %||% ""
      variant <- variant %||% ""
      if (nrow(df) == 0) return(NA_integer_)
      switch(info$type,
        pipettes = which(df$group %in% current_pip_group() & df$name == entry)[1],
        stocks = which(df$substance == entry &
                       mapply(stock_variant_label, df$date, df$comments) == variant)[1],
        liquid_stocks = find_liquid_stock(df, entry, variant),
        match(entry, sheet_labels(df))
      )
    }

    # ---- Add entry -----------------------------------------------------------
    observeEvent(input$add_btn, {
      info <- db_info()
      res <- table_with_form(info, "new_")
      if (!is.null(res$error)) return(notify_error(res$error))
      if (!commit_table(info, res$data)) return()

      text_ids <- switch(info$type,
        pipettes = "pip_name", stocks = c("substance", "date", "comments"),
        liquid_stocks = c("substance", "liq_date", "liq_comments"),
        c("substance", "supplier", "cat", "location"))
      num_ids <- switch(info$type,
        pipettes = c("pip_min", "pip_max", "pip_inc"), stocks = "conc",
        liquid_stocks = c("liq_conc", "liq_ph"), c("mw", "purity"))
      for (id in text_ids) updateTextInput(session, paste0("new_", id), value = "")
      for (id in num_ids) updateNumericInput(session, paste0("new_", id), value = NA_real_)

      showNotification(
        switch(info$type,
          pipettes = tr("Pipette '{name}' added to '{group}'.",
                        name = res$label, group = current_pip_group()),
          stocks = tr("Stock entry added."),
          liquid_stocks = tr("Liquid stock added."),
          tr("Added '{name}' to {database}.", name = res$label, database = tr(info$sheet))),
        type = "message", duration = 2)
    })

    # ---- Edit entry ----------------------------------------------------------
    # The entry being edited, as it was selected when the dialog opened
    editing <- NULL

    observeEvent(input$edit_btn, {
      info <- db_info()
      idx <- find_entry(info, input$entry, input$entry_variant)
      if (is.na(idx)) return(notify_error(tr("Select an entry to edit.")))
      editing <<- list(info = info, entry = input$entry, variant = input$entry_variant)
      showModal(edit_entry_dialog(session$ns, info$type, info$sheet,
                                  entry_table(info)[idx, , drop = FALSE]))
    })

    # Other databases refer to substances by name: tell the user what no longer
    # matches after a rename (NULL when nothing is affected)
    rename_warning <- function(info, old, new) {
      same <- function(x, y) tolower(trimws(x)) == tolower(trimws(y))
      if (same(old, new)) return(NULL)
      if (info$type == "proteins") {
        n <- sum(stocks_db()$data$substance == old)
        if (n == 0 || any(same(proteins_db()$all$substance, old))) return(NULL)
        return(tr(if (n == 1) {
          paste("1 entry in Available stocks still uses the name '{name}'. Rename it there too,",
                "so that MW-Based Preparation can find the stock.")
        } else {
          paste("{n} entries in Available stocks still use the name '{name}'. Rename it there too,",
                "so that MW-Based Preparation can find the stock.")
        }, n = n, name = old))
      }
      if (info$type %in% c("substances", "liquid_stocks")) {
        left <- if (info$type == "substances") substances_db()$all$substance
                else liquid_stocks_db()$data$substance
        used <- recipes_using_substance(buffer_recipes_db(), old)
        if (length(used) == 0 || any(same(left, old))) return(NULL)
        return(tr(paste("Buffer recipes still use the name '{name}': {recipes}. Rename it there too,",
                        "so that they can find this entry."),
                  name = old, recipes = paste(used, collapse = ", ")))
      }
      NULL
    }

    observeEvent(input$edit_save, {
      if (is.null(editing)) return()
      info <- editing$info
      idx <- find_entry(info, editing$entry, editing$variant)
      if (is.na(idx)) {
        removeModal()
        return(notify_error(tr("The entry no longer exists.")))
      }
      old <- entry_table(info)[idx, , drop = FALSE]
      res <- table_with_form(info, "edit_", replace = idx)
      if (!is.null(res$error)) return(notify_error(res$error))   # the dialog stays open

      if (identical(res$data, entry_table(info))) {              # nothing changed
        editing <<- NULL
        removeModal()
        return()
      }

      has_variants <- info$type %in% c("stocks", "liquid_stocks")
      new_name <- if (info$type == "pipettes") res$label else trimws(input$edit_substance)
      pending_entry <<- if (has_variants) new_name else res$label
      pending_variant <<- if (has_variants) list(substance = new_name, label = res$label)
      if (!commit_table(info, res$data)) {
        pending_entry <<- NULL
        pending_variant <<- NULL
        return()
      }
      editing <<- NULL
      removeModal()
      saved <- if (has_variants) paste0(new_name, ", ", res$label) else res$label
      showNotification(tr("'{name}' saved.", name = saved), type = "message", duration = 2)
      if (info$type != "pipettes") {
        warning <- rename_warning(info, old$substance, new_name)
        if (!is.null(warning)) showNotification(warning, type = "warning", duration = 12)
      }
    })

    # ---- Remove entry --------------------------------------------------------
    observeEvent(input$remove_btn, {
      info <- db_info()
      idx <- find_entry(info, input$entry, input$entry_variant)
      if (is.na(idx)) return(notify_error(tr("Select an entry to remove.")))
      if (!commit_table(info, entry_table(info)[-idx, , drop = FALSE])) return()
      showNotification(
        switch(info$type,
          pipettes = tr("Pipette '{name}' removed from '{group}'.",
                        name = input$entry, group = current_pip_group()),
          stocks = tr("Stock entry removed."),
          liquid_stocks = tr("Liquid stock removed."),
          tr("Removed '{name}' from {database}.", name = input$entry,
             database = tr(info$sheet))),
        type = "message", duration = 2)
    })

    # ---- Create / delete pipette groups -------------------------------------
    observeEvent(input$create_group, {
      gname <- trimws(input$new_group_name %||% "")
      groups <- pipettes_db()$groups
      if (!nzchar(gname)) {
        showNotification(tr("Group name is required."), type = "error", duration = 3)
        return()
      }
      if (tolower(gname) %in% tolower(groups)) {
        showNotification(tr("Group '{name}' already exists.", name = gname),
                         type = "error", duration = 3)
        return()
      }
      pending_group <<- gname
      if (commit_pipettes(pipettes_db()$data, tr("Group '{name}' created.", name = gname),
                          groups = c(groups, gname))) {
        updateTextInput(session, "new_group_name", value = "")
      } else {
        pending_group <<- NULL
      }
    })

    observeEvent(input$delete_group, {
      grp <- current_pip_group()
      if (is.null(grp)) return()
      n <- sum(pipettes_db()$data$group == grp)
      showModal(modalDialog(
        title = tr("Delete pipette group"),
        if (n > 0) tr("Delete group '{name}' and its {n} pipette(s)? This cannot be undone.",
                      name = grp, n = n)
        else tr("Delete group '{name}'? This cannot be undone.", name = grp),
        footer = tagList(
          modalButton(tr("Cancel")),
          actionButton(session$ns("confirm_delete_group"), tr("Delete"), class = "btn-danger")
        ),
        easyClose = TRUE
      ))
    })

    observeEvent(input$confirm_delete_group, {
      removeModal()
      grp <- current_pip_group()
      if (is.null(grp)) return()
      df <- pipettes_db()$data
      groups <- setdiff(pipettes_db()$groups, grp)
      pending_group <<- if (length(groups) > 0) groups[1] else NULL
      commit_pipettes(df[df$group != grp, , drop = FALSE],
                      tr("Group '{name}' deleted.", name = grp), groups = groups)
    })

    # ---- Enabled pipettes (selected group) ----------------------------------
    # Checkbox values are "<group>::<name>" so a late event from a
    # previously shown group can be recognised and ignored
    pip_key <- function(group, name) paste0(group, "::", name)
    shown_enabled_group <- NULL

    # DB -> checkboxes
    observe({
      grp <- current_pip_group()
      df <- group_pipettes(pipettes_db(), grp)
      shown_enabled_group <<- grp
      labels <- pipette_label(df$name, df$min_volume, df$max_volume, df$increment)
      updateCheckboxGroupInput(session, "enabled_pipettes",
                               choices = setNames(pip_key(df$group, df$name), labels),
                               selected = pip_key(df$group, df$name)[df$enabled])
    })

    # Checkboxes -> DB (saved immediately; no-op when already in sync)
    observeEvent(input$enabled_pipettes, {
      grp <- shown_enabled_group
      if (is.null(grp)) return()
      sel <- input$enabled_pipettes %||% character(0)
      if (!all(startsWith(sel, paste0(grp, "::")))) return()   # stale event
      df <- pipettes_db()$data
      in_grp <- df$group == grp
      new_enabled <- pip_key(df$group[in_grp], df$name[in_grp]) %in% sel
      if (identical(new_enabled, df$enabled[in_grp])) return()
      df$enabled[in_grp] <- new_enabled
      commit_pipettes(df, NULL)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)
  })
}
