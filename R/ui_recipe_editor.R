# ==============================================================================
# ui_recipe_editor.R
# Buffer recipes editor, shown in the Databases tab (section "Buffer
# recipes"): recipe groups, the recipes of a group, recipe details and the
# ordered steps (components, pH adjustment, bringing to volume, actions).
# Every change is saved to data/private/buffer_recipes.xlsx at once, except
# the recipe details form, which has its own Save button.
# The Buffers & Solutions tab (R/ui_buffers.R) only prepares the recipes.
# ==============================================================================

recipe_editor_ui <- function(id) {
  ns <- NS(id)
  type_is <- function(t) paste0("input['", ns("s_type"), "'] == '", t, "'")

  tagList(
    # ----- Groups and recipes ------------------------------------------------
    fluidRow(
      column(5,
        wellPanel(
          h4("Recipe group"),
          selectInput(ns("group"), label = NULL, choices = character(0), width = "100%"),
          fluidRow(class = "g-2",
            column(8, textInput(ns("group_name"), label = NULL, placeholder = "Group name")),
            column(4, actionButton(ns("create_group"), "Create", width = "100%"))
          ),
          fluidRow(class = "g-2",
            column(6, actionButton(ns("rename_group"), "Rename",
                                   class = "btn-sm btn-outline-primary", width = "100%")),
            column(6, actionButton(ns("delete_group"), "Delete group",
                                   class = "btn-sm btn-outline-danger", width = "100%"))
          ),
          tags$small(class = "text-muted d-block mt-2",
            "Rename gives the selected group the name typed above.")
        )
      ),
      column(7,
        wellPanel(
          h4("Recipes"),
          selectInput(ns("recipe"), label = NULL, choices = character(0),
                      selectize = FALSE, size = 5, width = "100%"),
          textInput(ns("recipe_name"), label = NULL,
                    placeholder = "Name of a new recipe or copy"),
          fluidRow(class = "g-2",
            column(4, actionButton(ns("new_recipe"), "New", class = "btn-success", width = "100%")),
            column(4, actionButton(ns("clone_recipe"), "Clone", width = "100%")),
            column(4, actionButton(ns("delete_recipe"), "Delete", class = "btn-danger",
                                   width = "100%"))
          ),
          tags$small(class = "text-muted d-block mt-2",
            "New and Clone use the name typed above. To move a recipe to another ",
            "group, change its group in the details and save.")
        )
      )
    ),

    # ----- Details and steps of the selected recipe ----------------------------
    uiOutput(ns("no_recipe")),
    tags$div(id = ns("recipe_panel"),
      wellPanel(
        h4("Recipe details"),
        fluidRow(
          column(6, textInput(ns("h_name"), "Name", width = "100%")),
          column(6, selectInput(ns("h_group"), "Group", choices = character(0),
                                width = "100%"))
        ),
        textInput(ns("h_description"), "Description", width = "100%"),
        fluidRow(
          column(3, numericInput(ns("h_volume"), "Default volume", value = 1, min = 0)),
          column(3, selectInput(ns("h_volume_units"), "\u00a0", choices = VOLUME_UNITS,
                                selected = "L")),
          column(3, numericInput(ns("h_factor"), "Default factor, x", value = 1, min = 0)),
          column(3, textInput(ns("h_factors"), "Allowed factors, x",
                              placeholder = "1; 10 or 1-10"))
        ),
        fluidRow(
          column(5, textInput(ns("h_solvent"), "Solvent (bring to volume with)",
                              width = "100%")),
          column(3, numericInput(ns("h_start_pct"), "Start with, % of volume",
                                 value = DEFAULT_START_PCT, min = 1, max = 100, step = 5)),
          column(4, selectInput(ns("h_sterilization"), "Sterilization",
                                choices = STERILIZATION_CHOICES, width = "100%"))
        ),
        fluidRow(
          column(6, textInput(ns("h_storage"), "Storage", placeholder = "e.g. 4 \u00b0C, 1 month",
                              width = "100%")),
          column(6, textInput(ns("h_source"), "Source", placeholder = "protocol, paper, kit",
                              width = "100%"))
        ),
        textAreaInput(ns("h_notes"), "Notes", rows = 2, width = "100%"),
        tags$div(class = "d-flex align-items-center gap-3",
          actionButton(ns("save_header"), "Save details", class = "btn-success"),
          uiOutput(ns("header_state"), inline = TRUE)
        ),
        tags$small(class = "text-muted d-block mt-2",
          "Allowed factors: concentrates that can be prepared, as a set (1; 10) or a ",
          "range (1-10, chosen in steps of 0.1); empty = the default factor only. ",
          "Start with: share of the final volume taken as solvent before the pH is ",
          "adjusted and the volume made up.")
      ),

      wellPanel(
        h4("Steps"),
        uiOutput(ns("recipe_warnings")),
        selectInput(ns("step"), label = NULL, choices = character(0),
                    selectize = FALSE, size = 10, width = "100%"),
        fluidRow(class = "g-2",
          column(3, actionButton(ns("step_up"), "Up", icon = icon("arrow-up"), width = "100%")),
          column(3, actionButton(ns("step_down"), "Down", icon = icon("arrow-down"),
                                 width = "100%")),
          column(3, actionButton(ns("step_edit"), "Edit", icon = icon("pen"), width = "100%")),
          column(3, actionButton(ns("step_delete"), "Delete", icon = icon("trash"),
                                 class = "btn-outline-danger", width = "100%"))
        ),
        tags$small(class = "text-muted d-block mt-2",
          "Edit copies the selected step into the form below."),
        hr(),
        h5("Add or change a step"),
        radioButtons(ns("s_type"), label = NULL, choices = RECIPE_ITEM_TYPES,
                     inline = TRUE),

        conditionalPanel(condition = type_is("component"),
          fluidRow(
            column(6, selectizeInput(ns("s_substance"), "Substance", choices = character(0),
                                     options = list(create = TRUE,
                                                    placeholder = "Type or choose"),
                                     width = "100%")),
            column(6, selectizeInput(ns("s_alternatives"), "Alternatives (optional)",
                                     choices = character(0), multiple = TRUE,
                                     options = list(create = TRUE,
                                                    placeholder = "e.g. other hydrates"),
                                     width = "100%"))
          ),
          fluidRow(
            column(4, numericInput(ns("s_conc"), "Concentration", value = NA, min = 0)),
            column(3, selectInput(ns("s_units"), "\u00a0", choices = SOLUTION_CONC_UNITS,
                                  selected = "mM")),
            column(5, radioButtons(ns("s_form"), "Use", choices = COMPONENT_FORMS))
          ),
          fluidRow(
            column(6, textInput(ns("s_solutions"), "Stock solutions (optional)",
                                placeholder = "e.g. 10% w/v", width = "100%")),
            column(6, textInput(ns("s_note"), "Note (optional)",
                                placeholder = "e.g. free acid", width = "100%"))
          ),
          checkboxInput(ns("s_scales"), "Scales with the concentration factor", value = TRUE),
          tags$small(class = "text-muted d-block mb-2",
            "Substance names come from Dry substances, Liquid stocks and other ",
            "recipes (a recipe as a component is a nested recipe). ",
            "Stock solutions are offered besides the powder even when they are not ",
            "in Liquid stocks; separate several with ';'. ",
            "Untick 'Scales' for components that stay at 1x in a concentrate.")
        ),
        conditionalPanel(condition = type_is("ph"),
          fluidRow(
            column(4, textInput(ns("s_ph_targets"), "Target pH",
                                placeholder = "7.4 or 7.2-7.4 or 7.4; 8.0")),
            column(3, numericInput(ns("s_ph_default"), "Default (optional)", value = NA,
                                   min = 0, max = 14, step = 0.1)),
            column(2, numericInput(ns("s_ph_temp"), "At \u00b0C", value = NA)),
            column(3, textInput(ns("s_titrant"), "Titrant", placeholder = "e.g. NaOH"))
          ),
          tags$small(class = "text-muted d-block mb-2",
            "With a set (7.4; 8.0) or a range (7.2-7.4, in steps of 0.1) the value ",
            "is chosen when the buffer is prepared, starting from the default (when ",
            "empty: the first value of a set, the middle of a range).")
        ),
        conditionalPanel(condition = type_is("start"),
          textInput(ns("s_start_note"), "Note (optional)", width = "100%",
                    placeholder = "e.g. and a magnetic stir bar"),
          tags$small(class = "text-muted d-block mb-2",
            "Adds the starting share of the solvent (see 'Start with' in the recipe ",
            "details) at this place, e.g. after weighing a powder into the beaker. ",
            "Without this step the solvent comes first.")
        ),
        conditionalPanel(condition = type_is("qs"),
          textInput(ns("s_qs_note"), "Note (optional)", width = "100%"),
          tags$small(class = "text-muted d-block mb-2",
            "Uses the solvent from the recipe details.")
        ),
        conditionalPanel(condition = type_is("action"),
          textAreaInput(ns("s_action"), "Action or note", rows = 2, width = "100%",
                        placeholder = "e.g. Filter (0.22 \u00b5m); degas before use")
        ),
        fluidRow(class = "g-2",
          column(4, actionButton(ns("insert_step"), "Insert before selected",
                                 icon = icon("plus"), class = "btn-success", width = "100%")),
          column(4, actionButton(ns("append_step"), "Add at the end",
                                 icon = icon("plus"), class = "btn-success", width = "100%")),
          column(4, actionButton(ns("update_step"), "Replace selected",
                                 icon = icon("rotate"), width = "100%"))
        ),
        tags$small(class = "text-muted d-block mt-2",
          "Insert keeps the selected step selected, so components can be added ",
          "one after another before 'Bring to the final volume'.")
      ),

      wellPanel(
        h4("Add to Liquid stocks"),
        uiOutput(ns("stock_choices")),
        fluidRow(
          column(4, textInput(ns("stock_date"), "Date (optional)",
                              value = format(Sys.Date(), "%d.%m.%Y"), width = "100%")),
          column(8, textInput(ns("stock_comments"), "Comments (optional)",
                              placeholder = "e.g. fridge 2, shelf B", width = "100%"))
        ),
        actionButton(ns("to_stocks_btn"), "Add to Liquid stocks",
                     icon = icon("bottle-droplet"), class = "btn-success"),
        tags$small(class = "text-muted d-block mt-2",
          "Records the solution made by this recipe, with the saved recipe details, ",
          "so that other recipes can use it.")
      )
    )
  )
}

#' Recipe header from the values of the details form
header_from_form <- function(input) {
  num <- function(x) if (is.null(x) || length(x) == 0) NA_real_ else as.numeric(x)
  chr <- function(x) trimws(x %||% "")
  recipe_header(chr(input$h_name), chr(input$h_group),
                description = chr(input$h_description),
                volume = num(input$h_volume), volume_units = input$h_volume_units %||% "ml",
                factor = num(input$h_factor), factors = chr(input$h_factors),
                solvent = chr(input$h_solvent), start_pct = num(input$h_start_pct),
                sterilization = input$h_sterilization %||% "",
                storage = chr(input$h_storage), source = chr(input$h_source),
                notes = chr(input$h_notes))
}

#' Same values in two one-row tables (NA equals NA)
same_row <- function(a, b) {
  all(vapply(names(a), function(col) {
    x <- a[[col]]; y <- b[[col]]
    (is.na(x) && is.na(y)) || (!is.na(x) && !is.na(y) && identical(as.character(x), as.character(y)))
  }, logical(1)))
}

#' Step from the values of the step form
item_from_form <- function(input) {
  type <- input$s_type %||% "component"
  num <- function(x) if (is.null(x) || length(x) == 0) NA_real_ else as.numeric(x)
  chr <- function(x) trimws(x %||% "")
  switch(type,
    component = recipe_item("component", chr(input$s_substance),
                            alternatives = paste(trimws(input$s_alternatives %||% character(0)),
                                                 collapse = "; "),
                            conc = num(input$s_conc), units = input$s_units %||% "",
                            form = input$s_form %||% "both",
                            solutions = chr(input$s_solutions),
                            scales = isTRUE(input$s_scales), text = chr(input$s_note)),
    start = recipe_item("start", text = chr(input$s_start_note)),
    ph = recipe_item("ph", ph_targets = chr(input$s_ph_targets),
                     ph_default = num(input$s_ph_default),
                     ph_temp = num(input$s_ph_temp), titrant = chr(input$s_titrant)),
    qs = recipe_item("qs", text = chr(input$s_qs_note)),
    recipe_item("action", text = chr(input$s_action)))
}

recipe_editor_server <- function(id, recipes_db, substances_db, liquid_stocks_db,
                                 data_dir = "data") {
  moduleServer(id, function(input, output, session) {

    # Selections to apply after the next database update (set by handlers
    # that create, rename or delete something)
    pending <- list(group = NULL, recipe = NULL, step = NULL)

    commit <- function(db, msg = NULL) {
      ok <- try(save_buffer_recipes_db(db, data_dir), silent = TRUE)
      if (inherits(ok, "try-error")) {
        showNotification(paste(tr("Could not save buffer recipes file:"),
                               attr(ok, "condition")$message),
                         type = "error", duration = 6)
        return(FALSE)
      }
      recipes_db(sort_buffer_recipes(db))
      if (!is.null(msg)) showNotification(msg, type = "message", duration = 2)
      TRUE
    }
    fail <- function(msg) showNotification(msg, type = "error", duration = 5)

    # ---- Groups -------------------------------------------------------------
    current_group <- reactive({
      groups <- recipes_db()$groups
      g <- input$group
      if (!is.null(g) && g %in% groups) g else if (length(groups) > 0) groups[1] else NULL
    })

    observeEvent(recipes_db()$groups, {
      groups <- recipes_db()$groups
      g <- isolate(input$group)
      if (!is.null(pending$group) && pending$group %in% groups) g <- pending$group
      pending$group <<- NULL
      if (is.null(g) || !g %in% groups) g <- if (length(groups) > 0) groups[1] else character(0)
      updateSelectInput(session, "group", choices = groups, selected = g)
      updateSelectInput(session, "h_group", choices = groups,
                        selected = isolate(input$h_group))
    }, ignoreNULL = FALSE)

    observeEvent(input$create_group, {
      res <- add_recipe_group(recipes_db(), input$group_name)
      if (!is.null(res$error)) return(fail(res$error))
      name <- trimws(input$group_name)
      pending$group <<- name
      if (commit(res$db, tr("Group '{name}' created.", name = name))) {
        updateTextInput(session, "group_name", value = "")
      }
    })

    observeEvent(input$rename_group, {
      g <- current_group()
      if (is.null(g)) return(fail(tr("No group to rename.")))
      res <- rename_recipe_group(recipes_db(), g, input$group_name)
      if (!is.null(res$error)) return(fail(res$error))
      new <- trimws(input$group_name)
      pending$group <<- new
      if (commit(res$db, tr("Group renamed to '{name}'.", name = new))) {
        updateTextInput(session, "group_name", value = "")
        updateSelectInput(session, "h_group", selected = new)
      }
    })

    observeEvent(input$delete_group, {
      g <- current_group()
      if (is.null(g)) return()
      n <- sum(recipes_db()$recipes$group == g)
      showModal(modalDialog(
        title = tr("Delete recipe group"),
        if (n > 0) tr("Delete group '{name}' and its {n} recipe(s)? This cannot be undone.",
                      name = g, n = n)
        else tr("Delete group '{name}'? This cannot be undone.", name = g),
        footer = tagList(modalButton(tr("Cancel")),
                         actionButton(session$ns("confirm_delete_group"), tr("Delete"),
                                      class = "btn-danger")),
        easyClose = TRUE))
    })

    observeEvent(input$confirm_delete_group, {
      removeModal()
      g <- current_group()
      if (is.null(g)) return()
      commit(delete_recipe_group(recipes_db(), g)$db, tr("Group '{name}' deleted.", name = g))
    })

    # ---- Recipes of the selected group --------------------------------------
    group_recipes <- reactive({
      g <- current_group()
      if (is.null(g)) character(0) else recipe_names(recipes_db(), g)
    })

    observeEvent(group_recipes(), {
      choices <- group_recipes()
      r <- isolate(input$recipe)
      # A recipe to select after a change: kept until its group is shown
      # (the group selector may update a moment later)
      p <- pending$recipe
      if (!is.null(p) && p %in% choices) {
        r <- p
        pending$recipe <<- NULL
      } else if (!is.null(p) && !p %in% isolate(recipes_db())$recipes$recipe) {
        pending$recipe <<- NULL
      }
      if (is.null(r) || !r %in% choices) r <- if (length(choices) > 0) choices[1] else character(0)
      updateSelectInput(session, "recipe", choices = choices, selected = r)
    }, ignoreNULL = FALSE)

    current_recipe <- reactive({
      r <- input$recipe
      if (!is.null(r) && length(r) == 1 && r %in% recipes_db()$recipes$recipe) r else NULL
    })

    output$no_recipe <- renderUI({
      if (!is.null(current_recipe())) return(NULL)
      tags$div(class = "alert alert-info",
        if (length(recipes_db()$groups) == 0) tr("Create a group, then add recipes to it.")
        else tr("Select a recipe, or type a name and press New."))
    })
    observe(shinyjs::toggle("recipe_panel", condition = !is.null(current_recipe())))

    observeEvent(input$new_recipe, {
      g <- current_group()
      if (is.null(g)) return(fail(tr("Create a group first.")))
      name <- trimws(input$recipe_name %||% "")
      res <- add_recipe(recipes_db(), recipe_header(name, g))
      if (!is.null(res$error)) return(fail(res$error))
      res$db <- set_recipe_items(res$db, name, recipe_item("qs"))
      pending$recipe <<- name
      if (commit(res$db, tr("Recipe '{name}' created.", name = name))) {
        updateTextInput(session, "recipe_name", value = "")
      }
    })

    observeEvent(input$clone_recipe, {
      r <- current_recipe()
      if (is.null(r)) return(fail(tr("Select a recipe to clone.")))
      name <- trimws(input$recipe_name %||% "")
      if (!nzchar(name)) name <- paste(r, tr("copy"))
      res <- clone_recipe(recipes_db(), r, name)
      if (!is.null(res$error)) return(fail(res$error))
      pending$recipe <<- name
      if (commit(res$db, tr("Recipe '{name}' copied to '{copy}'.", name = r, copy = name))) {
        updateTextInput(session, "recipe_name", value = "")
      }
    })

    observeEvent(input$delete_recipe, {
      r <- current_recipe()
      if (is.null(r)) return()
      users <- unique(recipes_db()$items$recipe[recipes_db()$items$type == "component" &
                                                  recipes_db()$items$substance == r])
      showModal(modalDialog(
        title = tr("Delete recipe"),
        tr("Delete recipe '{name}'? This cannot be undone.", name = r),
        if (length(users) > 0) tags$p(class = "text-danger mt-2",
          tr("It is used as a component of: {names}.", names = paste(users, collapse = ", "))),
        footer = tagList(modalButton(tr("Cancel")),
                         actionButton(session$ns("confirm_delete_recipe"), tr("Delete"),
                                      class = "btn-danger")),
        easyClose = TRUE))
    })

    observeEvent(input$confirm_delete_recipe, {
      removeModal()
      r <- current_recipe()
      if (is.null(r)) return()
      commit(delete_recipe(recipes_db(), r)$db, tr("Recipe '{name}' deleted.", name = r))
    })

    # ---- Recipe details -----------------------------------------------------
    saved_header <- reactive({
      r <- current_recipe()
      if (is.null(r)) NULL else get_recipe_header(recipes_db(), r)
    })

    fill_header <- function(h) {
      updateTextInput(session, "h_name", value = h$recipe)
      updateSelectInput(session, "h_group", choices = recipes_db()$groups, selected = h$group)
      updateTextInput(session, "h_description", value = h$description)
      updateNumericInput(session, "h_volume", value = h$volume)
      updateSelectInput(session, "h_volume_units", selected = h$volume_units)
      updateNumericInput(session, "h_factor", value = h$factor)
      updateTextInput(session, "h_factors", value = h$factors)
      updateTextInput(session, "h_solvent", value = h$solvent)
      updateNumericInput(session, "h_start_pct", value = h$start_pct)
      updateSelectInput(session, "h_sterilization", selected = h$sterilization)
      updateTextInput(session, "h_storage", value = h$storage)
      updateTextInput(session, "h_source", value = h$source)
      updateTextAreaInput(session, "h_notes", value = h$notes)
    }

    # The form is filled when another recipe is selected (not when the
    # database changes, so unsaved edits survive step changes)
    observeEvent(current_recipe(), {
      h <- saved_header()
      if (!is.null(h)) fill_header(h)
    })

    header_changed <- reactive({
      h <- saved_header()
      req(h, !is.null(input$h_name))
      !same_row(header_from_form(input), h)
    })

    output$header_state <- renderUI({
      if (isTRUE(header_changed())) {
        tags$span(class = "text-warning fw-bold", icon("circle-exclamation"),
                  tr("Unsaved changes"))
      } else {
        tags$span(class = "text-muted", icon("check"), tr("Saved"))
      }
    })

    observeEvent(input$save_header, {
      r <- current_recipe()
      if (is.null(r)) return()
      h <- header_from_form(input)
      res <- update_recipe_header(recipes_db(), r, h)
      if (!is.null(res$error)) return(fail(res$error))
      pending$group <<- h$group
      pending$recipe <<- h$recipe
      commit(res$db, tr("Recipe details saved."))
    })

    # ---- Steps --------------------------------------------------------------
    items <- reactive({
      r <- current_recipe()
      if (is.null(r)) empty_recipe_items_df() else get_recipe_items(recipes_db(), r)
    })

    selected_step <- reactive({
      s <- suppressWarnings(as.integer(input$step))
      if (length(s) == 1 && !is.na(s) && s >= 1 && s <= nrow(items())) s else NA_integer_
    })

    observeEvent(list(items(), current_language()), {
      it <- items()
      n <- nrow(it)
      labels <- vapply(seq_len(n), function(i) paste0(i, ". ", recipe_item_label(it[i, ])),
                       character(1))
      s <- pending$step %||% isolate(selected_step())
      pending$step <<- NULL
      if (length(s) == 0 || is.na(s) || s > n) s <- n
      updateSelectInput(session, "step", choices = setNames(as.character(seq_len(n)), labels),
                        selected = if (n > 0) as.character(max(s, 1)) else character(0))
    }, ignoreNULL = FALSE)

    output$recipe_warnings <- renderUI({
      r <- current_recipe()
      req(r)
      w <- buffer_recipe_warnings(recipes_db(), r)
      if (length(w) == 0) return(NULL)
      tags$div(class = "alert alert-warning py-2 small",
               tags$ul(class = "mb-0", lapply(w, tags$li)))
    })

    # Substance choices: dry substances, liquid stocks, other recipes
    substance_choices <- reactive({
      subs <- c(substances_db()$all$substance,
                get_liquid_stock_substances(liquid_stocks_db()),
                setdiff(recipes_db()$recipes$recipe, current_recipe()))
      subs <- unique(subs[!is.na(subs) & nzchar(subs)])
      subs[order(tolower(subs))]
    })

    # Update the choices keeping the selection (also names typed by hand)
    set_substances <- function(substance, alternatives) {
      subs <- substance_choices()
      updateSelectizeInput(session, "s_substance",
                           choices = unique(c(subs, substance[nzchar(substance)])),
                           selected = substance)
      updateSelectizeInput(session, "s_alternatives",
                           choices = unique(c(subs, alternatives)), selected = alternatives)
    }

    observe({
      substance_choices()
      set_substances(isolate(input$s_substance) %||% "",
                     isolate(input$s_alternatives) %||% character(0))
    })

    save_items <- function(new_items, step = NULL, msg = NULL) {
      r <- current_recipe()
      req(r)
      pending$step <<- step
      commit(set_recipe_items(recipes_db(), r, new_items), msg)
    }

    observeEvent(input$step_up, {
      s <- selected_step()
      if (is.na(s) || s <= 1) return()
      save_items(move_recipe_item(items(), s, -1), step = s - 1)
    })

    observeEvent(input$step_down, {
      s <- selected_step()
      if (is.na(s) || s >= nrow(items())) return()
      save_items(move_recipe_item(items(), s, 1), step = s + 1)
    })

    observeEvent(input$step_delete, {
      s <- selected_step()
      if (is.na(s)) return(fail(tr("Select a step.")))
      save_items(delete_recipe_item(items(), s), step = max(s - 1, 1), msg = tr("Step deleted."))
    })

    # Insert before the selected step (at the end when none is selected);
    # the selected step stays selected
    observeEvent(input$insert_step, {
      req(current_recipe())
      s <- selected_step()
      res <- insert_recipe_item(items(), item_from_form(input),
                                after = if (is.na(s)) NULL else s - 1)
      if (!is.null(res$error)) return(fail(res$error))
      save_items(res$items, step = if (is.na(s)) nrow(res$items) else s + 1,
                 msg = tr("Step added."))
    })

    observeEvent(input$append_step, {
      req(current_recipe())
      res <- insert_recipe_item(items(), item_from_form(input))
      if (!is.null(res$error)) return(fail(res$error))
      save_items(res$items, step = nrow(res$items), msg = tr("Step added."))
    })

    observeEvent(input$update_step, {
      s <- selected_step()
      if (is.na(s)) return(fail(tr("Select a step.")))
      res <- update_recipe_item(items(), s, item_from_form(input))
      if (!is.null(res$error)) return(fail(res$error))
      save_items(res$items, step = s, msg = tr("Step replaced."))
    })

    # ---- Add the solution to Liquid stocks -------------------------------------
    # The pH of the solution is that of its last pH step
    stock_ph_spec <- reactive({
      targets <- tail(items()$ph_targets[items()$type == "ph"], 1)
      if (length(targets) == 0) NULL else parse_ph_targets(targets)
    })
    stock_ph_default <- reactive(tail(items()$ph_default[items()$type == "ph"], 1))

    # Inputs have ids of their own for every recipe (see id_part())
    stock_id <- function(what) paste0("stock_", what, "_", id_part(current_recipe()))

    output$stock_choices <- renderUI({
      h <- saved_header()
      req(h)
      ph <- stock_ph_spec()
      forms <- recipe_stock_forms(recipes_db(), h$recipe, h$factor)
      kept <- function(what, spec, default) {
        v <- suppressWarnings(as.numeric(isolate(input[[stock_id(what)]])))
        if (is.null(spec$error) && spec_allows(spec, v)) v else default
      }
      factors <- recipe_factors(h)
      tagList(
        fluidRow(
          column(4, spec_value_input(session$ns(stock_id("factor")), tr("Concentration factor"), factors,
                                     kept("factor", factors, h$factor), "x")),
          if (!is.null(ph)) {
            column(4, spec_value_input(session$ns(stock_id("ph")), "pH", ph,
              kept("ph", ph, if (is.null(ph$error)) default_ph(ph, stock_ph_default()) else NA)))
          },
          column(4, tags$p(tags$strong(paste0(tr("Solvent"), ":")), h$solvent))
        ),
        if (length(forms) > 1) {
          s <- forms$substance
          radioButtons(session$ns(stock_id("form")), tr("Record as"),
            choices = setNames(c("substance", "recipe"), c(
              tr("stock of {name} (concentration in {unit})", name = s$substance, unit = s$units),
              tr("{name} (concentration in {unit})", name = h$recipe, unit = "x"))),
            selected = isolate(input[[stock_id("form")]]) %||% "substance")
        })
    })

    observeEvent(input$to_stocks_btn, {
      h <- saved_header()
      if (is.null(h)) return(fail(tr("Select a recipe.")))
      # A single allowed value has no input; others must stay within the recipe
      chosen <- function(what, spec, name, suffix = "") {
        if (!is.null(spec$error)) return(list(error = spec$error))
        if (spec$kind == "value") return(list(value = spec$values))
        v <- suppressWarnings(as.numeric(input[[stock_id(what)]]))
        if (!spec_allows(spec, v)) {
          return(list(error = tr(paste(name, "must be {values}."),
                                values = describe_spec(spec, suffix))))
        }
        list(value = v)
      }
      f <- chosen("factor", recipe_factors(h), "Factor", "x")
      ph <- if (is.null(stock_ph_spec())) list(value = NA_real_) else
        chosen("ph", stock_ph_spec(), "pH")
      err <- f$error %||% ph$error
      if (!is.null(err)) return(fail(err))

      forms <- recipe_stock_forms(recipes_db(), h$recipe, f$value)
      s <- forms[[input[[stock_id("form")]] %||% ""]] %||% forms[[1]]
      res <- add_liquid_stock(liquid_stocks_db()$data, s$substance, s$conc, s$units,
                              solvent = h$solvent, pH = ph$value, date = input$stock_date,
                              comments = input$stock_comments)
      if (!is.null(res$error)) return(fail(res$error))
      new_db <- list(data = res$data, sheet_name = LIQUID_STOCKS_SHEET)
      saved <- try(save_liquid_stocks_db(new_db, data_dir), silent = TRUE)
      if (inherits(saved, "try-error")) {
        return(fail(paste(tr("Could not save liquid stocks file:"), attr(saved, "condition")$message)))
      }
      liquid_stocks_db(new_db)
      updateTextInput(session, "stock_comments", value = "")
      showNotification(tr("{name} added to Liquid stocks.",
                          name = paste0(s$substance, ", ", format_value_unit(s$conc, s$units))), type = "message", duration = 3)
    })

    # Edit: copy the selected step into the form
    observeEvent(input$step_edit, {
      s <- selected_step()
      if (is.na(s)) return(fail(tr("Select a step.")))
      it <- items()[s, ]
      updateRadioButtons(session, "s_type", selected = it$type)
      if (it$type == "component") {
        set_substances(it$substance, split_alternatives(it$alternatives))
        updateNumericInput(session, "s_conc", value = it$conc)
        updateSelectInput(session, "s_units", selected = it$units)
        updateRadioButtons(session, "s_form", selected = it$form)
        updateTextInput(session, "s_solutions", value = it$solutions)
        updateCheckboxInput(session, "s_scales", value = isTRUE(it$scales))
        updateTextInput(session, "s_note", value = it$text)
      } else if (it$type == "ph") {
        updateTextInput(session, "s_ph_targets", value = it$ph_targets)
        updateNumericInput(session, "s_ph_default", value = it$ph_default)
        updateNumericInput(session, "s_ph_temp", value = it$ph_temp)
        updateTextInput(session, "s_titrant", value = it$titrant)
      } else if (it$type == "start") {
        updateTextInput(session, "s_start_note", value = it$text)
      } else if (it$type == "qs") {
        updateTextInput(session, "s_qs_note", value = it$text)
      } else {
        updateTextAreaInput(session, "s_action", value = it$text)
      }
    })
  })
}
