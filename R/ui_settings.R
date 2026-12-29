# ==============================================================================
# ui_settings.R
# User settings kept between sessions (data/private/settings.json, next to the
# export folder): default input values of every calculation tab and whether
# the Volume Precision dialog is shown on the first use of a tab.
#
# Defaults are used as the initial field values when the app (page) opens and
# by the Clear button of each tab. The "Settings" tab edits and saves them.
# Each tab with a Volume Precision panel has its own dialog switch
# (ask_precision). Settings file helpers (load_app_settings / save_app_settings) are in
# export_folder.R.
# ==============================================================================

# Precision fields shared by the tabs with a Volume Precision panel.
# pipette_group "" = the first group of the Pipettes database.
PRECISION_SETTING_FIELDS <- list(
  list(id = "ask_precision", label = "Ask for volume precision on the first use of this tab",
       type = "check", default = TRUE),
  list(id = "precision_mode", label = "Volume precision mode", type = "choice",
       choices = c("Pipette-based" = "pipette", "Manual" = "manual"),
       default = "pipette"),
  list(id = "pipette_group", label = "Pipette group", type = "pipette_group",
       default = ""),
  list(id = "show_pipettes", label = "Show pipette in instruction", type = "check",
       default = FALSE),
  list(id = "stock_precision", label = "Stock volume, significant figures",
       type = "num", min = 1, max = 10, step = 1, default = 3),
  list(id = "diluent_precision", label = "Diluent volume, significant figures",
       type = "num", min = 1, max = 10, step = 1, default = 3)
)

# Input fields of each calculation tab that have a configurable default.
# `id` is the input id inside the tab's module.
SETTINGS_TABS <- list(
  single = list(
    title = "Single Dilution", precision = TRUE,
    fields = list(
      list(id = "stock_val", label = "Stock concentration", type = "num", min = 0, step = 0.1, default = 1),
      list(id = "stock_unit", label = "Stock unit", type = "conc_unit", default = "mg/ml"),
      list(id = "target_val", label = "Target concentration", type = "text", default = "10"),
      list(id = "target_unit", label = "Target unit", type = "conc_unit", default = "\u00b5g/ml"),
      list(id = "final_vol", label = "Final volume", type = "text", default = "10"),
      list(id = "final_vol_unit", label = "Volume unit", type = "vol_unit", default = "ml"),
      list(id = "diluent", label = "Diluent", type = "text", default = "PBS"),
      list(id = "use_approx", label = paste0("Use approximation when DF > ", APPROX_DF_THRESHOLD),
           type = "check", default = TRUE)
    )
  ),
  multi = list(
    title = "Multi-Step Planner", precision = TRUE,
    fields = list(
      list(id = "stock_val", label = "Stock concentration", type = "num", min = 0, step = 0.1, default = 10),
      list(id = "stock_unit", label = "Stock unit", type = "conc_unit", default = "mg/ml"),
      list(id = "target_val", label = "Target concentration", type = "text", default = "1"),
      list(id = "target_unit", label = "Target unit", type = "conc_unit", default = "ng/ml"),
      list(id = "final_vol", label = "Final volume", type = "text", default = "10"),
      list(id = "final_vol_unit", label = "Volume unit", type = "vol_unit", default = "ml"),
      list(id = "diluent", label = "Diluent", type = "text", default = "PBS"),
      list(id = "n_steps", label = "Number of steps", type = "select",
           choices = STEP_COUNT_CHOICES, default = "auto"),
      list(id = "max_df", label = "Max DF per step", type = "num", min = 2, max = 10000, step = 10, default = 500),
      list(id = "min_pipette", label = "Min pipetting volume (\u00b5l), manual precision mode",
           type = "num", min = 0.1, max = 10, step = 0.1, default = 0.5),
      list(id = "intermediate_vol", label = "Preferred intermediate volume (\u00b5l)",
           type = "num", min = 50, max = 50000, step = 50, default = 500)
    )
  ),
  mw = list(
    title = "MW-Based Preparation", precision = TRUE,
    fields = list(
      list(id = "stock_val", label = "Stock concentration", type = "num", min = 0, step = 0.1, default = 1),
      list(id = "stock_unit", label = "Stock unit", type = "conc_unit", default = "mg/ml"),
      list(id = "target_val", label = "Target concentration", type = "text", default = "600"),
      list(id = "target_unit", label = "Target unit", type = "conc_unit", default = "nM"),
      list(id = "final_vol", label = "Final volume", type = "text", default = "100"),
      list(id = "final_vol_unit", label = "Volume unit", type = "vol_unit", default = "\u00b5l"),
      list(id = "diluent", label = "Diluent", type = "text", default = "PBS")
    )
  ),
  dry = list(
    title = "Dry Substance", precision = FALSE,
    fields = list(
      list(id = "target_val", label = "Target concentration", type = "text", default = "100"),
      list(id = "target_unit", label = "Target unit", type = "conc_unit", default = "mM"),
      list(id = "final_vol", label = "Final volume", type = "text", default = "10"),
      list(id = "final_vol_unit", label = "Volume unit", type = "vol_unit", default = "ml"),
      list(id = "solvent", label = "Solvent", type = "text", default = "Water")
    )
  ),
  series = list(
    title = "Dilution Series", precision = TRUE,
    fields = list(
      list(id = "series_mode", label = "Series mode", type = "choice",
           choices = c("Fixed dilution factor" = "factor", "Target concentrations" = "targets"),
           default = "factor"),
      list(id = "factor", label = "Dilution factor", type = "num", min = 1, step = 0.5, default = 2),
      list(id = "n_dilutions", label = "Number of dilutions", type = "num", min = 1, step = 1, default = 3),
      list(id = "remain_vol", label = "Remaining volume", type = "num", min = 0, default = 2),
      list(id = "remain_vol_unit", label = "Remaining volume unit", type = "vol_unit", default = "ml"),
      list(id = "min_vol", label = "Minimum remaining volume", type = "num", min = 0, default = 1),
      list(id = "min_vol_unit", label = "Minimum remaining volume unit", type = "vol_unit", default = "ml"),
      list(id = "ignore_insufficient", label = "Ignore insufficient stock volume",
           type = "check", default = FALSE)
    )
  )
)

#' All setting fields of a tab (its own fields, then the precision fields)
settings_tab_fields <- function(tab) {
  spec <- SETTINGS_TABS[[tab]]
  if (isTRUE(spec$precision)) c(spec$fields, PRECISION_SETTING_FIELDS) else spec$fields
}

#' Choices of a field (units are taken from unit_conversion.R)
settings_field_choices <- function(field) {
  switch(field$type,
         conc_unit = ALL_CONC_UNITS,
         vol_unit  = VOLUME_UNITS,
         choice    = ,
         select    = field$choices,
         NULL)
}

#' Clean one stored value; NULL if it is not valid for the field
settings_clean_value <- function(field, value) {
  if (is.null(value) || length(value) != 1) return(NULL)
  switch(field$type,
    num = {
      v <- suppressWarnings(as.numeric(value))
      if (is.na(v)) return(NULL)
      if (!is.null(field$min) && v < field$min) return(NULL)
      if (!is.null(field$max) && v > field$max) return(NULL)
      v
    },
    check = if (is.logical(value) && !is.na(value)) value else NULL,
    text = , pipette_group = if (is.character(value) && !is.na(value)) value else NULL,
    conc_unit = , vol_unit = , choice = , select = {
      v <- as.character(value)
      if (v %in% settings_field_choices(field)) v else NULL
    },
    NULL)
}

#' Factory defaults of a tab (named list)
factory_tab_defaults <- function(tab) {
  fields <- settings_tab_fields(tab)
  setNames(lapply(fields, `[[`, "default"), vapply(fields, `[[`, "", "id"))
}

#' Defaults of a tab: saved values where valid, factory values otherwise
#' @param settings the list from load_app_settings()
tab_defaults <- function(settings, tab) {
  saved <- settings$tab_defaults[[tab]]
  out <- factory_tab_defaults(tab)
  if (!is.list(saved)) return(out)
  for (f in settings_tab_fields(tab)) {
    v <- settings_clean_value(f, saved[[f$id]])
    if (!is.null(v)) out[[f$id]] <- v
  }
  out
}

#' Whether the Volume Precision dialog is shown on the first use of a tab
ask_precision_setting <- function(settings, tab) {
  !identical(tab_defaults(settings, tab)$ask_precision, FALSE)
}

#' Save tab defaults (with the precision-dialog switch of each tab); other
#' settings (such as the export folder) are kept
save_user_defaults <- function(defaults, data_dir = "data") {
  s <- load_app_settings(data_dir)
  s$tab_defaults <- lapply(setNames(names(SETTINGS_TABS), names(SETTINGS_TABS)),
                           function(tab) tab_defaults(list(tab_defaults = defaults), tab))
  save_app_settings(s, data_dir)
}

#' Set the inputs of a tab to `defaults` (used by the Clear buttons).
#' Only the fields in `ids` are updated (default: all non-precision fields).
apply_tab_defaults <- function(session, tab, defaults,
                               ids = vapply(SETTINGS_TABS[[tab]]$fields, `[[`, "", "id")) {
  for (f in settings_tab_fields(tab)) {
    if (!f$id %in% ids) next
    v <- defaults[[f$id]]
    switch(f$type,
      num   = updateNumericInput(session, f$id, value = v),
      text  = updateTextInput(session, f$id, value = v),
      check = updateCheckboxInput(session, f$id, value = v),
      conc_unit = , vol_unit = , select = updateSelectInput(session, f$id, selected = v),
      choice = updateRadioButtons(session, f$id, selected = v))
  }
  invisible(NULL)
}

# ==============================================================================
# Settings tab
# ==============================================================================

#' One input of the Settings form
settings_field_input <- function(input_id, field, value) {
  switch(field$type,
    num   = numericInput(input_id, field$label, value = value,
                         min = field$min %||% NA, max = field$max %||% NA,
                         step = field$step %||% NA),
    text  = textInput(input_id, field$label, value = value),
    check = checkboxInput(input_id, field$label, value = value),
    conc_unit = , vol_unit = , select = selectInput(input_id, field$label,
                                                    choices = settings_field_choices(field),
                                                    selected = value),
    choice = radioButtons(input_id, field$label, choices = field$choices,
                          selected = value, inline = TRUE),
    pipette_group = selectInput(input_id, field$label,
                                choices = c("First group" = "", if (nzchar(value)) value),
                                selected = value))
}

settings_input_id <- function(tab, field_id) paste0(tab, "__", field_id)

settings_ui <- function(id, settings = list()) {
  ns <- NS(id)

  tab_panel <- function(tab) {
    spec <- SETTINGS_TABS[[tab]]
    defs <- tab_defaults(settings, tab)
    one <- function(f) settings_field_input(ns(settings_input_id(tab, f$id)), f, defs[[f$id]])
    # A value followed by its unit goes on one row, as in the calculation tabs
    field_inputs <- function(fields) {
      out <- list()
      i <- 1
      while (i <= length(fields)) {
        f <- fields[[i]]
        nxt <- if (i < length(fields)) fields[[i + 1]] else NULL
        if (!is.null(nxt) && nxt$type %in% c("conc_unit", "vol_unit") &&
            !f$type %in% c("conc_unit", "vol_unit", "check", "choice")) {
          nxt$label <- "\u00a0"   # the unit needs no label of its own here
          out[[length(out) + 1]] <- fluidRow(column(9, one(f)), column(3, one(nxt)))
          i <- i + 2
        } else {
          out[[length(out) + 1]] <- one(f)
          i <- i + 1
        }
      }
      out
    }
    tabPanel(spec$title,
      inline_radio_gap(ns(settings_input_id(tab, "precision_mode"))),
      inline_radio_gap(ns(settings_input_id(tab, "series_mode"))),
      fluidRow(class = "mt-3",
        column(6, h5("Input fields"), field_inputs(spec$fields)),
        if (isTRUE(spec$precision)) {
          column(6, h5("Volume precision"),
                 tags$small(class = "text-muted d-block mb-2",
                   "The panel starts with these values; the dialog, when switched on, ",
                   "is filled in with them too."),
                 field_inputs(PRECISION_SETTING_FIELDS))
        }
      )
    )
  }

  fluidRow(
    column(10, offset = 1,
      wellPanel(
        h4("Default values"),
        tags$small(class = "text-muted d-block mb-2",
          "Fields of each tab start with these values when the app opens, and the ",
          "Clear button of a tab restores them. Settings are kept between sessions."),
        do.call(tabsetPanel, c(list(id = ns("settings_tabs")),
                               lapply(names(SETTINGS_TABS), tab_panel))),
        hr(),
        fluidRow(
          column(3, actionButton(ns("save_btn"), "Save settings",
                                 class = "btn-success", width = "100%")),
          column(3, actionButton(ns("factory_btn"), "Restore factory defaults",
                                 class = "btn-default", width = "100%"))
        ),
        uiOutput(ns("status"))
      )
    )
  )
}

#' @param app_settings reactiveVal holding load_app_settings(); updated on save
settings_server <- function(id, app_settings, pipettes_db, data_dir = "data") {
  moduleServer(id, function(input, output, session) {
    status <- reactiveVal(NULL)   # function() making the message, in the language in use

    # Pipette group lists follow the Pipettes database
    observe({
      groups <- pipettes_db()$groups
      for (tab in names(SETTINGS_TABS)) {
        if (!isTRUE(SETTINGS_TABS[[tab]]$precision)) next
        iid <- settings_input_id(tab, "pipette_group")
        current <- isolate(input[[iid]]) %||%
          tab_defaults(isolate(app_settings()), tab)$pipette_group
        choices <- c(tr_choices(c("First group" = "")), groups)
        if (nzchar(current) && !current %in% groups) {
          choices <- c(choices, setNames(current, paste0(current, " (", tr("not found"), ")")))
        }
        updateSelectInput(session, iid, choices = choices, selected = current)
      }
    })

    # Values of the form, cleaned (invalid entries fall back to the factory value)
    form_defaults <- function() {
      lapply(setNames(names(SETTINGS_TABS), names(SETTINGS_TABS)), function(tab) {
        vals <- lapply(settings_tab_fields(tab), function(f) input[[settings_input_id(tab, f$id)]])
        names(vals) <- vapply(settings_tab_fields(tab), `[[`, "", "id")
        tab_defaults(list(tab_defaults = setNames(list(vals), tab)), tab)
      })
    }

    observeEvent(input$save_btn, {
      defs <- form_defaults()
      res <- tryCatch({
        save_user_defaults(defs, data_dir)
        NULL
      }, error = function(e) conditionMessage(e))
      if (is.null(res)) {
        app_settings(load_app_settings(data_dir))
        status(function() tags$div(class = "alert alert-success py-2 mt-3 small",
          tr(paste("Settings saved. The Clear button of each tab now restores the new values;",
                   "volume precision defaults apply the next time the app is opened."))))
      } else {
        status(function() tags$div(class = "alert alert-danger py-2 mt-3 small",
                                   paste(tr("Settings could not be saved:"), res)))
      }
    })

    observeEvent(input$factory_btn, {
      for (tab in names(SETTINGS_TABS)) {
        defs <- factory_tab_defaults(tab)
        for (f in settings_tab_fields(tab)) {
          iid <- settings_input_id(tab, f$id)
          v <- defs[[f$id]]
          switch(f$type,
            num   = updateNumericInput(session, iid, value = v),
            text  = updateTextInput(session, iid, value = v),
            check = updateCheckboxInput(session, iid, value = v),
            conc_unit = , vol_unit = , select = , pipette_group = updateSelectInput(session, iid, selected = v),
            choice = updateRadioButtons(session, iid, selected = v))
        }
      }
      status(function() tags$div(class = "alert alert-info py-2 mt-3 small",
        tr("Factory defaults restored in the form. Press Save settings to keep them.")))
    })

    output$status <- renderUI(if (!is.null(status())) status()())

    # for tests
    invisible(list(form_defaults = form_defaults))
  })
}
