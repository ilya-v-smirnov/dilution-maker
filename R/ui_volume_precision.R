# ==============================================================================
# ui_volume_precision.R
# Shared "Volume Precision" panel for Single Dilution, Multi-Step Planner,
# MW-Based Preparation and Dilution Series. Two modes:
#   - Pipette-based (default): volumes rounded to the increment of the
#     best-matching enabled pipette of the selected pipette group
#     (Databases -> Pipettes); each tab keeps its own group choice for the
#     session (the group set in Settings, else the first group)
#   - Manual: significant figures for stock and diluent volumes
# Only displayed volumes are rounded; calculations stay exact.
# The first time the user touches any control of a tab in a session (field,
# list, checkbox, button), that action is blocked and a dialog asks for the
# mode (and the pipette group or significant figures) instead, so the choice
# is never left at the default by accident. The dialog is filled in with the
# tab's settings from the Settings tab, and can be switched off there for each
# tab separately; the panel then starts with those settings.
# ==============================================================================

# Client side of the precision dialog (included once per page). Until the
# precision of a tab is chosen (its panel has class "precision-chosen"), the
# first interaction with a control anywhere in that tab is cancelled and
# reported to the server, which shows the dialog.
PRECISION_DIALOG_JS <- "
(function() {
  var CONTROLS = 'input, select, textarea, button, label, a.btn, .selectize-control, .irs';
  function precisionPanel(el) {
    var pane = el.closest('.tab-pane');
    while (pane) {
      var panel = pane.querySelector('[data-precision-input]');
      if (panel) return panel;
      pane = pane.parentElement ? pane.parentElement.closest('.tab-pane') : null;
    }
    return null;
  }
  function intercept(e) {
    if (!e.isTrusted || !e.target.closest || !e.target.closest(CONTROLS)) return;
    var panel = precisionPanel(e.target);
    if (!panel || panel.classList.contains('precision-chosen')) return;
    if (e.type !== 'focusin') {
      e.preventDefault();
      e.stopImmediatePropagation();
    }
    if (e.type === 'focusin' && e.target.blur) e.target.blur();
    if (window.Shiny && Shiny.setInputValue) {
      Shiny.setInputValue(panel.getAttribute('data-precision-input'), Date.now(),
                          {priority: 'event'});
    }
  }
  ['pointerdown', 'mousedown', 'click', 'keydown', 'focusin'].forEach(function(type) {
    document.addEventListener(type, intercept, true);
  });
})();
"

#' Style tag widening the gap between the options of an inline radioButtons.
#' The gap is put after each option (not before), so options that wrap onto
#' the next line in a narrow window stay aligned on the left.
inline_radio_gap <- function(input_id, gap = "1.5rem") {
  tags$style(HTML(paste0(
    "#", input_id, " .radio-inline:not(:last-child) { margin-right: ", gap, "; }\n",
    "#", input_id, " .radio-inline + .radio-inline { margin-left: 0; }")))
}

#' Volume Precision panel (call inside a module UI)
#' @param defaults tab defaults (see tab_defaults() in ui_settings.R): the
#'   initial precision_mode, show_pipettes, stock_precision, diluent_precision
#' @param ask FALSE = no dialog: the panel starts as already chosen
volume_precision_ui <- function(ns, panel_id = "precision_panel",
                                defaults = NULL, ask = TRUE) {
  mode_is <- function(m) paste0("input['", ns("precision_mode"), "'] == '", m, "'")
  d <- function(key, factory) {
    v <- defaults[[key]]
    if (is.null(v)) factory else v
  }

  wellPanel(id = ns(panel_id),
    class = if (!isTRUE(ask)) "precision-chosen",
    `data-precision-input` = ns("precision_interaction"),
    singleton(tags$head(tags$script(HTML(PRECISION_DIALOG_JS)))),
    h4("Volume Precision"),
    # extra horizontal gap between the two inline mode options
    inline_radio_gap(ns("precision_mode")),
    radioButtons(ns("precision_mode"), label = NULL,
                 choices = c("Pipette-based" = "pipette", "Manual" = "manual"),
                 selected = d("precision_mode", "pipette"), inline = TRUE),
    conditionalPanel(
      condition = mode_is("pipette"),
      tags$small(class = "text-muted",
        "Volumes are rounded to the increment of the best-matching enabled pipette ",
        "(Databases \u2192 Pipettes)."),
      radioButtons(ns("pipette_group"), "Pipette group",
                   choices = character(0), selected = character(0)),
      uiOutput(ns("enabled_pipettes_info")),
      checkboxInput(ns("show_pipettes"), "Show pipette in instruction",
                    value = d("show_pipettes", FALSE))
    ),
    conditionalPanel(
      condition = mode_is("manual"),
      tags$small(class = "text-muted",
                 "Significant figures used to round stock and diluent volumes."),
      br(), br(),
      fluidRow(
        column(6, numericInput(ns("stock_precision"), "Stock volume",
                               value = d("stock_precision", 3), min = 1, max = 10, step = 1)),
        column(6, numericInput(ns("diluent_precision"), "Diluent volume",
                               value = d("diluent_precision", 3), min = 1, max = 10, step = 1))
      )
    )
  )
}

#' Modal asking for the volume precision the first time the user interacts
#' with a tab in a session. It is filled in with the tab's current settings
#' (from the Settings tab at start); the user accepts them or changes them.
#' @param mode,group preselected mode and pipette group (NULL = none)
volume_precision_dialog <- function(ns, tab_title, groups, stock_sig = 3, diluent_sig = 3,
                                    mode = NULL, group = NULL) {
  mode_is <- function(m) paste0("input['", ns("dlg_mode"), "'] == '", m, "'")
  modalDialog(
    title = paste0(tr("Volume precision"), " \u2014 ", tr(tab_title)),
    easyClose = FALSE,
    size = "m",
    tags$p(tr(paste("Check how volumes are rounded in this tab: accept the settings below",
                    "or change them. The choice can be changed later in the",
                    "\u201cVolume Precision\u201d panel."))),
    radioButtons(ns("dlg_mode"), label = NULL,
                 choices = tr_choices(c(
                   "Pipette-based: round to the pipettes of a group" = "pipette",
                   "Manual: significant figures" = "manual")),
                 selected = if (!is.null(mode) && mode %in% c("pipette", "manual")) mode
                            else character(0),
                 width = "100%"),
    conditionalPanel(
      condition = mode_is("pipette"),
      if (length(groups) > 0) {
        radioButtons(ns("dlg_group"), tr("Pipette group"), choices = groups,
                     selected = if (!is.null(group) && group %in% groups) group
                                else if (length(groups) == 1) groups else character(0))
      } else {
        tags$div(class = "alert alert-warning py-1 px-2 small",
                 tr("No pipette groups \u2014 volumes will be shown with 3 significant figures."))
      },
      uiOutput(ns("dlg_pipettes_info"))
    ),
    conditionalPanel(
      condition = mode_is("manual"),
      fluidRow(
        column(6, numericInput(ns("dlg_stock_sig"), tr("Stock volume"),
                               value = stock_sig, min = 1, max = 10, step = 1)),
        column(6, numericInput(ns("dlg_diluent_sig"), tr("Diluent volume"),
                               value = diluent_sig, min = 1, max = 10, step = 1))
      )
    ),
    # Disabled in the HTML itself, not with shinyjs::disabled(): that disables
    # the button about 10 ms after it appears, which could come after the server
    # had already enabled it (valid preselected settings) and left it stuck.
    footer = tagAppendAttributes(
      actionButton(ns("dlg_apply"), tr("Apply"), class = "btn-primary"), disabled = NA)
  )
}

#' Server side of the Volume Precision panel (call inside moduleServer).
#' @param tab_title tab name shown in the dialog title
#' @param defaults tab defaults; pipette_group is the group selected first
#'   ("" or a missing group = the first group of the database)
#' @param ask reactive: FALSE = no dialog, the panel's settings are used as is
#' @return reactive precision list:
#'   list(mode, stock_sig, diluent_sig, group, pipettes, show_pipettes);
#'   attributes dialog_done / dialog_valid hold the dialog state
volume_precision_server <- function(input, output, pipettes_db, tab_title = "",
                                    defaults = NULL, ask = reactive(TRUE)) {
  session <- getDefaultReactiveDomain()
  preferred_group <- defaults$pipette_group %||% ""

  # --- Dialog on the first interaction with the tab -------------------------
  chosen <- reactiveVal(FALSE)   # precision confirmed in this session
  asking <- FALSE                # dialog currently shown

  # Dialog switched off in Settings: the tab counts as chosen
  observe({
    if (!isTRUE(ask()) && !isolate(chosen())) {
      chosen(TRUE)
      shinyjs::addClass("precision_panel", "precision-chosen")
    }
  })

  # one click sends several events (pointerdown, mousedown, click):
  # show the dialog once, never re-render it under the user's hands
  observeEvent(input$precision_interaction, {
    if (chosen() || asking) return()
    asking <<- TRUE
    # filled in with the tab's current settings (initially from Settings)
    showModal(volume_precision_dialog(
      session$ns, tab_title, pipettes_db()$groups,
      stock_sig = isolate(input$stock_precision) %||% 3,
      diluent_sig = isolate(input$diluent_precision) %||% 3,
      mode = isolate(input$precision_mode),
      group = isolate(current_group())))
  })

  dialog_choice_valid <- reactive({
    mode <- input$dlg_mode
    if (identical(mode, "pipette")) {
      groups <- pipettes_db()$groups
      length(groups) == 0 || (!is.null(input$dlg_group) && input$dlg_group %in% groups)
    } else if (identical(mode, "manual")) {
      sig_ok <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && x >= 1
      sig_ok(input$dlg_stock_sig) && sig_ok(input$dlg_diluent_sig)
    } else {
      FALSE
    }
  })

  observe({
    shinyjs::toggleState("dlg_apply", condition = dialog_choice_valid())
  })

  output$dlg_pipettes_info <- renderUI({
    g <- input$dlg_group
    req(g, g %in% pipettes_db()$groups)
    p <- enabled_pipettes(pipettes_db(), g)
    if (nrow(p) == 0) {
      return(tags$div(class = "alert alert-warning py-1 px-2 small",
        tr("No pipettes enabled in this group \u2014 volumes will be shown with 3 significant figures.")))
    }
    tags$div(class = "small", tags$strong(tr("Enabled:")), paste(p$name, collapse = ", "))
  })

  observeEvent(input$dlg_apply, {
    req(dialog_choice_valid())
    mode <- input$dlg_mode
    updateRadioButtons(session, "precision_mode", selected = mode)
    if (identical(mode, "pipette")) {
      if (!is.null(input$dlg_group)) {
        updateRadioButtons(session, "pipette_group", selected = input$dlg_group)
      }
    } else {
      updateNumericInput(session, "stock_precision", value = input$dlg_stock_sig)
      updateNumericInput(session, "diluent_precision", value = input$dlg_diluent_sig)
    }
    chosen(TRUE)
    asking <<- FALSE
    shinyjs::addClass("precision_panel", "precision-chosen")   # stop intercepting
    removeModal()
  })

  # Group to select when none (or a deleted one) is selected: the default
  # group from Settings if it exists, else the first group
  fallback_group <- function(groups) {
    if (nzchar(preferred_group) && preferred_group %in% groups) preferred_group
    else if (length(groups) > 0) groups[1] else NULL
  }

  # Group in use: the selected one if it still exists, else the fallback
  current_group <- reactive({
    groups <- pipettes_db()$groups
    g <- input$pipette_group
    if (!is.null(g) && g %in% groups) g else fallback_group(groups)
  })

  # Keep the group radio buttons in sync with the database (creation order);
  # also re-selects a valid group after Clear resets the panel
  shown_groups <- reactiveVal(NULL)
  observe({
    groups <- pipettes_db()$groups
    g <- input$pipette_group
    valid <- !is.null(g) && g %in% groups
    if (!identical(groups, isolate(shown_groups())) || (!valid && length(groups) > 0)) {
      updateRadioButtons(session, "pipette_group",
                         choices = if (length(groups) > 0) groups else character(0),
                         selected = if (valid) g else fallback_group(groups) %||% character(0))
      shown_groups(groups)
    }
  })

  output$enabled_pipettes_info <- renderUI({
    g <- current_group()
    if (is.null(g)) {
      return(tags$div(class = "alert alert-warning py-1 px-2 mt-2 mb-1 small",
        tr("No pipette groups \u2014 volumes shown with 3 significant figures.")))
    }
    p <- enabled_pipettes(pipettes_db(), g)
    if (nrow(p) == 0) {
      return(tags$div(class = "alert alert-warning py-1 px-2 mt-2 mb-1 small",
        tr("No pipettes enabled \u2014 volumes shown with 3 significant figures.")))
    }
    tags$div(class = "small mt-1", tags$strong(tr("Enabled:")),
             paste(p$name, collapse = ", "))
  })

  precision <- reactive({
    mode <- input$precision_mode %||% "pipette"
    if (identical(mode, "pipette")) {
      g <- current_group()
      list(mode = "pipette",
           group = g,
           pipettes = if (is.null(g)) empty_pipettes_df() else enabled_pipettes(pipettes_db(), g),
           show_pipettes = isTRUE(input$show_pipettes))
    } else {
      sp <- input$stock_precision
      dp <- input$diluent_precision
      req(is.numeric(sp), is.numeric(dp), !is.na(sp), !is.na(dp), sp >= 1, dp >= 1)
      list(mode = "manual", stock_sig = sp, diluent_sig = dp,
           show_pipettes = FALSE)
    }
  })
  # dialog state, for tests
  attr(precision, "dialog_done") <- chosen
  attr(precision, "dialog_valid") <- dialog_choice_valid
  precision
}
