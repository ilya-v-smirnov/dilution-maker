# ==============================================================================
# ui_history_panel.R
# Slide-out panel on the right edge of the screen: history of the recipes
# saved to memory. It lies over the page, so opening it does not change the
# layout of the tabs. A quick reminder of what has already been saved and
# what is still to be done. Recipes are sorted by the time they were saved:
# newest first (default) or oldest first; numbers always follow the order of
# saving, and the list scrolls to the latest recipe.
# ==============================================================================

#' One row per saved recipe, in the order of saving (oldest first).
#' @param memory memory list (see init_memory())
#' @return data.frame(id, scenario, type, name, target, volume, medium, series,
#'   saved_at); series describes an attached dilution series ("" if none)
history_entries <- function(memory) {
  recs <- get_all_results(memory)
  empty <- data.frame(id = character(0), scenario = character(0), type = character(0),
                      name = character(0), target = character(0), volume = character(0),
                      medium = character(0), series = character(0),
                      saved_at = as.POSIXct(character(0)),
                      stringsAsFactors = FALSE)
  if (length(recs) == 0) return(empty)

  txt <- function(x) if (is.null(x) || length(x) == 0 || is.na(x[1])) "" else as.character(x[1])
  amount <- function(val, unit) {
    if (is.null(val) || length(val) == 0) return("")
    trimws(paste(num_plain(val), txt(unit)))
  }

  lookup <- function(map, key, default) {
    v <- unname(map[key]); if (length(v) == 0 || is.na(v)) default else v
  }

  df <- do.call(rbind, lapply(recs, function(r) {
    ip <- r$input_parameters
    data.frame(
      id       = txt(r$memory_id),
      scenario = txt(r$scenario_type),
      type     = lookup(tr(RECIPE_SHORT_LABELS), txt(r$scenario_type), txt(r$scenario_type)),
      name     = trimws(txt(r$solution_name)),
      target   = amount(ip$target_concentration, ip$target_unit),
      volume   = amount(ip$final_volume, ip$final_volume_unit),
      medium   = trimws(txt(ip$diluent %||% ip$solvent)),
      series   = if (is.null(r$series)) "" else
                   tr("+ series of {n}", n = length(r$series$steps)),
      saved_at = r$saved_at %||% as.POSIXct(NA),
      stringsAsFactors = FALSE
    )
  }))
  # order of saving; recipes saved at the same moment keep their memory order
  df <- df[order(df$saved_at, seq_len(nrow(df)), na.last = TRUE), ]
  rownames(df) <- NULL
  df
}

#' Badge colour of each recipe type
HISTORY_TYPE_CLASS <- c(
  single_dilution      = "bg-primary",
  multistep_dilution   = "bg-info",
  mw_based_preparation = "bg-success",
  dry_substance        = "bg-warning text-dark",
  buffer               = "bg-secondary"
)

HISTORY_PANEL_CSS <- paste(
  ".history-panel {",
  "  position: fixed; top: 0; right: 0; height: 100vh;",
  "  width: 33vw; min-width: 320px; max-width: 100vw;",
  "  background: #fff; z-index: 1040;",
  "  transform: translateX(100%); transition: transform .25s ease, box-shadow .25s ease;",
  "}",
  ".history-panel.open { transform: translateX(0); box-shadow: -6px 0 18px rgba(0,0,0,.18); }",
  ".history-toggle {",
  "  position: absolute; left: -38px; top: 30%; width: 38px; padding: 12px 0;",
  "  writing-mode: vertical-rl; transform: rotate(180deg);",
  "  border: none; border-radius: 0 6px 6px 0;",
  "  background: #2c3e50; color: #fff; font-weight: 600; letter-spacing: .03em;",
  "  box-shadow: -2px 0 8px rgba(0,0,0,.2); cursor: pointer;",
  "}",
  ".history-toggle:hover { background: #1a252f; }",
  ".history-toggle .badge { writing-mode: horizontal-tb; transform: rotate(180deg); margin: 6px 0; }",
  ".history-body { height: 100%; display: flex; flex-direction: column; padding: 1rem; }",
  ".history-list { flex: 1 1 auto; overflow-y: auto; margin-top: .5rem; }",
  ".history-item { border-bottom: 1px solid #e5e8eb; padding: .45rem .25rem; }",
  ".history-item:last-child { border-bottom: none; }",
  ".history-item .badge { font-weight: 500; }",
  ".history-order .shiny-options-group { display: flex; gap: 1rem; }",
  ".history-order .form-check { margin: 0; }",
  ".history-num { color: #8a949c; font-variant-numeric: tabular-nums; margin-right: .35rem; }",
  sep = "\n")

#' Open / close on the toggle button, close on Escape
HISTORY_PANEL_JS <- paste(
  "function toggleHistoryPanel(id, open) {",
  "  var p = document.getElementById(id); if (!p) return;",
  "  if (open === undefined) open = !p.classList.contains('open');",
  "  p.classList.toggle('open', open);",
  "}",
  "$(document).on('shiny:value', function(e) {",
  "  if (!e.target.classList || !e.target.classList.contains('history-entries')) return;",
  "  var box = e.target.closest('.history-list');",
  "  setTimeout(function() {",
  "    var top = box.querySelector('[data-latest=\"top\"]');",
  "    box.scrollTop = top ? 0 : box.scrollHeight;",
  "  }, 0);",
  "});",
  "document.addEventListener('keydown', function(e) {",
  "  if (e.key !== 'Escape') return;",
  "  document.querySelectorAll('.history-panel.open').forEach(function(p) {",
  "    p.classList.remove('open'); });",
  "});",
  sep = "\n")

history_panel_ui <- function(id) {
  ns <- NS(id)
  panel_id <- ns("panel")
  toggle_js <- sprintf("toggleHistoryPanel('%s');", panel_id)
  close_js  <- sprintf("toggleHistoryPanel('%s', false);", panel_id)

  tagList(
    tags$head(tags$style(HTML(HISTORY_PANEL_CSS)), tags$script(HTML(HISTORY_PANEL_JS))),
    tags$div(id = panel_id, class = "history-panel",
      tags$button(type = "button", class = "history-toggle", onclick = toggle_js,
                  title = "History of saved results",
                  "History", uiOutput(ns("count_badge"), inline = TRUE)),
      tags$div(class = "history-body",
        tags$div(class = "d-flex justify-content-between align-items-center",
          tags$h5(class = "mb-0", icon("clock-rotate-left"), " Saved results history"),
          tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
                      title = "Close (Esc)", onclick = close_js, icon("xmark"))
        ),
        uiOutput(ns("summary")),
        textInput(ns("filter"), NULL, placeholder = "Filter by name, concentration...",
                  width = "100%"),
        tags$div(class = "history-order small",
          radioButtons(ns("order"), "Sort by time saved",
                       choices = c("Newest first" = "desc", "Oldest first" = "asc"),
                       selected = "desc", inline = TRUE)),
        tags$div(class = "history-list", uiOutput(ns("list"), class = "history-entries"))
      )
    )
  )
}

history_panel_server <- function(id, memory) {
  moduleServer(id, function(input, output, session) {

    entries <- reactive(history_entries(memory()))

    output$count_badge <- renderUI({
      tags$span(class = "badge rounded-pill bg-light text-dark", nrow(entries()))
    })

    # Number of saved recipes of each type
    output$summary <- renderUI({
      e <- entries()
      if (nrow(e) == 0) return(NULL)
      counts <- table(factor(e$scenario, levels = names(RECIPE_SHORT_LABELS)))
      counts <- counts[counts > 0]
      tags$div(class = "small text-muted my-2",
        tags$strong(paste0(tr("Total"), ": ", nrow(e))),
        paste0(" \u00b7 ", paste0(tr(RECIPE_SHORT_LABELS[names(counts)]), " ", counts,
                                   collapse = " \u00b7 ")))
    })

    output$list <- renderUI({
      e <- entries()
      if (nrow(e) == 0) {
        return(tags$p(class = "text-muted",
                      tr("Nothing saved yet. Use \u201cSave to Memory\u201d on a calculation tab.")))
      }
      q <- tolower(trimws(input$filter %||% ""))
      e$num <- seq_len(nrow(e))
      if (nzchar(q)) {
        hay <- tolower(paste(e$name, e$target, e$volume, e$medium, e$type))
        e <- e[grepl(q, hay, fixed = TRUE), , drop = FALSE]
        if (nrow(e) == 0) return(tags$p(class = "text-muted", tr("No matching results.")))
      }

      newest_first <- !identical(input$order, "asc")
      if (newest_first) e <- e[rev(seq_len(nrow(e))), , drop = FALSE]

      items <- lapply(seq_len(nrow(e)), function(i) {
        x <- e[i, ]
        details <- paste(c(x$target, x$volume)[nzchar(c(x$target, x$volume))],
                         collapse = " \u00b7 ")
        tags$div(class = "history-item",
          tags$div(class = "d-flex justify-content-between align-items-baseline",
            tags$span(
              tags$span(class = "history-num", paste0(x$num, ".")),
              if (nzchar(x$name)) tags$strong(x$name)
              else tags$em(class = "text-muted", tr("(unnamed)"))
            ),
            tags$small(class = "text-muted ms-2 text-nowrap",
                       if (is.na(x$saved_at)) "" else format(x$saved_at, "%H:%M:%S"))
          ),
          tags$div(class = "small",
            tags$span(class = paste("badge me-1", if (x$scenario %in% names(HISTORY_TYPE_CLASS))
                                                   HISTORY_TYPE_CLASS[[x$scenario]] else "bg-secondary"),
                      x$type),
            details,
            if (nzchar(x$medium)) tags$span(class = "text-muted",
                                            paste0(" ", tr("in {medium}", medium = tr_data(x$medium)))),
            if (nzchar(x$series)) tags$span(class = "badge bg-light text-dark border ms-1",
                                            x$series)
          )
        )
      })
      # data-latest tells the client where the latest recipe is (scroll target)
      tags$div(`data-latest` = if (newest_first) "top" else "bottom", items)
    })
  })
}
