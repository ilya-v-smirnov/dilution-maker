# ==============================================================================
# ui_saved_recipes.R
# UI and server logic for Saved Results tab + Export
# ==============================================================================

# Recipe types in display order: memory slot -> heading
RECIPE_SCENARIOS <- c(
  "Single Dilution"           = "single_dilution",
  "Multi-Step Dilution"       = "multistep_dilution",
  "MW-Based Preparation"      = "mw_based_preparation",
  "Dry Substance Preparation" = "dry_substance",
  "Buffers & Solutions"       = "buffer"
)

SORT_LEVEL_LABELS <- c("Sort by", "then by", "then by")

# Export outputs: download (browser) button id -> file name prefix
EXPORT_FILES <- c(
  export_word        = "lab_instructions",
  export_single_xlsx = "single_dilution_instructions",
  export_multi_xlsx  = "multistep_dilution_plan",
  export_mw_xlsx     = "mw_based_preparation",
  export_dry_xlsx    = "dry_substance_preparation",
  export_buffer_xlsx = "buffers_and_solutions"
)

#' Export button pair: a download button (browser downloads) and a button
#' that saves straight to the chosen export folder; only one is visible
export_button <- function(ns, id, label, class = NULL) {
  tagList(
    downloadButton(ns(id), label, class = class),
    shinyjs::hidden(actionButton(ns(paste0(id, "_to_folder")), label,
                                 icon = icon("floppy-disk"), class = class))
  )
}

# Short recipe-type labels for the sorting summary
RECIPE_SHORT_LABELS <- c(
  single_dilution      = "Single",
  multistep_dilution   = "Multi-Step",
  mw_based_preparation = "MW-Based",
  dry_substance        = "Dry Substance",
  buffer               = "Buffer"
)

saved_recipes_ui <- function(id) {
  ns <- NS(id)

  sort_level_row <- function(i) {
    fluidRow(
      column(8, selectInput(ns(paste0("sort_by_", i)), SORT_LEVEL_LABELS[i],
                            choices = c("(none)" = "none", SORT_KEYS),
                            selected = "none")),
      column(4, class = "sort-dir ps-0", radioButtons(ns(paste0("sort_dir_", i)), "\u00a0",
                             choices = c("\u2191" = "asc", "\u2193" = "desc"),
                             selected = "asc", inline = TRUE))
    )
  }

  tagList(
    # wider gap between the inline sort-direction options
    tags$style(HTML(".sort-dir .radio-inline + .radio-inline { margin-left: 0.75rem; }")),
    fluidRow(
      column(12,
        wellPanel(
          fluidRow(
            column(4, h4(textOutput(ns("total_count")))),
            column(4, export_button(ns, "export_word", "Export All (Word)", class = "btn-info")),
            column(4, actionButton(ns("clear_all"), "Clear All Memory", class = "btn-danger"))
          ),
          tags$div(class = "d-flex flex-wrap align-items-center gap-2 mt-3",
            tags$strong("Save exported files to:"),
            uiOutput(ns("export_dir_label"), inline = TRUE),
            actionButton(ns("choose_export_dir"), "Choose folder\u2026",
                         icon = icon("folder-open"), class = "btn-sm btn-outline-primary"),
            shinyjs::hidden(actionButton(ns("open_export_dir"), "Open folder",
                                         class = "btn-sm btn-outline-secondary")),
            shinyjs::hidden(actionButton(ns("reset_export_dir"), "Use browser downloads",
                                         class = "btn-sm btn-outline-secondary"))
          )
        )
      )
    ),
    fluidRow(class = "mt-3",
      # ----- Left panel: automatic sorting -----------------------------------
      column(3,
        wellPanel(
          h4("Sorting"),
          selectInput(ns("sort_type"), "Result type", choices = RECIPE_SCENARIOS),
          lapply(seq_along(SORT_LEVEL_LABELS), sort_level_row),
          actionButton(ns("sort_btn"), "Sort", class = "btn-primary", width = "100%"),
          uiOutput(ns("sort_summary")),
          tags$small(class = "text-muted d-block mt-2",
            "Criteria are set per result type; Sort applies all of them. ",
            "Molar concentrations go before mass ones; unnamed results go last.")
        ),
        # Display / Word export options
        wellPanel(
          h4("Display"),
          checkboxInput(ns("show_pipettes"), "Show pipette in instruction",
                        value = FALSE),
          checkboxInput(ns("keep_warnings"), "Keep warnings", value = TRUE),
          checkboxInput(ns("show_consumption"), "Calculate reagent consumption",
                        value = FALSE),
          tags$small(class = "text-muted d-block",
            "Totals of every stock / substance and diluent / solvent, ",
            "shown after each result group (also in Word and Excel export).")
        )
      ),
      # ----- Right panel: recipe lists ---------------------------------------
      column(9,
        h4("Single Dilution"),
        uiOutput(ns("single_dilution_recipes")),
        hr(),
        h4("Multi-Step Dilution"),
        uiOutput(ns("multistep_dilution_recipes")),
        hr(),
        h4("MW-Based Preparation"),
        uiOutput(ns("mw_based_recipes")),
        hr(),
        h4("Dry Substance Preparation"),
        uiOutput(ns("dry_substance_recipes")),
        hr(),
        h4("Buffers & Solutions"),
        uiOutput(ns("buffer_recipes"))
      )
    ),
    fluidRow(
      column(12,
        wellPanel(
          h4("Scenario-Specific Excel Export"),
          tags$div(class = "d-flex flex-wrap gap-3",
            export_button(ns, "export_single_xlsx", "Single Dilution (.xlsx)"),
            export_button(ns, "export_multi_xlsx", "Multi-Step (.xlsx)"),
            export_button(ns, "export_mw_xlsx", "MW-Based (.xlsx)"),
            export_button(ns, "export_dry_xlsx", "Dry Substance (.xlsx)"),
            export_button(ns, "export_buffer_xlsx", "Buffers (.xlsx)")
          )
        )
      )
    )
  )
}

saved_recipes_server <- function(id, memory, data_dir = "data") {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$total_count <- renderText({
      paste0(tr("Saved Results"), ": ", count_saved(memory()))
    })

    # Button that reports `value` to one shared module input; buttons are
    # identified by the recipe's unique memory_id, not by position
    recipe_button <- function(input_id, value, label, class, disabled = FALSE) {
      tags$button(
        type = "button",
        class = paste("btn btn-sm", class),
        style = "width: 100%;",
        disabled = if (disabled) NA else NULL,
        onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'});",
                          ns(input_id), value),
        label
      )
    }

    # Reagent consumption of one recipe group (shown after its recipes)
    consumption_panel <- function(recipes) {
      cons <- reagent_consumption(recipes)
      if (nrow(cons) == 0) return(NULL)
      tbl <- consumption_display_table(cons)
      tags$div(class = "card border-info mb-3",
        tags$div(class = "card-header bg-info-subtle fw-semibold",
                 tr("Reagent consumption")),
        tags$div(class = "card-body p-2",
          tags$table(class = "table table-sm table-striped mb-1",
            tags$thead(tags$tr(lapply(names(tbl), tags$th))),
            tags$tbody(lapply(seq_len(nrow(tbl)), function(i) {
              tags$tr(lapply(tbl[i, ], function(v) tags$td(as.character(v))))
            }))
          ),
          tags$small(class = "text-muted",
            tr("Exact calculated amounts, without reserve for dead volume."))
        )
      )
    }

    # Render recipe blocks for each scenario
    render_recipe_list <- function(scenario) {
      renderUI({
        mem <- memory()
        recipes <- mem[[scenario]]
        show_pip <- isTRUE(input$show_pipettes)
        keep_warn <- isTRUE(input$keep_warnings)
        if (length(recipes) == 0) {
          return(tags$p(class = "text-muted", tr("No saved results.")))
        }
        n <- length(recipes)

        recipe_blocks <- lapply(seq_len(n), function(i) {
          r <- recipes[[i]]
          wellPanel(
            fluidRow(
              column(9,
                tags$pre(style = "white-space: pre-wrap; background: #f8f9fa; padding: 10px;",
                  recipe_text_html(r, show_pip)
                )
              ),
              column(3,
                recipe_button("delete_recipe", r$memory_id, tr("Remove"), "btn-danger"),
                if (!is.null(r$series)) {
                  tags$div(class = "mt-1",
                    recipe_button("delete_series", r$memory_id, tr("Remove series"),
                                  "btn-outline-danger"))
                },
                fluidRow(class = "g-1 mt-1",
                  column(6, recipe_button("move_recipe", paste0(r$memory_id, "|up"),
                                          paste("\u2191", tr("Up")), "btn-outline-secondary",
                                          disabled = i == 1)),
                  column(6, recipe_button("move_recipe", paste0(r$memory_id, "|down"),
                                          paste("\u2193", tr("Down")), "btn-outline-secondary",
                                          disabled = i == n))
                )
              )
            ),
            if (keep_warn && length(recipe_warnings(r)) > 0) {
              tags$small(class = "text-warning",
                paste(tr("Warnings:"), paste(recipe_warnings(r), collapse = "; "))
              )
            }
          )
        })

        tagList(
          recipe_blocks,
          if (isTRUE(input$show_consumption)) consumption_panel(recipes)
        )
      })
    }

    output$single_dilution_recipes <- render_recipe_list("single_dilution")
    output$multistep_dilution_recipes <- render_recipe_list("multistep_dilution")
    output$mw_based_recipes <- render_recipe_list("mw_based_preparation")
    output$dry_substance_recipes <- render_recipe_list("dry_substance")
    output$buffer_recipes <- render_recipe_list("buffer")

    # Single delete handler: identifies the recipe by memory_id, not by
    # position, so it is unaffected by re-rendering and index shifts
    observeEvent(input$delete_recipe, {
      memory(remove_from_memory_by_id(memory(), input$delete_recipe))
      showNotification(tr("Result removed."), type = "message", duration = 2)
    })

    # Remove only the dilution series of a recipe
    observeEvent(input$delete_series, {
      memory(remove_series(memory(), input$delete_series))
      showNotification(tr("Dilution series removed."), type = "message", duration = 2)
    })

    # Up / Down: value is "<memory_id>|up" or "<memory_id>|down"
    observeEvent(input$move_recipe, {
      parts <- strsplit(input$move_recipe, "|", fixed = TRUE)[[1]]
      delta <- if (identical(parts[2], "up")) -1 else 1
      memory(move_recipe(memory(), parts[1], delta))
    })

    # ---- Sorting: settings kept per recipe type (session only) -------------
    n_levels <- length(SORT_LEVEL_LABELS)
    blank_levels <- function() lapply(seq_len(n_levels), function(i) list(key = "none", desc = FALSE))
    stored_settings <- reactiveVal(
      setNames(lapply(RECIPE_SCENARIOS, function(x) blank_levels()), RECIPE_SCENARIOS))
    shown_type <- RECIPE_SCENARIOS[[1]]   # type whose settings the widgets show

    read_widgets <- function() {
      lapply(seq_len(n_levels), function(i) list(
        key  = input[[paste0("sort_by_", i)]] %||% "none",
        desc = identical(input[[paste0("sort_dir_", i)]], "desc")
      ))
    }
    store_widgets <- function(type) {
      st <- isolate(stored_settings())
      st[[type]] <- isolate(read_widgets())
      stored_settings(st)
    }

    # On type change: store the widgets into the previously shown type,
    # then show the newly selected type's settings
    observeEvent(input$sort_type, {
      store_widgets(shown_type)
      shown_type <<- input$sort_type
      lv <- stored_settings()[[shown_type]]
      for (i in seq_len(n_levels)) {
        updateSelectInput(session, paste0("sort_by_", i), selected = lv[[i]]$key)
        updateRadioButtons(session, paste0("sort_dir_", i),
                           selected = if (lv[[i]]$desc) "desc" else "asc")
      }
    }, ignoreInit = TRUE)

    # Current settings of all types (widgets for the type on screen)
    current_settings <- reactive({
      st <- stored_settings()
      type <- input$sort_type %||% shown_type
      st[[type]] <- read_widgets()
      st
    })

    describe_levels <- function(levels) {
      parts <- vapply(levels, function(l) {
        if (!l$key %in% SORT_KEYS) return(NA_character_)
        paste0(tr(names(SORT_KEYS)[SORT_KEYS == l$key]), if (l$desc) " \u2193" else " \u2191")
      }, character(1))
      parts <- unique(parts[!is.na(parts)])
      if (length(parts) == 0) NA_character_ else paste(parts, collapse = ", ")
    }

    # Summary of what Sort will do, per recipe type
    output$sort_summary <- renderUI({
      st <- current_settings()
      items <- lapply(names(RECIPE_SCENARIOS), function(lbl) {
        d <- describe_levels(st[[RECIPE_SCENARIOS[[lbl]]]])
        tags$li(tags$strong(paste0(tr(RECIPE_SHORT_LABELS[[RECIPE_SCENARIOS[[lbl]]]]), ": ")),
                if (is.na(d)) tags$span(class = "text-muted", "\u2014") else d)
      })
      tags$ul(class = "small ps-3 mt-2 mb-0", items)
    })

    observeEvent(input$sort_btn, {
      store_widgets(shown_type)
      st <- stored_settings()
      mem <- memory()
      sorted <- character(0)
      for (lbl in names(RECIPE_SCENARIOS)) {
        sc <- RECIPE_SCENARIOS[[lbl]]
        if (is.na(describe_levels(st[[sc]])) || length(mem[[sc]]) < 2) next
        mem <- sort_scenario_recipes(mem, sc, st[[sc]])
        sorted <- c(sorted, lbl)
      }
      memory(mem)
      if (length(sorted) > 0) {
        showNotification(paste(tr("Sorted:"), paste(tr(sorted), collapse = ", ")),
                         type = "message", duration = 3)
      } else {
        showNotification(tr(paste("Nothing to sort: set criteria for a result type",
                                  "that has at least two saved results.")),
                         type = "warning", duration = 5)
      }
    })

    # Clear all
    observeEvent(input$clear_all, {
      showModal(modalDialog(
        title = tr("Confirm"),
        tr("Are you sure you want to clear all saved results?"),
        footer = tagList(
          modalButton(tr("Cancel")),
          actionButton(ns("confirm_clear"), tr("Clear All"), class = "btn-danger")
        )
      ))
    })

    observeEvent(input$confirm_clear, {
      memory(clear_all_memory())
      removeModal()
      showNotification(tr("All results cleared."), type = "message", duration = 2)
    })

    # --- Export writers: output id -> function(file) ---
    write_word <- function(file) {
      export_word_document(memory(), file,
                           show_pipettes = isTRUE(input$show_pipettes),
                           keep_warnings = isTRUE(input$keep_warnings),
                           show_consumption = isTRUE(input$show_consumption))
    }
    xlsx_writer <- function(scenario) {
      function(file) {
        export_scenario_excel(memory(), scenario, file,
                              show_pipettes = isTRUE(input$show_pipettes),
                              show_consumption = isTRUE(input$show_consumption))
      }
    }
    writers <- list(
      export_word        = write_word,
      export_single_xlsx = xlsx_writer("single_dilution"),
      export_multi_xlsx  = xlsx_writer("multistep_dilution"),
      export_mw_xlsx     = xlsx_writer("mw_based_preparation"),
      export_dry_xlsx    = xlsx_writer("dry_substance"),
      export_buffer_xlsx = xlsx_writer("buffer")
    )
    export_filename <- function(id) {
      paste0(EXPORT_FILES[[id]], "_", format(Sys.time(), "%Y%m%d_%H%M%S"),
             if (id == "export_word") ".docx" else ".xlsx")
    }

    # --- Export folder (NULL = browser downloads) ---
    export_dir <- reactiveVal(get_export_dir(data_dir))

    # A remembered folder that no longer exists: back to downloads
    isolate({
      d <- export_dir()
      if (!is.null(d) && !dir.exists(d)) {
        export_dir(NULL)
        showNotification(tr("Export folder not found: {folder}. Files will be downloaded by the browser.",
                            folder = d),
                         type = "warning", duration = 8)
      }
    })

    output$export_dir_label <- renderUI({
      d <- export_dir()
      if (is.null(d)) {
        tags$span(class = "text-muted", tr("browser downloads (default)"))
      } else {
        tags$code(title = d, short_path(d))
      }
    })

    # Show the download or the save-to-folder variant of every export button
    observe({
      to_folder <- !is.null(export_dir())
      for (id in names(EXPORT_FILES)) {
        shinyjs::toggle(id, condition = !to_folder)
        shinyjs::toggle(paste0(id, "_to_folder"), condition = to_folder)
      }
      shinyjs::toggle("open_export_dir", condition = to_folder)
      shinyjs::toggle("reset_export_dir", condition = to_folder)
    })

    use_export_dir <- function(d) {
      problem <- export_dir_problem(d)
      if (!is.null(problem)) {
        showNotification(problem, type = "error", duration = 8)
        return(FALSE)
      }
      d <- normalizePath(d, winslash = "\\")
      set_export_dir(d, data_dir)
      export_dir(d)
      showNotification(paste(tr("Exported files will be saved to"), d), type = "message",
                       duration = 4)
      TRUE
    }

    observeEvent(input$choose_export_dir, {
      d <- choose_directory(export_dir())
      if (is.null(d)) return()           # dialog cancelled
      if (is.na(d)) {
        # no native dialog on this system: type the path instead
        showModal(modalDialog(
          title = tr("Folder for exported files"),
          textInput(ns("export_dir_typed"), tr("Folder path"), value = export_dir() %||% "",
                    width = "100%"),
          footer = tagList(modalButton(tr("Cancel")),
                           actionButton(ns("export_dir_typed_ok"), "OK", class = "btn-primary"))
        ))
        return()
      }
      use_export_dir(d)
    })

    observeEvent(input$export_dir_typed_ok, {
      if (use_export_dir(trimws(input$export_dir_typed))) removeModal()
    })

    observeEvent(input$reset_export_dir, {
      set_export_dir(NULL, data_dir)
      export_dir(NULL)
      showNotification(tr("Exported files will be downloaded by the browser."),
                       type = "message", duration = 4)
    })

    observeEvent(input$open_export_dir, {
      d <- export_dir()
      problem <- export_dir_problem(d)
      if (!is.null(problem)) {
        showNotification(problem, type = "error", duration = 8)
      } else {
        open_folder(d)
      }
    })

    # --- Exports: browser download, or straight to the export folder ---
    lapply(names(EXPORT_FILES), function(id) {
      output[[id]] <- downloadHandler(
        filename = function() export_filename(id),
        content = writers[[id]]
      )
      observeEvent(input[[paste0(id, "_to_folder")]], {
        d <- export_dir()
        problem <- export_dir_problem(d)
        if (!is.null(problem)) {
          showNotification(paste(problem, tr("Choose another folder.")), type = "error",
                           duration = 8)
          return()
        }
        path <- unique_file_path(d, export_filename(id))
        ok <- tryCatch({ writers[[id]](path); TRUE }, error = function(e) {
          if (file.exists(path)) unlink(path)
          showNotification(paste(tr("Export failed:"), conditionMessage(e)),
                           type = "error", duration = 8)
          FALSE
        })
        if (ok) {
          showNotification(paste(tr("Saved:"), normalizePath(path, winslash = "\\")),
                           type = "message", duration = 5)
        }
      })
    })
  })
}

# ==============================================================================
# Export functions (Word and Excel)
# ==============================================================================

export_word_document <- function(memory, filepath, show_pipettes = TRUE,
                                 keep_warnings = TRUE, show_consumption = FALSE) {
  if (!requireNamespace("officer", quietly = TRUE)) {
    # Fail the download explicitly instead of delivering an empty file
    stop("Package 'officer' is required for Word export.")
  }

  doc <- unnumber_headings(officer::read_docx())
  doc <- officer::body_add_par(doc, tr("Laboratory Instructions"), style = "heading 1")
  doc <- officer::body_add_par(doc, paste(tr("Generated:"), format(Sys.time(), "%Y-%m-%d %H:%M")))
  doc <- officer::body_add_par(doc, "")

  # Style for dilution/preparation lines (containing "| DF:")
  fp_dilution <- officer::fp_text(
    font.family = "Calibri Light",
    font.size = 14
  )

  # Style for the first line of each recipe (bold)
  fp_first_line <- officer::fp_text(
    font.family = "Calibri",
    font.size = 12,
    bold = TRUE
  )
  fp_first_line_plain <- officer::fp_text(font.family = "Calibri", font.size = 12)

  for (scenario in names(memory)) {
    recipes <- memory[[scenario]]
    if (length(recipes) == 0) next

    doc <- officer::body_add_par(doc, tr(scenario_display_name(scenario)), style = "heading 2")
    # Empty line after the level-2 heading
    doc <- officer::body_add_par(doc, "")

    for (r in recipes) {
      lines <- strsplit(recipe_text(r, show_pipettes), "\n")[[1]]
      first_done <- FALSE
      in_series <- FALSE

      for (line in lines) {
        line <- trimws(line)
        if (!nzchar(line)) next

        # Checklist of a buffer: set apart from the steps by an empty line
        if (identical(line, tr(CHECKLIST_HEADER))) doc <- officer::body_add_par(doc, "")

        if (identical(line, tr(SERIES_HEADER))) {
          # Dilution series of the recipe: empty line, tabbed bold header,
          # tabbed dilution lines (Calibri Light 14pt)
          doc <- officer::body_add_par(doc, "")
          doc <- officer::body_add_fpar(doc,
            officer::fpar(officer::run_tab(), officer::ftext(line, fp_first_line)))
          in_series <- TRUE
          next
        }
        if (in_series) {
          doc <- officer::body_add_fpar(doc,
            officer::fpar(officer::run_tab(), officer::ftext(line, fp_dilution)))
          next
        }

        if (!first_done) {
          # First non-empty line of the recipe → bold (only its key parts
          # when the recipe says which ones)
          h <- localized(r)$instruction_header %||% list(text = line, bold = TRUE)
          runs <- Map(function(txt, bold) {
            officer::ftext(txt, if (bold) fp_first_line else fp_first_line_plain)
          }, h$text, h$bold, USE.NAMES = FALSE)
          doc <- officer::body_add_fpar(doc, do.call(officer::fpar, runs))
          first_done <- TRUE
        } else if (grepl("\\| DF:", line, fixed = FALSE)) {
          # Dilution line → Calibri Light 14pt
          doc <- officer::body_add_fpar(doc,
            officer::fpar(officer::ftext(line, fp_dilution))
          )
        } else {
          doc <- officer::body_add_par(doc, line, style = "Normal")
        }
      }

      if (keep_warnings && length(recipe_warnings(r)) > 0) {
        doc <- officer::body_add_par(doc,
          paste(tr("Warnings:"), paste(recipe_warnings(r), collapse = "; ")),
          style = "Normal"
        )
      }

      doc <- officer::body_add_par(doc, "")
    }

    # Reagent consumption of the group, after all its recipes
    if (show_consumption) {
      cons <- reagent_consumption(recipes)
      if (nrow(cons) > 0) {
        doc <- officer::body_add_par(doc, tr("Reagent consumption"), style = "heading 3")
        doc <- officer::body_add_table(doc, consumption_display_table(cons),
                                       style = "table_template")
        doc <- officer::body_add_par(doc, "")
      }
    }
  }

  print(doc, target = filepath)
}

#' Remove the multi-level numbering ("1", "1.1", "1.1.1") that the default
#' officer template attaches to its heading styles. The styles file is edited
#' in the unpacked document folder before the document is written.
unnumber_headings <- function(doc) {
  path <- file.path(doc$package_dir, "word", "styles.xml")
  if (!file.exists(path)) return(doc)
  xml <- paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  # every paragraph style named "heading N": drop its <w:numPr> block
  xml <- gsub(
    '(?s)(<w:style [^>]*w:type="paragraph"[^>]*>(?:(?!</w:style>).)*?<w:name w:val="heading \\d"/>(?:(?!</w:style>).)*?)<w:numPr>.*?</w:numPr>',
    "\\1", xml, perl = TRUE)
  writeLines(xml, path, useBytes = TRUE)
  doc
}

export_scenario_excel <- function(memory, scenario, filepath, show_pipettes = TRUE,
                                  show_consumption = FALSE) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop("Package 'openxlsx' is required for Excel export.")
  }

  recipes <- memory[[scenario]]
  if (length(recipes) == 0) {
    wb <- openxlsx::createWorkbook()
    openxlsx::addWorksheet(wb, tr("Instructions"))
    openxlsx::writeData(wb, tr("Instructions"),
                        tr_columns(data.frame(Note = tr("No saved results for this scenario."))))
    openxlsx::saveWorkbook(wb, filepath, overwrite = TRUE)
    return()
  }

  rows <- lapply(recipes, function(r) {
    r <- localized(r)
    base <- data.frame(
      Solution = r$solution_name,
      Instruction = recipe_text(r, show_pipettes),
      Warnings = paste(recipe_warnings(r), collapse = "; "),
      Timestamp = format(r$saved_at, "%Y-%m-%d %H:%M:%S"),
      stringsAsFactors = FALSE
    )

    # Volume precision used for displayed volumes (absent for dry substance)
    prec <- r$technical_metadata$precision
    if (!is.null(prec)) {
      base$Volume_Precision <- if (identical(prec$mode, "pipette")) {
        paste0(tr("Pipette-based"), ": ", prec$group %||% "", " (", prec$pipettes, ")")
      } else {
        tr("Manual (stock {stock}, diluent {diluent} sig. fig.)",
           stock = prec$stock_sig, diluent = prec$diluent_sig)
      }
    }

    ip <- r$input_parameters
    if (scenario == "single_dilution") {
      base$Stock <- paste(ip$stock_concentration, ip$stock_unit)
      base$Target <- paste(ip$target_concentration, ip$target_unit)
      base$Volume <- paste(ip$final_volume, ip$final_volume_unit)
      base$Diluent <- ip$diluent
      base$DF <- r$technical_metadata$dilution_factor
    } else if (scenario == "multistep_dilution") {
      base$Stock <- paste(ip$stock_concentration, ip$stock_unit)
      base$Target <- paste(ip$target_concentration, ip$target_unit)
      base$Volume <- paste(ip$final_volume, ip$final_volume_unit)
      base$Steps <- r$technical_metadata$n_steps
      base$Total_DF <- r$technical_metadata$total_dilution_factor
    } else if (scenario == "mw_based_preparation") {
      base$Substance <- ip$substance
      base$MW <- ip$mw
      base$MW_Source <- tr(ip$mw_source)
      base$Stock <- paste(ip$original_stock_val, ip$original_stock_unit)
      base$Target <- paste(ip$target_concentration, ip$target_unit)
      base$Volume <- paste(ip$final_volume, ip$final_volume_unit)
      base$Diluent <- ip$diluent
      base$DF <- r$technical_metadata$dilution_factor
    } else if (scenario == "dry_substance") {
      tm <- r$technical_metadata
      base$Substance <- ip$substance
      base$Supplier <- ip$supplier %||% ""
      base$Purity_pct <- ip$purity %||% NA_real_
      base$Cat <- ip$cat %||% ""
      base$Location <- ip$location %||% ""
      base$MW <- ip$mw
      base$Mass_g <- tm$mass_g
      base$Mass_100pct_g <- tm$mass_pure_g %||% tm$mass_g
      base$Target <- paste(ip$target_concentration, ip$target_unit)
      base$Volume <- paste(ip$final_volume, ip$final_volume_unit)
      base$Solvent <- ip$solvent
    } else if (scenario == "buffer") {
      base$Factor <- ip$factor
      base$Volume <- paste(ip$final_volume, ip$final_volume_unit)
      base$pH <- paste(ip$ph, collapse = " / ")
      base$Solvent <- ip$solvent
      base$Mode <- tr(if (identical(ip$mode, "general")) "General recipe" else "My reagents")
    }

    base
  })

  df <- tr_columns(do.call(rbind, rows))

  wb <- openxlsx::createWorkbook()
  sheet_name <- tr(scenario_display_name(scenario))
  openxlsx::addWorksheet(wb, sheet_name)
  openxlsx::writeData(wb, sheet_name, df)
  openxlsx::setColWidths(wb, sheet_name, cols = seq_len(ncol(df)), widths = "auto")

  # Composition of every buffer, one row per component
  if (scenario == "buffer") {
    comp <- tr_columns(do.call(rbind, lapply(recipes, function(r) {
      r <- localized(r)
      cbind(Solution = r$solution_name, Factor = r$input_parameters$factor,
            Volume = paste(r$input_parameters$final_volume,
                           r$input_parameters$final_volume_unit),
            r$technical_metadata$composition)
    })))
    openxlsx::addWorksheet(wb, tr("Composition"))
    openxlsx::writeData(wb, tr("Composition"), comp)
    openxlsx::setColWidths(wb, tr("Composition"), cols = seq_len(ncol(comp)), widths = "auto")
  }

  # Reagent consumption on its own sheet (numeric totals for further use)
  if (show_consumption) {
    cons <- reagent_consumption(recipes)
    if (nrow(cons) > 0) {
      tbl <- consumption_display_table(cons)
      tbl$Amount <- ifelse(cons$kind == "mass", cons$amount * 1e3, cons$amount * 1e6)
      tbl$Amount_Unit <- ifelse(cons$kind == "mass", "mg", "\u00b5l")
      tbl <- tr_columns(tbl)
      openxlsx::addWorksheet(wb, tr("Reagent consumption"))
      openxlsx::writeData(wb, tr("Reagent consumption"), tbl)
      openxlsx::setColWidths(wb, tr("Reagent consumption"), cols = seq_len(ncol(tbl)),
                             widths = "auto")
    }
  }
  openxlsx::saveWorkbook(wb, filepath, overwrite = TRUE)
}
