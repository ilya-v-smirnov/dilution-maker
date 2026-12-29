# ==============================================================================
# series_input.R
# Series of solutions: "Target concentration" and "Final volume" accept a
# list of values ("100, 30, 10, 6, 3"). Every combination target x volume is
# calculated as a separate recipe (target is the outer loop, so the series
# follows the order in which the targets were entered).
# ==============================================================================

#' Maximum number of recipes one series may produce
MAX_SERIES_SIZE <- 100

#' Placeholder / hint shown under list-capable fields
SERIES_HINT <- paste(
  "Several values separated by commas (e.g. 100, 30, 10) make a series:",
  "one result per target \u00d7 volume combination.")

#' Parse a list of positive numbers typed by the user.
#'
#' Values are separated by commas, semicolons or spaces; the decimal separator
#' is a dot. A number (as sent by a numericInput or a test) is accepted as is.
#' Repeated values are dropped (first occurrence kept).
#' @return list(ok, values, error)
parse_value_list <- function(x, field_name) {
  fail <- function(msg) list(ok = FALSE, values = numeric(0), error = msg)
  if (is.null(x) || length(x) == 0) return(fail(tr("{field} is required.", field = tr(field_name))))

  if (is.numeric(x)) {
    vals <- as.numeric(x)
  } else {
    txt <- trimws(paste(as.character(x), collapse = ","))
    tokens <- strsplit(txt, "[,;[:space:]]+")[[1]]
    tokens <- tokens[nzchar(tokens)]
    if (length(tokens) == 0) return(fail(tr("{field} is required.", field = tr(field_name))))
    vals <- suppressWarnings(as.numeric(tokens))
    bad <- tokens[is.na(vals)]
    if (length(bad) > 0) {
      return(fail(tr(paste(
        "{field}: '{value}' is not a number. Separate several values with commas and use a dot",
        "as the decimal separator."), field = tr(field_name), value = bad[1])))
    }
  }

  if (length(vals) == 0 || any(is.na(vals))) return(fail(tr("{field} is required.", field = tr(field_name))))
  if (any(!is.finite(vals))) return(fail(tr("{field} must be a finite number.", field = tr(field_name))))
  if (any(vals <= 0)) return(fail(tr("{field} must be greater than zero.", field = tr(field_name))))
  list(ok = TRUE, values = unique(vals), error = NULL)
}

#' Parse target and volume fields and build the series grid.
#' @return list(ok, errors, grid = data.frame(target, volume, label))
series_grid <- function(target_input, target_unit, volume_input, volume_unit) {
  t <- parse_value_list(target_input, "Target concentration")
  v <- parse_value_list(volume_input, "Final volume")
  errors <- c(t$error, v$error)
  empty <- data.frame(target = numeric(0), volume = numeric(0), label = character(0),
                      stringsAsFactors = FALSE)
  if (length(errors) > 0) return(list(ok = FALSE, errors = errors, grid = empty))

  n <- length(t$values) * length(v$values)
  if (n > MAX_SERIES_SIZE) {
    return(list(ok = FALSE, grid = empty, errors = tr(
      "Too many combinations: {targets} targets \u00d7 {volumes} volumes = {n} results (maximum {max}).",
      targets = length(t$values), volumes = length(v$values), n = n, max = MAX_SERIES_SIZE)))
  }

  # expand.grid varies its first argument fastest: volume inner, target outer
  g <- expand.grid(volume = v$values, target = t$values, KEEP.OUT.ATTRS = FALSE)
  grid <- data.frame(target = g$target, volume = g$volume, stringsAsFactors = FALSE)
  grid$label <- paste0(num_plain_each(grid$target), " ", target_unit %||% "", ", ",
                       num_plain_each(grid$volume), " ", volume_unit %||% "")
  list(ok = TRUE, errors = character(0), grid = grid)
}

#' num_plain() applied element-wise (format() would align the widths)
num_plain_each <- function(x) vapply(x, num_plain, character(1), USE.NAMES = FALSE)

#' Is this a series (more than one recipe)?
is_series <- function(results) length(results) > 1

#' Merge per-recipe messages (errors or warnings) into one list.
#' A message shared by every recipe is shown once; otherwise it is prefixed
#' with the combinations it applies to.
#' @param msg_lists list of character vectors, one per recipe
#' @param labels combination labels, one per recipe
group_series_messages <- function(msg_lists, labels) {
  n <- length(msg_lists)
  all_msgs <- unique(unlist(msg_lists, use.names = FALSE))
  if (n <= 1 || length(all_msgs) == 0) return(all_msgs %||% character(0))
  vapply(all_msgs, function(m) {
    which_r <- which(vapply(msg_lists, function(x) m %in% x, logical(1)))
    if (length(which_r) == n) m
    else paste0("[", paste(labels[which_r], collapse = "; "), "] ", m)
  }, character(1), USE.NAMES = FALSE)
}

#' Validate every combination of a series with a per-combination validator.
#' @param validate_one function(target, volume) -> list(ok, errors)
#' @return list(ok, errors)
validate_series <- function(series, validate_one) {
  if (!series$ok) return(list(ok = FALSE, errors = series$errors))
  g <- series$grid
  errs <- lapply(seq_len(nrow(g)), function(i) {
    validate_one(g$target[i], g$volume[i])$errors %||% character(0)
  })
  errors <- group_series_messages(errs, g$label)
  list(ok = length(errors) == 0, errors = errors)
}

#' Instruction text of one recipe or a whole series
series_instruction_text <- function(results, show_pipettes = FALSE) {
  if (length(results) == 1) return(recipe_text(results[[1]], show_pipettes))
  texts <- vapply(results, function(r) sub("\\s+$", "", recipe_text(r, show_pipettes)),
                  character(1))
  paste(texts, collapse = "\n\n")
}

#' series_instruction_text() as HTML for a <pre> (see recipe_text_html())
series_instruction_html <- function(results, show_pipettes = FALSE) {
  HTML(paste(vapply(results, recipe_text_html, character(1), show_pipettes = show_pipettes),
             collapse = "\n\n"))
}

#' Warnings of one recipe or a whole series
series_warnings <- function(results, labels) {
  group_series_messages(lapply(results, function(r) localized(r)$warnings), labels)
}

#' Alert box listing messages (NULL when there are none)
messages_alert <- function(msgs, title, class) {
  if (length(msgs) == 0) return(NULL)
  tags$div(class = paste("alert", class),
    tags$strong(title),
    tags$ul(lapply(msgs, tags$li))
  )
}

#' Save every recipe of a series to memory and notify the user
save_series_to_memory <- function(memory, results) {
  mem <- memory()
  for (r in results) mem <- save_to_memory(mem, r)
  memory(mem)
  n <- length(results)
  showNotification(if (n == 1) tr("Saved to memory!")
                   else tr("Saved {n} results to memory!", n = n),
                   type = "message", duration = 2)
}

#' One-row-per-recipe overview of a series (Details panel)
series_details_table <- function(results, show_pipettes = FALSE) {
  vol_txt <- function(text, pipette) {
    if (show_pipettes) volume_with_pipette(list(text = text, pipette = pipette)) else text
  }
  rows <- lapply(results, function(r) {
    ip <- r$input_parameters
    target <- paste0(num_plain(ip$target_concentration), " ", ip$target_unit)
    vol <- format_volume(r$normalized_parameters$final_vol_L)
    s1 <- r$steps[[1]]
    switch(r$scenario_type,
      multistep_dilution = data.frame(
        Target = target, `Final Volume` = vol,
        Steps = r$technical_metadata$n_steps,
        `Total DF` = format_df(r$technical_metadata$total_dilution_factor),
        `Stock Volume` = vol_txt(s1$stock_volume_fmt, s1$stock_pipette),
        check.names = FALSE, stringsAsFactors = FALSE),
      dry_substance = data.frame(
        Target = target, `Final Volume` = vol,
        `Required Mass` = format_mass(r$technical_metadata$mass_g),
        check.names = FALSE, stringsAsFactors = FALSE),
      data.frame(
        Target = target, `Final Volume` = vol,
        DF = format_df(s1$dilution_factor),
        `Stock Volume` = vol_txt(s1$stock_volume_fmt, s1$stock_pipette),
        `Diluent Volume` = vol_txt(s1$diluent_volume_fmt, s1$diluent_pipette),
        check.names = FALSE, stringsAsFactors = FALSE)
    )
  })
  tbl <- do.call(rbind, rows)
  if (length(results) > 1) tbl <- rbind(tbl, series_totals_row(results, names(tbl)))
  tr_columns(tbl)
}

#' "Total" row of a series overview: sums of the additive columns (volumes,
#' masses) from the exact calculated amounts; concentrations, dilution
#' factors and step counts are not additive and stay empty.
series_totals_row <- function(results, columns) {
  total <- function(f) sum(vapply(results, function(r) max(as.numeric(f(r)), 0), numeric(1)))
  values <- list(
    Target           = tr("Total"),
    `Final Volume`   = format_volume(total(function(r) r$normalized_parameters$final_vol_L)),
    `Stock Volume`   = format_volume(total(function(r) r$steps[[1]]$stock_volume_L)),
    `Diluent Volume` = format_volume(total(function(r) r$steps[[1]]$diluent_volume_L)),
    `Required Mass`  = format_mass(total(function(r) r$technical_metadata$mass_g))
  )
  row <- lapply(columns, function(col) values[[col]] %||% "")
  as.data.frame(setNames(row, columns), check.names = FALSE, stringsAsFactors = FALSE)
}

#' Style of the Total row: a table output marked with the "series-total"
#' class shows its last row in bold, separated by a line
SERIES_TOTAL_CSS <- paste(
  ".series-total table tbody tr:last-child td {",
  "  font-weight: bold;",
  "  border-top: 3px solid #555 !important;",
  "}", sep = "\n")

#' Mark a table output (id inside the module) as ending with a Total row
#' when it shows a series; call it from the table's render function
mark_series_total <- function(output_id, results) {
  shinyjs::toggleClass(id = output_id, class = "series-total",
                       condition = is_series(results))
}

#' Text field for a list of values (replaces numericInput for target/volume)
series_text_input <- function(input_id, label, value) {
  textInput(input_id, label, value = value, placeholder = "e.g. 100, 30, 10")
}
