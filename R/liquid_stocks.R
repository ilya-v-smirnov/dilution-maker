# ==============================================================================
# liquid_stocks.R
# Liquid stocks database: reagent stock solutions made in the lab (e.g. 10%
# w/v sodium azide in water, 0.5 M EDTA pH 8.0, 1 M Tris-HCl pH 7.5).
# Buffer recipes can use them instead of weighing a dry substance.
# Kept apart from Available stocks, which hold protein stocks for the
# dilution tabs.
#
# File: data/private/liquid_stocks.xlsx (one sheet, one row per stock).
# A stock is identified by its label: concentration, solvent, pH, date and
# comments (see liquid_stock_label()); two stocks of one substance cannot
# share a label.
# ==============================================================================

LIQUID_STOCKS_SHEET <- "Liquid stocks"

#' Empty Liquid stocks table with the canonical columns.
empty_liquid_stocks_df <- function() {
  data.frame(
    substance = character(0),
    conc      = numeric(0),
    units     = character(0),
    solvent   = character(0),
    pH        = numeric(0),
    date      = character(0),
    comments  = character(0),
    stringsAsFactors = FALSE
  )
}

#' Order by substance, then concentration, then date.
sort_liquid_stocks <- function(df) {
  if (nrow(df) == 0) return(df)
  df <- df[order(tolower(df$substance), df$units, df$conc, df$date), , drop = FALSE]
  rownames(df) <- NULL
  df
}

#' Load the Liquid stocks database (empty when the file is missing or
#' unreadable). Columns missing from the file are added empty; units typed
#' by hand in Excel are mapped to the app's spelling.
#' @return list with $data (data.frame) and $sheet_name
load_liquid_stocks_db <- function(data_dir = "data") {
  path <- db_file_path(data_dir, "liquid_stocks")
  df <- empty_liquid_stocks_df()

  if (file.exists(path) && requireNamespace("readxl", quietly = TRUE)) {
    df <- tryCatch({
      loaded <- as.data.frame(readxl::read_excel(path, sheet = 1),
                              stringsAsFactors = FALSE)
      # Dates typed as Excel dates come back as POSIXct: keep them as text
      if ("date" %in% names(loaded) && inherits(loaded$date, c("POSIXt", "Date"))) {
        loaded$date <- format(loaded$date, "%d.%m.%Y")
      }
      loaded <- conform_to_template(loaded, empty_liquid_stocks_df())
      loaded$units <- canonical_solution_unit(loaded$units)
      loaded <- loaded[nzchar(loaded$substance), , drop = FALSE]
      sort_liquid_stocks(loaded)
    }, error = function(e) {
      message("Could not read liquid stocks file ", path, ": ", e$message)
      empty_liquid_stocks_df()
    })
  }

  list(data = df, sheet_name = LIQUID_STOCKS_SHEET)
}

#' Save the Liquid stocks database (sorted).
save_liquid_stocks_db <- function(db, data_dir = "data") {
  df <- db$data %||% empty_liquid_stocks_df()
  write_db_sheet(sort_liquid_stocks(df), db_file_path(data_dir, "liquid_stocks"),
                 LIQUID_STOCKS_SHEET)
}

# --- Labels and lookup ---------------------------------------------------------

#' Label of a stock without its substance name, e.g.
#' "10% w/v, water, pH 8, 12.10.2025 - fridge 2". Empty parts are left out.
#' Vectorised over its arguments.
liquid_stock_label <- function(conc, units, solvent = "", pH = NA_real_,
                               date = "", comments = "") {
  n <- length(conc)
  if (n == 0) return(character(0))
  rep_n <- function(x) rep_len(if (length(x) == 0) NA else x, n)
  solvent <- rep_n(solvent); pH <- rep_n(pH); date <- rep_n(date); comments <- rep_n(comments)
  vapply(seq_len(n), function(i) {
    txt <- function(x) if (is.na(x)) "" else trimws(as.character(x))
    parts <- c(format_value_unit(conc[i], units[i]), txt(solvent[i]),
               if (!is.na(pH[i])) paste0("pH ", num_plain(pH[i])) else "",
               txt(date[i]))
    label <- paste(parts[nzchar(parts)], collapse = ", ")
    if (nzchar(txt(comments[i]))) label <- paste0(label, " - ", txt(comments[i]))
    label
  }, character(1))
}

#' Labels of all rows of a Liquid stocks table.
liquid_stock_labels <- function(df) {
  liquid_stock_label(df$conc, df$units, df$solvent, df$pH, df$date, df$comments)
}

#' Substances that have at least one liquid stock (alphabetical).
get_liquid_stock_substances <- function(db) {
  df <- db$data
  if (is.null(df) || nrow(df) == 0) return(character(0))
  u <- unique(df$substance)
  u[order(tolower(u))]
}

#' Stocks of one substance (name matched case-insensitively).
#' @return list(labels = character, data = data.frame)
get_liquid_stock_variants <- function(db, substance) {
  df <- db$data
  if (is.null(df) || nrow(df) == 0 || is.null(substance) || !nzchar(substance)) {
    return(list(labels = character(0), data = empty_liquid_stocks_df()))
  }
  sub <- df[tolower(df$substance) == tolower(trimws(substance)), , drop = FALSE]
  list(labels = liquid_stock_labels(sub), data = sub)
}

#' One stock by substance and label.
#' @return one-row data.frame, or NULL when not found.
get_liquid_stock <- function(db, substance, label) {
  v <- get_liquid_stock_variants(db, substance)
  idx <- match(label, v$labels)
  if (is.na(idx)) return(NULL)
  v$data[idx, , drop = FALSE]
}

# --- Editing -------------------------------------------------------------------

#' Check a new Liquid stocks entry.
#' @return error message, or NULL when the entry is valid
validate_liquid_stock <- function(substance, conc, units, pH = NA_real_) {
  if (is.null(substance) || !nzchar(trimws(substance))) return(tr("Substance name is required."))
  if (is.null(conc) || length(conc) != 1 || is.na(conc) || conc <= 0) {
    return(tr("Concentration must be a positive number."))
  }
  if (is.null(units) || !units %in% SOLUTION_CONC_UNITS) {
    return(tr("Unknown unit '{unit}'.", unit = units %||% ""))
  }
  if (units == "% v/v" && conc > 100) return(tr("A % v/v concentration cannot exceed 100%."))
  if (!is.null(pH) && length(pH) == 1 && !is.na(pH) && (pH < 0 || pH > 14)) {
    return(tr("pH must be between 0 and 14."))
  }
  NULL
}

#' Add a stock to the table, or edit one.
#' @param replace row number of the stock to overwrite; NULL adds a new one
#' @return list(data = updated table, label = stock label) or list(error = message)
add_liquid_stock <- function(df, substance, conc, units, solvent = "",
                             pH = NA_real_, date = "", comments = "", replace = NULL) {
  if (is.null(pH) || length(pH) == 0) pH <- NA_real_
  err <- validate_liquid_stock(substance, conc, units, pH)
  if (!is.null(err)) return(list(error = err))
  row <- data.frame(substance = trimws(substance), conc = as.numeric(conc),
                    units = units, solvent = trimws(solvent %||% ""),
                    pH = as.numeric(pH), date = trimws(date %||% ""),
                    comments = trimws(comments %||% ""), stringsAsFactors = FALSE)
  label <- liquid_stock_labels(row)
  others <- if (is.null(replace)) df else df[-replace, , drop = FALSE]
  if (label %in% get_liquid_stock_variants(list(data = others), row$substance)$labels) {
    return(list(error = tr("'{name}' already exists. Edit or remove it.",
                           name = paste(row$substance, label))))
  }
  list(data = sort_liquid_stocks(put_db_row(df, row, replace)), label = label)
}

#' Row number of a stock (by substance and label), NA when not found.
find_liquid_stock <- function(df, substance, label) {
  which(tolower(df$substance) == tolower(substance) & liquid_stock_labels(df) == label)[1]
}

#' Remove a stock (by substance and label) from the table.
#' @return the table without that stock (unchanged when not found)
remove_liquid_stock <- function(df, substance, label) {
  idx <- find_liquid_stock(df, substance, label)
  if (is.na(idx)) return(df)
  out <- df[-idx, , drop = FALSE]
  rownames(out) <- NULL
  out
}
