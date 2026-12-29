# ==============================================================================
# dilution_series.R
# Dilution series prepared from a saved recipe (the "stock" of the series).
# Every solution of the series is made from the previous one:
#   n) <conc>: <volume of the previous solution> + <diluent> | DF: <total DF>
# Two ways to define the series:
#   - "factor":  fixed dilution factor f, number of dilutions n and the volume
#                that remains of every solution after the next one is taken.
#                All solutions have the same total volume T = V * f / (f - 1):
#                take T / f, add V of diluent.
#   - "targets": a list of decreasing concentrations and the minimum volume
#                that must remain of every solution; volumes are calculated
#                backwards from the last solution (total = minimum volume).
# The stock recipe must hold enough solution for the first transfer plus the
# remaining volume; the remaining volume can be waived when the stock recipe
# is only an intermediate solution, the first transfer itself never.
# The series is stored in the stock recipe (field `series`) and its text is
# appended to the recipe instruction (see recipe_text()).
# ==============================================================================

#' Header line of the series block in instructions
SERIES_HEADER <- "Dilution series:"

#' The solution a saved recipe produces, as the stock of a series.
#' @return list(conc_val, unit, conc_internal, conc_type, volume_L, diluent,
#'   base_df, label); base_df is the dilution factor of the recipe solution
#'   relative to the original stock (1 for a solution of a dry substance)
series_stock_info <- function(r) {
  r <- localized(r)
  ip <- r$input_parameters
  steps <- r$steps
  last <- if (length(steps) > 0) steps[[length(steps)]] else list()
  made_L <- function(s) s$prepared_L %||% (s$stock_volume_L + s$diluent_volume_L)

  info <- switch(r$scenario_type %||% "",
    single_dilution = ,
    mw_based_preparation = list(
      volume_L = made_L(last),
      diluent = ip$diluent,
      base_df = r$technical_metadata$dilution_factor %||% last$dilution_factor),
    multistep_dilution = list(
      volume_L = made_L(last),
      diluent = ip$diluent,
      base_df = r$technical_metadata$total_dilution_factor),
    dry_substance = list(
      volume_L = rounded_volume_L(r$normalized_parameters$final_vol_L),
      diluent = ip$solvent,
      base_df = 1),
    NULL)
  if (is.null(info)) stop(tr("This result cannot be used as the stock of a series."))

  norm <- normalize_concentration(ip$target_concentration, ip$target_unit)
  # Name of an unnamed solution
  first_line <- if (identical(r$scenario_type, "dry_substance")) tr("substance")
                else if (r$scenario_type %in% c("single_dilution", "multistep_dilution"))
                  paste(tr("solution"), tr("in"), ip$diluent)   # their first line has concentrations
                else strsplit(localized(r)$instruction_text %||% "", "\n", fixed = TRUE)[[1]][1]
  c(info, list(
    conc_val = ip$target_concentration,
    unit = ip$target_unit,
    conc_internal = norm$value,
    conc_type = norm$type,
    label = clean_component_name(r$solution_name, first_line %||% tr("solution"))
  ))
}

#' Choice label of a saved recipe in the stock list, e.g.
#' "50 nM Dextran-647 \u2014 4 ml (MW-Based)"
series_stock_choice_label <- function(r) {
  s <- tryCatch(series_stock_info(r), error = function(e) NULL)
  if (is.null(s)) return(NA_character_)
  type <- unname(tr(RECIPE_SHORT_LABELS[r$scenario_type])) %||% r$scenario_type
  paste0(num_plain(s$conc_val), " ", s$unit, " ", s$label, " \u2014 ",
         format_volume(s$volume_L), " (", type,
         if (!is.null(r$series)) paste0(", ", tr("has a series")) else "", ")")
}

#' Saved recipes usable as a series stock: named vector memory_id -> label,
#' grouped by recipe type (list of named vectors, as selectInput() expects)
series_stock_choices <- function(memory) {
  out <- list()
  for (sc in unname(RECIPE_SCENARIOS)) {
    recs <- memory[[sc]]
    if (length(recs) == 0) next
    ids <- vapply(recs, function(r) r$memory_id %||% "", character(1))
    labels <- vapply(recs, series_stock_choice_label, character(1))
    ok <- nzchar(ids) & !is.na(labels)
    if (!any(ok)) next
    out[[tr(scenario_display_name(sc))]] <- stats::setNames(ids[ok], labels[ok])
  }
  out
}

#' Find a saved recipe by memory_id (NULL if absent)
find_recipe <- function(memory, memory_id) {
  for (sc in names(memory)) {
    for (r in memory[[sc]]) if (identical(r$memory_id, memory_id)) return(r)
  }
  NULL
}

#' Calculate a dilution series from a saved recipe.
#'
#' @param stock_recipe saved recipe used as the stock
#' @param mode "factor" or "targets"
#' @param factor dilution factor per step (> 1), mode "factor"
#' @param n_dilutions number of solutions to prepare (>= 1), mode "factor"
#' @param targets decreasing concentrations, mode "targets"
#' @param target_unit unit of `targets` (same kind as the stock; default the
#'   stock's unit)
#' @param volume,volume_unit volume that must remain of every solution after
#'   the next one is taken (mode "factor": exact remaining volume;
#'   mode "targets": minimum remaining volume, also the volume of the last
#'   solution)
#' @param diluent diluent name (default the stock recipe's diluent)
#' @param ignore_insufficient do not require the remaining volume of the
#'   stock recipe (it is only an intermediate); the transfer to dilution 2
#'   must still fit into the prepared volume
#' @param precision volume precision settings (see format_volume_precise())
#' @return series object: list(mode, stock_id, diluent, unit, steps, lines,
#'   lines_pipettes, stock_required_L, stock_available_L, insufficient,
#'   warnings, input_parameters, precision)
calculate_dilution_series <- function(stock_recipe, mode = c("factor", "targets"),
                                      factor = NULL, n_dilutions = NULL,
                                      targets = NULL, target_unit = NULL,
                                      volume, volume_unit,
                                      diluent = NULL,
                                      ignore_insufficient = FALSE,
                                      precision = NULL) {
  mode <- match.arg(mode)
  if (is.null(precision)) precision <- default_precision()
  stock <- series_stock_info(stock_recipe)
  diluent <- trimws(diluent %||% "")
  if (!nzchar(diluent)) diluent <- stock$diluent %||% tr("diluent")

  num_ok <- function(x) is.numeric(x) && length(x) == 1 && !is.na(x) && is.finite(x)
  if (!num_ok(volume) || volume <= 0) {
    stop(tr(if (mode == "factor") "Remaining volume must be greater than zero."
            else "Minimum remaining volume must be greater than zero."))
  }
  vol_L <- normalize_volume(volume, volume_unit)$value

  if (mode == "factor") {
    if (!num_ok(factor) || factor <= 1) stop(tr("Dilution factor must be greater than 1."))
    if (!num_ok(n_dilutions) || n_dilutions < 1 || n_dilutions != round(n_dilutions)) {
      stop(tr("Number of dilutions must be a whole number of at least 1."))
    }
    if (n_dilutions > MAX_SERIES_SIZE) {
      stop(tr("Number of dilutions must not exceed {max}.", max = MAX_SERIES_SIZE))
    }
    unit <- stock$unit
    k <- seq_len(n_dilutions)
    conc_vals <- stock$conc_val / factor^k
    conc_text <- vapply(conc_vals, sig3, character(1))
    total_L <- rep(vol_L * factor / (factor - 1), n_dilutions)
    transfer_L <- total_L / factor
    step_df <- rep(factor, n_dilutions)
  } else {
    unit <- target_unit %||% stock$unit
    if (!nzchar(unit)) unit <- stock$unit
    if (get_conc_type(unit) != stock$conc_type) {
      stop(tr(if (stock$conc_type == "molar")
                "Target concentrations must be molar concentrations, like the stock ({unit})."
              else "Target concentrations must be mass concentrations, like the stock ({unit}).",
              unit = stock$unit))
    }
    if (!is.numeric(targets) || length(targets) == 0 || any(is.na(targets)) ||
        any(targets <= 0)) {
      stop(tr("Target concentrations must be positive numbers."))
    }
    if (length(targets) > MAX_SERIES_SIZE) {
      stop(tr("At most {max} target concentrations.", max = MAX_SERIES_SIZE))
    }
    conc_internal <- vapply(targets, function(x) normalize_concentration(x, unit)$value,
                            numeric(1))
    chain <- c(stock$conc_internal, conc_internal)
    rel_tol <- 1e-9
    higher <- which(chain[-1] >= chain[-length(chain)] * (1 - rel_tol))
    if (length(higher) > 0) {
      i <- higher[1]
      prev <- if (i == 1) paste0(tr("the stock"), " (", num_plain(stock$conc_val), " ", stock$unit, ")")
              else paste0(num_plain(targets[i - 1]), " ", unit)
      stop(tr("Target concentrations must decrease: {conc} is not lower than {prev}.",
              conc = paste(num_plain(targets[i]), unit), prev = prev))
    }
    n_dilutions <- length(targets)
    conc_vals <- targets
    conc_text <- vapply(targets, num_plain, character(1))
    step_df <- chain[-length(chain)] / chain[-1]
    # backwards: the last solution is just the minimum volume; every other
    # one must also hold what the next solution takes from it
    total_L <- numeric(n_dilutions)
    transfer_L <- numeric(n_dilutions)
    total_L[n_dilutions] <- vol_L
    for (i in rev(seq_len(n_dilutions))) {
      transfer_L[i] <- total_L[i] / step_df[i]
      if (i > 1) total_L[i - 1] <- vol_L + transfer_L[i]
    }
  }

  diluent_L <- total_L - transfer_L
  cum_df <- (stock$base_df %||% 1) * cumprod(step_df)
  remains_L <- total_L - c(transfer_L[-1], 0)

  # Check what the instructions actually dispense. Keep exact volumes for
  # the concentration calculation and consumption totals.
  takes <- lapply(transfer_L, format_volume_precise, precision = precision, role = "stock")
  adds <- lapply(diluent_L, format_volume_precise, precision = precision, role = "diluent")
  take_L <- vapply(takes, `[[`, numeric(1), "rounded_L")
  add_L <- vapply(adds, `[[`, numeric(1), "rounded_L")
  zero <- which(take_L <= 0 | add_L <= 0)
  if (length(zero)) {
    stop(tr("Dilution {n}: a volume rounds to zero. Increase the volumes or change the precision.",
            n = zero[1] + 1))
  }
  prepared_L <- take_L + add_L
  next_L <- c(take_L[-1], 0)
  left_L <- prepared_L - next_L
  short <- which(prepared_L < next_L * (1 - 1e-9))
  if (length(short)) {
    i <- short[1]
    stop(tr(paste("After rounding, dilution {n} makes {made} but dilution {next_n} takes {taken}.",
                  "Increase the volumes or change the precision."),
            n = i + 1, made = format_volume(prepared_L[i]), next_n = i + 2,
            taken = takes[[i + 1]]$text))
  }

  # Enough stock for the first transfer plus the remaining volume? The
  # transfer itself must always fit; only the remaining volume may be waived
  stock_required_L <- take_L[1] + vol_L
  stock_available_L <- stock$volume_L
  if (stock_available_L < take_L[1] * (1 - 1e-9)) {
    stop(tr(paste(
      "Not enough stock solution: {have} prepared, but dilution 2 alone takes {taken}.",
      "Prepare more stock or reduce the volumes of the series."),
      have = format_volume(stock_available_L), taken = takes[[1]]$text))
  }
  insufficient <- stock_available_L < stock_required_L * (1 - 1e-9)
  if (insufficient && !isTRUE(ignore_insufficient)) {
    stop(tr(paste(
      "Not enough stock solution: {have} prepared, but {needed} is needed ({taken} for dilution 2",
      "+ {remain} to remain). Prepare more stock, or tick \u201cIgnore insufficient stock",
      "volume\u201d if the stock is only an intermediate solution."),
      have = format_volume(stock_available_L), needed = format_volume(stock_required_L),
      taken = takes[[1]]$text, remain = format_volume(vol_L)))
  }

  # Displayed volumes and warnings
  warnings <- character(0)
  steps <- lapply(seq_len(n_dilutions), function(i) {
    take_fv <- takes[[i]]
    dil_fv <- adds[[i]]
    list(number = i + 1,
         conc_val = conc_vals[i], conc_text = conc_text[i],
         transfer_L = transfer_L[i], diluent_L = diluent_L[i],
         total_L = total_L[i], remains_L = remains_L[i],
         prepared_L = prepared_L[i], left_L = max(0, left_L[i]),
         step_df = step_df[i], dilution_factor = cum_df[i],
         transfer_fv = take_fv, diluent_fv = dil_fv)
  })
  for (s in steps) {
    if (s$left_L < vol_L * (1 - 1e-9)) {
      warnings <- c(warnings, tr(paste(
        "Dilution {n}: after rounding, {left} remains, below the requested {wanted}.",
        "Increase the volumes or change the precision."),
        n = s$number, left = format_volume_sig(s$left_L, 10),
        wanted = format_volume_sig(vol_L, 10)))
    }
    if (is_pipette_mode(precision)) {
      warnings <- c(warnings, s$transfer_fv$warning, s$diluent_fv$warning)
    } else {
      warnings <- c(warnings, pipetting_warnings(s$transfer_L))
    }
  }
  if (insufficient) {
    warnings <- c(warnings, tr(
      "Stock volume check ignored: {have} prepared, {needed} needed (stock used as an intermediate).",
      have = format_volume(stock_available_L), needed = format_volume(stock_required_L)))
  }
  warnings <- unique(warnings[nzchar(warnings)])

  build_lines <- function(show_pipettes) {
    vapply(steps, function(s) {
      take <- if (show_pipettes) volume_with_pipette(s$transfer_fv) else s$transfer_fv$text
      dil  <- if (show_pipettes) volume_with_pipette(s$diluent_fv) else s$diluent_fv$text
      paste0("\t", s$number, ") ", s$conc_text, " ", unit, ": ", take, " + ", dil, " ",
             diluent, " | DF: ", format_df(s$dilution_factor))
    }, character(1))
  }

  list(
    mode = mode,
    stock_id = stock_recipe$memory_id,
    diluent = diluent,
    unit = unit,
    steps = steps,
    lines = build_lines(FALSE),
    lines_pipettes = build_lines(TRUE),
    stock_required_L = stock_required_L,
    stock_available_L = stock_available_L,
    insufficient = insufficient,
    warnings = warnings,
    input_parameters = list(
      mode = mode, factor = factor, n_dilutions = n_dilutions,
      targets = if (mode == "targets") targets else NULL,
      target_unit = unit, volume = volume, volume_unit = volume_unit,
      diluent = diluent, ignore_insufficient = isTRUE(ignore_insufficient)),
    precision = precision_summary(precision)
  )
}

#' Text block of a series ("Dilution series:" and one line per solution)
dilution_series_text <- function(series, show_pipettes = TRUE) {
  series <- localized(series)
  lines <- if (isTRUE(show_pipettes)) series$lines_pipettes else series$lines
  paste(c(tr(SERIES_HEADER), lines), collapse = "\n")
}

#' Store a series in its stock recipe (replaces an earlier series)
attach_series <- function(memory, memory_id, series) {
  for (sc in names(memory)) {
    ids <- vapply(memory[[sc]], function(r) r$memory_id %||% "", character(1))
    idx <- match(memory_id, ids)
    if (!is.na(idx)) {
      series$saved_at <- Sys.time()
      memory[[sc]][[idx]]$series <- series
      return(memory)
    }
  }
  stop(tr("The stock result is no longer in memory."))
}

#' Remove the series of a recipe
remove_series <- function(memory, memory_id) {
  for (sc in names(memory)) {
    ids <- vapply(memory[[sc]], function(r) r$memory_id %||% "", character(1))
    idx <- match(memory_id, ids)
    if (!is.na(idx)) {
      memory[[sc]][[idx]]$series <- NULL
      return(memory)
    }
  }
  memory
}

#' Warnings of a recipe including those of its series
recipe_warnings <- function(r) {
  unique(c(localized(r)$warnings, localized(r$series)$warnings))
}

#' Details table of a series (UI)
dilution_series_table <- function(series) {
  tr_columns(data.frame(
    `#` = vapply(series$steps, function(s) paste0(s$number, ")"), character(1)),
    Concentration = vapply(series$steps, function(s) paste(s$conc_text, series$unit),
                           character(1)),
    Take = vapply(series$steps, function(s) s$transfer_fv$text, character(1)),
    Diluent = vapply(series$steps, function(s) s$diluent_fv$text, character(1)),
    Total = vapply(series$steps, function(s) format_volume(s$prepared_L), character(1)),
    Remains = vapply(series$steps, function(s) format_volume(s$left_L), character(1)),
    `Step DF` = vapply(series$steps, function(s) format_df(s$step_df), character(1)),
    DF = vapply(series$steps, function(s) format_df(s$dilution_factor), character(1)),
    check.names = FALSE, stringsAsFactors = FALSE
  ))
}
