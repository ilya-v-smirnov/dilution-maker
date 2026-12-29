# ==============================================================================
# reagent_consumption.R
# Reagent consumption of a group of saved recipes: total volume of every
# stock (or mass of every dry substance) and of every diluent / solvent.
#
# Components are identified by name; a stock also by its concentration, so
# two stocks of one substance at different concentrations are listed apart.
# Order follows the recipe order of the group (first appearance): stocks /
# substances first, then diluents / solvents. Totals use the exact
# calculated amounts, not the rounded volumes shown in the instructions.
# ==============================================================================

#' Collapse the tab separators used in stock labels ("IgG\t\t\t(lot 7)")
clean_component_name <- function(x, fallback) {
  x <- trimws(gsub("[\t ]+", " ", x %||% ""))
  if (nzchar(x)) x else fallback
}

#' Components of one saved recipe (with the diluent of its dilution series).
#' @return data.frame(role, component, kind ("volume"|"mass"), amount);
#'   amount in L for volumes and in g for masses
recipe_components <- function(r) {
  own <- recipe_own_components(r)
  if (is.null(own) || is.null(r$series)) return(own)
  series_diluent <- sum(vapply(r$series$steps, function(s) max(s$diluent_L, 0), numeric(1)))
  name <- clean_component_name(r$series$diluent, tr("diluent"))
  # same liquid as the recipe's own diluent / solvent: same row (and role)
  same <- own$role %in% c("Diluent", "Solvent") & tolower(own$component) == tolower(name)
  role <- if (any(same)) own$role[same][1] else "Diluent"
  rbind(own, data.frame(role = role, component = name, kind = "volume",
                        amount = series_diluent, stringsAsFactors = FALSE))
}

#' Components of the recipe itself (without a dilution series)
recipe_own_components <- function(r) {
  r <- localized(r)
  ip <- r$input_parameters
  row <- function(role, component, kind, amount) {
    data.frame(role = role, component = component, kind = kind,
               amount = max(as.numeric(amount %||% NA_real_), 0),
               stringsAsFactors = FALSE)
  }
  stock_label <- function(name, val, unit) {
    paste0(clean_component_name(name, tr("unnamed solution")),
           " (", tr("stock"), " ", num_plain(val), " ", unit, ")")
  }
  diluent <- clean_component_name(ip$diluent, tr("diluent"))

  switch(r$scenario_type %||% "",
    single_dilution = rbind(
      row("Stock", stock_label(r$solution_name, ip$stock_concentration, ip$stock_unit),
          "volume", r$steps[[1]]$stock_volume_L),
      row("Diluent", diluent, "volume", r$steps[[1]]$diluent_volume_L)
    ),
    multistep_dilution = rbind(
      # only step 1 draws from the stock; every step consumes diluent
      row("Stock", stock_label(r$solution_name, ip$stock_concentration, ip$stock_unit),
          "volume", r$steps[[1]]$stock_volume_L),
      row("Diluent", diluent, "volume",
          sum(vapply(r$steps, function(s) max(s$diluent_volume_L, 0), numeric(1))))
    ),
    mw_based_preparation = rbind(
      row("Stock", stock_label(ip$substance %||% r$solution_name,
                               ip$original_stock_val %||% ip$stock_concentration,
                               ip$original_stock_unit %||% ip$stock_unit),
          "volume", r$steps[[1]]$stock_volume_L),
      row("Diluent", diluent, "volume", r$steps[[1]]$diluent_volume_L)
    ),
    dry_substance = rbind(
      row("Substance",
          clean_component_name(ip$substance_label %||% ip$substance, tr("unnamed substance")),
          "mass", r$technical_metadata$mass_g),
      row("Solvent", clean_component_name(ip$solvent, tr("solvent")), "volume",
          r$normalized_parameters$final_vol_L)
    ),
    # several stocks and powders, listed when the buffer was calculated
    buffer = r$technical_metadata$consumption,
    NULL
  )
}

#' Total consumption of a list of recipes (one recipe group).
#' @return data.frame(role, component, kind, amount, amount_fmt, n_recipes);
#'   zero rows for an empty group
reagent_consumption <- function(recipes) {
  empty <- data.frame(role = character(0), component = character(0), kind = character(0),
                      amount = numeric(0), amount_fmt = character(0),
                      n_recipes = integer(0), stringsAsFactors = FALSE)
  if (length(recipes) == 0) return(empty)

  parts <- lapply(seq_along(recipes), function(i) {
    d <- recipe_components(recipes[[i]])
    if (is.null(d) || nrow(d) == 0) return(NULL)
    d$recipe <- i
    d$key <- tolower(d$component)
    if (any(d$role == "Stock") && !identical(recipes[[i]]$scenario_type, "buffer")) {
      r <- recipes[[i]]
      ip <- r$input_parameters
      conc <- normalize_concentration(ip$original_stock_val %||% ip$stock_concentration,
                                      ip$original_stock_unit %||% ip$stock_unit)
      name <- clean_component_name(ip$substance %||% r$solution_name, "unnamed solution")
      # Keep the first recipe's display label, but group in g/L or mol/L.
      d$key[d$role == "Stock"] <- paste(tolower(name), conc$type, num_plain(conc$value),
                                        sep = "\r")
    }
    d
  })
  comp <- do.call(rbind, parts)
  if (is.null(comp) || nrow(comp) == 0) return(empty)

  # Names are matched case-insensitively ("PBS" = "pbs"); first spelling shown
  comp$key <- paste(comp$role, comp$key, comp$kind, sep = "\r")
  keys <- unique(comp$key)   # order of first appearance
  out <- do.call(rbind, lapply(keys, function(k) {
    d <- comp[comp$key == k, , drop = FALSE]
    data.frame(role = d$role[1], component = d$component[1], kind = d$kind[1],
               amount = sum(d$amount), n_recipes = length(unique(d$recipe)),
               stringsAsFactors = FALSE)
  }))

  # Solutes (stock / substance) before diluents / solvents; stable otherwise
  solute <- out$role %in% c("Stock", "Substance")
  out <- out[order(!solute, seq_len(nrow(out))), , drop = FALSE]
  out$amount_fmt <- ifelse(out$kind == "mass",
                           vapply(out$amount, format_mass, character(1)),
                           vapply(out$amount, format_volume, character(1)))
  rownames(out) <- NULL
  out[, c("role", "component", "kind", "amount", "amount_fmt", "n_recipes")]
}

#' Display table of a consumption summary (UI, Word and Excel export)
consumption_display_table <- function(cons) {
  tr_columns(data.frame(
    Name = cons$component,
    Total = cons$amount_fmt,
    Recipes = as.integer(cons$n_recipes),
    stringsAsFactors = FALSE
  ))
}
