# ==============================================================================
# buffer_preparation.R
# Prepares a buffer recipe (see R/buffer_recipes.R) for the Buffers &
# Solutions tab: from volume, concentration factor, pH and the reagent chosen
# for every component to masses, volumes and step-by-step instructions.
#
# Every component is taken from a *source*. component_sources() lists the
# sources available for it; a source has a key (used by the UI) and a type:
#   dry      powder from the substance databases, or a substance that is not
#            in them (its MW is then entered by hand)
#   neat     undiluted liquid, for % v/v components (Tween-20, FBS, glycerol)
#   stock    a liquid stock (R/liquid_stocks.R)
#   recipe   another recipe, prepared first (nested recipe)
#   general  the recipe as written: pure substance, no particular reagent
#
# Required amounts are kept per litre of the solution being prepared:
#   molar mol/L | mass g/L (1% w/v = 10 g/L) | vv ml per 100 ml | x | activity U/ml
# ==============================================================================

SMALLEST_WEIGHABLE_G <- 1e-3     # below: hard to weigh, use a liquid stock
SMALLEST_PIPETTED_L  <- 1e-6     # below: unreliable pipetting

CHECKLIST_HEADER <- "Reagents to collect:"

#' Concentration in internal units: list(kind, value)
solution_conc <- function(value, unit) {
  if (is_molar_conc(unit)) return(list(kind = "molar", value = molar_conc_to_molL(value, unit)))
  if (is_mass_conc(unit)) return(list(kind = "mass", value = mass_conc_to_gL(value, unit)))
  switch(unit,
    "% w/v" = list(kind = "mass", value = value * 10),
    "% v/v" = list(kind = "vv", value = value),
    "x"     = list(kind = "x", value = value),
    "U/ml"  = list(kind = "activity", value = value),
    stop(tr("Unknown unit '{unit}'.", unit = unit)))
}

# --- Sources ----------------------------------------------------------------------

#' Molecular weight of a substance: from the databases (any sheet, name
#' matched case-insensitively), else entered by hand (named vector), else NA.
substance_mw <- function(name, substances_db, manual_mw = numeric(0)) {
  all <- substances_db$all
  hit <- which(tolower(trimws(all$substance)) == tolower(trimws(name)) & !is.na(all$MW))
  if (length(hit) > 0) return(all$MW[hit[1]])
  m <- match(tolower(trimws(name)), tolower(names(manual_mw)))
  if (is.na(m) || is.na(manual_mw[[m]]) || manual_mw[[m]] <= 0) NA_real_ else manual_mw[[m]]
}

#' Sources available for one component, best first: the substance of the
#' recipe before its alternatives, and for each the lab's own (Custom)
#' powders, Common powders, then liquid stocks.
#' @param item one component row (see recipe_item())
#' @param dbs list(substances, liquid_stocks, recipes)
#' @param mode "reagents" (from the databases) or "general"
#' @return list of sources: list(key, type, label (shown in the choice), name
#'   (used in the instruction, when shorter), substance, mw, purity, ...)
component_sources <- function(item, dbs, mode = "reagents") {
  main <- item$substance
  given <- recipe_solution_sources(item)
  if (identical(mode, "general")) {
    pure <- list(key = "general", type = "general", name = main, substance = main,
                 label = if (length(given) > 0) tr("{name}, pure substance", name = main) else main,
                 purity = NA_real_)
    return(c(if (item$form != "liquid" || length(given) == 0) list(pure), given))
  }
  kind <- solution_conc(1, item$units)$kind
  out <- list()
  add <- function(...) out[[length(out) + 1]] <<- list(...)

  for (name in unique(c(main, split_alternatives(item$alternatives)))) {
    # Nested recipe: ready-made (a liquid stock, below) or prepared first
    is_recipe <- name %in% dbs$recipes$recipes$recipe
    may_weigh <- item$form != "liquid" && kind %in% c("molar", "mass") && !is_recipe

    found <- FALSE
    if (may_weigh) {
      for (sheet in rev(dbs$substances$sheet_names)) {
        df <- dbs$substances[[sheet]]
        rows <- which(tolower(trimws(df$substance)) == tolower(name))
        labels <- sheet_labels(df)
        for (i in rows) {
          e <- lookup_substance_entry(dbs$substances, sheet, labels[i])
          add(key = paste("dry", sheet, e$label, sep = "|"), type = "dry",
              label = tr("{name}, powder", name = e$label), name = e$label, substance = name,
              mw = e$MW, purity = e$purity, entry = e, sheet = sheet)
          found <- TRUE
        }
      }
    }
    if (kind == "vv" && !is_recipe) {
      # Liquids recorded in Custom substances (supplier, location), else by name
      custom <- dbs$substances[["Custom substances"]]
      own <- sheet_labels(custom)[which(tolower(trimws(custom$substance)) == tolower(name))]
      for (label in own) {
        add(key = paste("neat", name, label, sep = "|"), type = "neat",
            label = tr("{name} (undiluted)", name = label), name = label, substance = name,
            entry = lookup_substance_entry(dbs$substances, "Custom substances", label),
            sheet = "Custom substances")
      }
      if (length(own) == 0) {
        add(key = paste0("neat|", name), type = "neat", label = tr("{name} (undiluted)", name = name),
            name = name, substance = name)
      }
    }
    if (item$form != "dry") {
      v <- get_liquid_stock_variants(dbs$liquid_stocks, name)
      for (i in seq_along(v$labels)) {
        s <- v$data[i, ]
        if (!s$units %in% SOLUTION_CONC_UNITS) next
        if (!units_match_stock(item$units, s$units)) next
        if (name == main) {      # listed here with its details
          given <- Filter(function(g) g$conc != s$conc || g$units != s$units, given)
        }
        add(key = paste("stock", name, v$labels[i], sep = "|"), type = "stock",
            label = paste0(tr("{name} stock", name = name), ", ", v$labels[i]), substance = name,
            conc = s$conc, units = s$units, solvent = s$solvent)
      }
    }
    if (is_recipe && kind %in% c("x", "vv")) {
      h <- get_recipe_header(dbs$recipes, name)
      spec <- recipe_factors(h)
      factors <- if (is.null(spec$error)) spec$values else h$factor
      # "x" says how concentrated the recipe is in the mixture; % v/v means
      # the buffer as it is used (1x)
      factors <- if (kind == "vv") working_factor(h) else unique(c(h$factor, factors))
      for (f in factors) {
        add(key = paste("recipe", name, num_plain(f), sep = "|"), type = "recipe",
            label = tr("Prepare {name} from its recipe",
                       name = paste0(name, " (", num_plain(f), "x)")),
            name = paste0(name, " (", num_plain(f), "x)"), substance = name, factor = f)
      }
    }
    # Not in the databases: weigh it anyway, with an MW entered by hand
    if (may_weigh && !found) {
      add(key = paste0("dry||", name), type = "dry",
          label = tr("{name}, powder (not in databases)", name = name), name = name,
          substance = name, mw = NA_real_, purity = NA_real_)
    }
  }
  out <- c(out, given)
  if (item$form == "liquid" && length(out) > 1) {
    # The stock the recipe is written for (1 M NaOH) before other ones (5 M)
    sol <- parse_solutions(item$solutions)
    as_written <- vapply(out, function(s) {
      s$type == "stock" && s$substance == main && is.null(sol$error) &&
        any(sol$conc == s$conc & sol$units == s$units)
    }, logical(1))
    out <- c(out[as_written], out[!as_written])
  }
  out
}

#' Stock solutions named by the recipe itself (item$solutions), offered even
#' when they are not in Liquid stocks.
recipe_solution_sources <- function(item) {
  sol <- parse_solutions(item$solutions)
  if (!is.null(sol$error) || item$form == "dry") return(list())
  sol <- sol[vapply(sol$units, units_match_stock, logical(1), units = item$units), ]
  lapply(seq_len(nrow(sol)), function(i) {
    conc <- format_value_unit(sol$conc[i], sol$units[i])
    list(key = paste("solution", item$substance, conc, sep = "|"), type = "stock",
         label = tr("{name}, {conc} solution", name = item$substance, conc = conc),
         substance = item$substance,
         conc = sol$conc[i], units = sol$units[i], solvent = "")
  })
}

# --- Checklist of reagents to collect -------------------------------------------------

#' One line of the checklist: an empty box and what the databases say about
#' the reagent (all filled columns of Custom substances).
reagent_checklist_line <- function(src) {
  e <- src$entry
  part <- function(prefix, x) if (nzchar(x %||% "")) paste0(prefix, x)
  fields <- if (is.null(e)) {
    c(src$name %||% src$label,
      if (src$type %in% c("dry", "neat")) tr("not in Custom substances"))
  } else {
    c(e$substance, part("", e$supplier), part(paste0(tr("purity"), " "), format_purity(e$purity)),
      part("cat# ", e$cat), if (!is.na(e$MW)) paste(tr("MW"), num_plain(e$MW)),
      part(paste0(tr("location:"), " "), e$location),
      if (src$sheet != "Custom substances") tr("not in Custom substances"))
  }
  paste("\u2610", paste(fields, collapse = " | "))
}

is_plain_water <- function(solvent) {
  grepl("water|milli|^mq$|h2o|h\u2082o", tolower(trimws(solvent)))
}

#' Factor at which a recipe is used as it is: 1x, or its default factor when
#' it cannot be made as 1x.
working_factor <- function(h) {
  spec <- recipe_factors(h)
  if (is.null(spec$error) && spec_allows(spec, 1)) 1 else h$factor
}

#' Ways to get the solvent of a recipe: ready to use, diluted from a
#' concentrated liquid stock (e.g. 10x PBS), or prepared from its own recipe.
#' @return named list of list(key, type, label, ...); "ready" comes first
solvent_sources <- function(h, dbs, mode = "reagents") {
  out <- list(list(key = "ready", type = "ready", label = paste(tr("Ready to use:"), tr_data(h$solvent))))
  if (identical(mode, "general") || !nzchar(h$solvent)) return(out)
  v <- get_liquid_stock_variants(dbs$liquid_stocks, h$solvent)
  for (i in seq_along(v$labels)) {
    s <- v$data[i, ]
    if (s$units != "x" || is.na(s$conc) || s$conc <= 1) next
    stock_name <- paste0(tr("{name} stock", name = h$solvent), ", ", v$labels[i])
    out[[length(out) + 1]] <- list(key = paste0("stock|", v$labels[i]), type = "stock",
                                   label = tr("Dilute {name}", name = stock_name),
                                   name = stock_name, conc = s$conc, solvent = s$solvent)
  }
  own <- get_recipe_header(dbs$recipes, h$solvent)
  if (!is.null(own) && working_factor(own) == 1) {
    out[[length(out) + 1]] <- list(key = "prepare", type = "prepare",
                                   label = tr("Prepare {name} from its recipe", name = h$solvent))
  }
  out
}

#' 1x solvent diluted from its concentrated stock, in the shape of a result
#' of prepare_buffer() (the parts used for nested recipes).
dilute_solvent_stock <- function(name, src, vol_L) {
  stock_L <- vol_L / src$conc
  water <- if (nzchar(src$solvent %||% "")) src$solvent else tr("water")
  stock_name <- src$name
  list(
    solution_name = name, warnings = character(0),
    instruction_text = paste0(name, ", 1x, ", format_volume(vol_L), "\n1. ",
                              tr("Mix {stock_vol} {stock} with {solvent_vol} {solvent}",
                                 stock_vol = format_volume(stock_L), stock = stock_name,
                                 solvent_vol = format_volume(vol_L - stock_L), solvent = water)),
    technical_metadata = list(reagents = paste("\u2610", stock_name), consumption = data.frame(
      role = c("Stock", "Solvent"), component = c(stock_name, water), kind = "volume",
      amount = c(stock_L, vol_L - stock_L), stringsAsFactors = FALSE))
  )
}

#' The source with a given key, else the first one (NULL when there is none).
pick_source <- function(sources, key = NULL) {
  if (length(sources) == 0) return(NULL)
  keys <- vapply(sources, function(s) s$key, character(1))
  i <- if (is.null(key) || length(key) != 1) NA else match(key, keys)
  sources[[if (is.na(i)) 1 else i]]
}

# --- One component ------------------------------------------------------------------

#' Mass concentration (g/L) or molar concentration of a component expressed
#' for the chosen substance. The recipe states the amount of its own
#' substance; an alternative (another hydrate or salt) replaces it mole for
#' mole, so masses are converted through both molecular weights.
#' @return list(kind, value, needs_mw = names without MW, note)
convert_requirement <- function(req, item, src, to_kind, mw_of) {
  main <- item$substance
  same <- tolower(src$substance) == tolower(main)
  mw_src <- if (!is.null(src$mw) && !is.na(src$mw)) src$mw else mw_of(src$substance)
  value <- req$value
  note <- NULL

  if (req$kind == "mass" && !same) {
    mw_main <- mw_of(main)
    if (is.na(mw_main) || is.na(mw_src)) {
      note <- tr(paste("{name}: used instead of {main} at the same mass; without both molecular",
                       "weights (Custom substances) it cannot be converted mole for mole."),
                 name = src$substance, main = main)
    } else {
      value <- value * mw_src / mw_main
    }
  }
  if (req$kind != to_kind) {
    if (is.na(mw_src)) return(list(needs_mw = src$substance))
    value <- if (to_kind == "mass") value * mw_src else value / mw_src
  }
  list(kind = to_kind, value = value, note = note)
}

#' Amount of one component for the final volume.
#' @return list(role, name, kind ("mass"/"volume"/"none"), amount (g or L),
#'   pure_g, needs_mw, warnings, error, recipe_factor)
component_amount <- function(item, src, vol_L, factor, mw_of, use_purity = TRUE) {
  conc <- item$conc * if (isTRUE(item$scales)) factor else 1
  shown <- format_value_unit(conc, item$units)
  if (item$units == "% v/v" && conc > 100) {
    return(list(error = tr("{name}: {conc} is more than 100%. Choose a lower factor.",
                           name = item$substance, conc = shown)))
  }
  if (is.null(src)) {
    hint <- if (item$form == "dry") "" else
      paste0(" ", tr("Add one in Databases \u2192 Liquid stocks."))
    return(list(error = paste0(item$substance, " (", shown, "): ", tr("no suitable stock."), hint)))
  }
  req <- solution_conc(conc, item$units)
  base <- list(name = src$name %||% src$label, conc = shown, warnings = character(0))

  if (src$type == "stock") {
    st <- solution_conc(src$conc, src$units)
    r <- convert_requirement(req, item, src, st$kind, mw_of)
    if (!is.null(r$needs_mw)) return(c(base, list(needs_mw = r$needs_mw)))
    v <- vol_L * r$value / st$value
    w <- r$note
    if (nzchar(src$solvent %||% "") && !is_aqueous(src$solvent)) {
      w <- c(w, tr(paste("{name} stock is in {solvent}: the solution will contain about",
                         "{percent}% v/v {solvent}."),
                   name = src$substance, solvent = src$solvent, percent = sig3(100 * v / vol_L)))
    }
    base$warnings <- as.character(w)
    return(c(base, list(role = "Stock", kind = "volume", amount = v)))
  }
  if (src$type == "recipe") {
    # x: dilute the prepared factor; % v/v: that share of the volume
    share <- if (req$kind == "x") req$value / src$factor else req$value / 100
    return(c(base, list(role = "Stock", kind = "volume", amount = vol_L * share,
                        recipe = src$substance, recipe_factor = src$factor)))
  }
  if (req$kind == "vv") {
    return(c(base, list(role = "Stock", kind = "volume", amount = vol_L * req$value / 100)))
  }
  if (req$kind %in% c("x", "activity")) {      # general recipe: no stock is chosen
    base$warnings <- tr(paste("{name}: the volume depends on the stock; switch to 'My reagents'",
                              "to calculate it."), name = item$substance)
    return(c(base, list(role = "Stock", kind = "none", amount = NA_real_)))
  }
  r <- convert_requirement(req, item, src, "mass", mw_of)
  if (!is.null(r$needs_mw)) return(c(base, list(needs_mw = r$needs_mw)))
  pure <- r$value * vol_L
  purity <- if (isTRUE(use_purity) && !is.na(src$purity %||% NA_real_)) src$purity else 100
  base$warnings <- as.character(r$note)
  c(base, list(role = "Substance", kind = "mass", amount = pure / (purity / 100),
               pure_g = pure, purity = purity))
}

is_aqueous <- function(solvent) {
  is_plain_water(solvent) | grepl("buffer|pbs|tbs", tolower(trimws(solvent)))
}

format_amount <- function(kind, amount) {
  switch(kind, mass = format_mass(amount), volume = format_volume(amount), "\u2014")
}

# --- The whole recipe ---------------------------------------------------------------

#' Default pH of a specification: the recipe's own default (`preferred`) when
#' it has one, else the only or first value, or the middle of a range (to 0.1).
default_ph <- function(spec, preferred = NA_real_) {
  if (spec_allows(spec, preferred)) return(preferred)
  if (spec$kind != "range") return(spec$values[1])
  mid <- round(mean(spec$values), 1)
  if (spec_allows(spec, mid)) mid else spec$values[1]
}

#' Prepare a recipe.
#' @param db buffer recipes database; `dbs` = list(substances, liquid_stocks, recipes)
#' @param recipe recipe name
#' @param volume,volume_units final volume
#' @param factor concentration factor (NULL = the recipe's default)
#' @param ph named list/vector: item position -> chosen pH (missing = default)
#' @param sources named list/vector: item position -> source key (missing = first)
#' @param mode "reagents" or "general" (as written, 100% purity)
#' @param use_purity correct weighed masses for purity
#' @param manual_mw named numeric: substance -> MW, for substances without one
#' @param solvent_source key of one of solvent_sources() (unknown = ready)
#' @param parents recipes being prepared above this one (stops self-nesting)
#' @return a result object (scenario_type "buffer") for display, memory and
#'   export, or list(errors = character, needs_mw = character)
prepare_buffer <- function(dbs, recipe, volume, volume_units, factor = NULL,
                           ph = list(), sources = list(), mode = "reagents",
                           use_purity = TRUE, manual_mw = numeric(0),
                           solvent_source = "ready", parents = character(0)) {
  fail <- function(msg, needs_mw = character(0)) {
    list(errors = unique(msg), needs_mw = unique(needs_mw))
  }
  h <- get_recipe_header(dbs$recipes, recipe)
  if (is.null(h)) return(fail(tr("Recipe '{name}' not found.", name = recipe)))
  if (recipe %in% parents) {
    return(fail(tr("Recipe '{name}' uses itself (directly or through another recipe).",
                   name = recipe)))
  }
  if (is.null(volume) || length(volume) != 1 || is.na(volume) || volume <= 0) {
    return(fail(tr("Final volume must be a positive number.")))
  }
  spec <- recipe_factors(h)
  if (!is.null(spec$error)) return(fail(spec$error))
  factor <- factor %||% h$factor
  if (!spec_allows(spec, factor)) {
    return(fail(tr("Factor must be {values}.", values = describe_spec(spec, "x"))))
  }

  items <- get_recipe_items(dbs$recipes, recipe)
  vol_L <- volume_to_L(volume, volume_units)
  mw_of <- function(name) substance_mw(name, dbs$substances, manual_mw)
  errors <- character(0); needs_mw <- character(0); warnings <- character(0)
  amounts <- vector("list", nrow(items))
  ph_text <- character(nrow(items))
  reagents <- character(0)   # checklist lines
  subs <- list()          # nested recipes to prepare first

  add_sub <- function(name, amount_L, f) {
    res <- prepare_buffer(dbs, name, L_to_volume(amount_L, "ml"), "ml", factor = f,
                          mode = mode, use_purity = use_purity, manual_mw = manual_mw,
                          parents = c(parents, recipe))
    if (length(res$errors) > 0 || length(res$needs_mw) > 0) {
      errors <<- c(errors, if (length(res$errors) > 0) paste0(name, ": ", res$errors))
      needs_mw <<- c(needs_mw, res$needs_mw)
    } else {
      subs[[length(subs) + 1]] <<- res
    }
  }

  for (i in seq_len(nrow(items))) {
    it <- items[i, ]
    if (it$type == "component") {
      src <- pick_source(component_sources(it, dbs, mode), sources[[as.character(i)]])
      a <- component_amount(it, src, vol_L, factor, mw_of, use_purity)
      if (!is.null(a$error)) { errors <- c(errors, a$error); next }
      if (!is.null(a$needs_mw)) { needs_mw <- c(needs_mw, a$needs_mw); next }
      a$note <- tr_data(it$text)
      amounts[[i]] <- a
      warnings <- c(warnings, a$warnings)
      if (a$kind == "mass" && a$amount < SMALLEST_WEIGHABLE_G) {
        warnings <- c(warnings, tr(paste(
          "{name}: {mass} is too little to weigh reliably.",
          "Use a liquid stock or a larger volume."),
          name = a$name, mass = format_mass(a$amount)))
      }
      if (a$kind == "volume" && a$amount < SMALLEST_PIPETTED_L) {
        warnings <- c(warnings, tr(paste(
          "{name}: {vol} is too little to pipette reliably.",
          "Use a more dilute stock or a larger volume."),
          name = a$name, vol = format_volume(a$amount)))
      }
      if (!is.null(a$recipe)) add_sub(a$recipe, a$amount, a$recipe_factor)
      else reagents <- c(reagents, reagent_checklist_line(src))
    } else if (it$type == "ph") {
      ps <- parse_ph_targets(it$ph_targets)
      if (!is.null(ps$error)) { errors <- c(errors, ps$error); next }
      val <- ph[[as.character(i)]] %||% default_ph(ps, it$ph_default)
      if (!spec_allows(ps, val)) {
        errors <- c(errors, tr("pH must be {values}.", values = describe_spec(ps)))
        next
      }
      ph_text[i] <- num_plain(val)
    }
  }

  liquids_L <- sum(vapply(amounts, function(a) {
    if (identical(a$kind, "volume")) a$amount else 0
  }, numeric(1)))
  if (liquids_L > vol_L * (1 + 1e-9)) {
    errors <- c(errors, tr(paste(
      "The liquid components take {liquids}, more than the final volume ({total}).",
      "Use more concentrated stocks or powders, or a lower factor."),
      liquids = format_volume(liquids_L), total = format_volume(vol_L)))
  }
  if (length(errors) > 0 || length(needs_mw) > 0) return(fail(errors, needs_mw))

  # Solvent: at the start a share of the final volume (less when the liquid
  # components would not leave room for it); in total what they leave free
  solvent <- if (nzchar(h$solvent)) tr_data(h$solvent) else tr("solvent")
  solvent_L <- vol_L - liquids_L
  pct <- h$start_pct / 100
  start_L <- if (pct * vol_L + liquids_L <= max(pct, 0.95) * vol_L) pct * vol_L else pct * solvent_L
  solvent_recipe <- h$solvent %in% dbs$recipes$recipes$recipe
  sol_src <- pick_source(solvent_sources(h, dbs, mode), solvent_source)
  if (solvent_L > 0 && sol_src$type == "prepare") {
    add_sub(h$solvent, solvent_L, 1)
    if (length(errors) > 0 || length(needs_mw) > 0) return(fail(errors, needs_mw))
  } else if (solvent_L > 0 && sol_src$type == "stock") {
    subs[[length(subs) + 1]] <- dilute_solvent_stock(h$solvent, sol_src, solvent_L)
  }
  if (solvent_recipe && factor > 1) {
    warnings <- c(warnings, tr(paste("The solvent ({solvent}) is not concentrated: only the",
                                     "components are {factor}x."),
                               solvent = h$solvent, factor = num_plain(factor)))
  }
  if (factor > 1 && any(items$type == "ph")) {
    warnings <- c(warnings, tr(paste("The pH is set in the {factor}x concentrate; check it again",
                                     "after dilution to 1x."), factor = num_plain(factor)))
  }
  warnings <- c(warnings, buffer_recipe_warnings(dbs$recipes, recipe),
                unlist(lapply(subs, function(s) {
                  if (length(s$warnings) > 0) paste0(s$solution_name, ": ", s$warnings)
                })))

  ph_used <- ph_text[nzchar(ph_text)]
  title <- paste0(recipe, ", ", num_plain(factor), "x",
                  if (length(ph_used) > 0) paste0(", pH ", paste(ph_used, collapse = " / ")),
                  ", ", num_plain(volume), " ", volume_units)
  steps <- buffer_steps(items, amounts, ph_text, h, solvent, start_L,
                        paste(num_plain(volume), volume_units))
  body <- c(paste0(seq_along(steps), ". ", steps),
            if (nzchar(h$storage)) paste(tr("Storage:"), tr_data(h$storage)),
            if (nzchar(h$notes)) paste(tr("Notes:"), tr_data(h$notes)))
  sub_text <- unlist(lapply(subs, function(s) {
    paste0(tr("First prepare"), " ", s$instruction_text, "\n")
  }))
  if (sol_src$type == "ready" && !is_plain_water(h$solvent)) {
    reagents <- c(reagents, paste("\u2610", solvent))
  }
  reagents <- unique(c(reagents, unlist(lapply(subs, function(s) s$technical_metadata$reagents))))
  # One checklist for everything, after the main recipe
  checklist <- if (identical(mode, "reagents") && length(parents) == 0 && length(reagents) > 0) {
    c("", tr(CHECKLIST_HEADER), reagents)
  }
  text <- paste(c(title, sub_text, if (length(subs) > 0) tr("Then {name}:", name = recipe), body,
                  checklist), collapse = "\n")

  list(
    scenario_type = "buffer",
    solution_name = recipe,
    instruction_text = text,
    input_parameters = list(
      recipe = recipe, group = h$group, factor = factor,
      target_concentration = factor, target_unit = "x",
      final_volume = volume, final_volume_unit = volume_units,
      ph = ph_used, solvent = solvent, mode = mode, use_purity = isTRUE(use_purity)
    ),
    normalized_parameters = list(target_conc_internal = factor, conc_type = "x",
                                 final_vol_L = vol_L),
    steps = as.list(steps),
    warnings = unique(warnings),
    technical_metadata = list(
      composition = buffer_composition(items, amounts, solvent, solvent_L),
      consumption = buffer_consumption(amounts, solvent, solvent_L, subs,
                                       solvent_prepared = sol_src$type != "ready"),
      reagents = reagents, start_volume_L = start_L, solvent_L = solvent_L, timestamp = Sys.time()
    )
  )
}

#' "1x or 10x", "7.2 to 7.4": allowed values in words
describe_spec <- function(spec, suffix = "") {
  v <- paste0(vapply(spec$values, num_plain, character(1)), suffix)
  if (spec$kind == "range") tr("from {low} to {high}", low = v[1], high = v[2])
  else paste(v, collapse = paste0(" ", tr("or"), " "))
}

#' Instruction steps: consecutive components form one step; sterilization
#' follows the last "bring to volume" step (or ends the list without one).
buffer_steps <- function(items, amounts, ph_text, h, solvent, start_L, volume_text) {
  start_at <- match("start", items$type)      # NA: the solvent is the first step
  steps <- if (is.na(start_at) && start_L > 0) {
    tr("Start with about {vol} {solvent}", vol = format_volume(start_L), solvent = solvent)
  } else character(0)
  sterilize <- switch(h$sterilization, filter = tr("Filter (0.22 \u00b5m)"),
                      autoclave = tr("Autoclave"), NULL)
  last_qs <- max(0, which(items$type == "qs"))
  comp <- items$type == "component"
  i <- 1
  while (i <= nrow(items)) {
    it <- items[i, ]
    if (comp[i]) {
      j <- i
      while (j < nrow(items) && comp[j + 1]) j <- j + 1
      lines <- vapply(amounts[i:j], function(a) {
        what <- if (a$kind == "none") tr("{name} to {conc}", name = a$name, conc = a$conc)
                else paste0(format_amount(a$kind, a$amount), " ", a$name, " (", a$conc, ")")
        if (nzchar(a$note)) what <- paste0(what, ", ", a$note)
        if (a$kind == "mass" && a$purity < 100) {
          what <- paste0(what, " ", tr("[purity-corrected; {mass} at 100%]",
                                       mass = format_mass(a$pure_g)))
        }
        paste("   -", what)
      }, character(1))
      any_mass <- any(vapply(amounts[i:j], function(a) a$kind == "mass", logical(1)))
      verb <- if (!any_mass) tr("Add:")
              else if (!is.na(start_at) && i < start_at) tr("Weigh:")     # no solvent yet
              else tr("Add and dissolve:")
      steps <- c(steps, paste(c(verb, lines), collapse = "\n"))
      i <- j
    } else if (it$type == "start") {
      if (i == start_at && start_L > 0) {
        steps <- c(steps, paste0(tr("Add {vol} {solvent}", vol = format_volume(start_L),
                                    solvent = solvent),
                                 if (nzchar(it$text)) paste0(" ", tr_data(it$text))))
      }
    } else if (it$type == "ph") {
      it$ph_targets <- ph_text[i]
      it$ph_default <- NA_real_
      it$titrant <- tr_data(it$titrant)
      steps <- c(steps, recipe_item_label(it))
    } else if (it$type == "qs") {
      steps <- c(steps, paste0(tr("Bring to {vol} with {solvent}", vol = volume_text,
                                  solvent = solvent),
                               if (nzchar(it$text)) paste0(" (", tr_data(it$text), ")")))
      if (i == last_qs) steps <- c(steps, sterilize)
    } else {
      steps <- c(steps, tr_data(it$text))
    }
    i <- i + 1
  }
  if (last_qs == 0) steps <- c(steps, sterilize)
  steps
}

#' Composition table (display and Excel export)
buffer_composition <- function(items, amounts, solvent, solvent_L) {
  idx <- which(items$type == "component")
  rows <- lapply(idx, function(i) {
    a <- amounts[[i]]
    data.frame(Component = items$substance[i], Concentration = a$conc, Reagent = a$name,
               Purity = if (a$kind != "mass") "" else format_purity(a$purity),
               Amount = format_amount(a$kind, a$amount), stringsAsFactors = FALSE)
  })
  tr_columns(do.call(rbind, c(rows, list(
    data.frame(Component = solvent, Concentration = "", Reagent = tr("to the final volume"),
               Purity = "", Amount = paste(tr("about"), format_volume(solvent_L)),
               stringsAsFactors = FALSE)))))
}

#' Reagents used, with nested recipes broken down to their own reagents.
#' Same columns as recipe_components() (R/reagent_consumption.R).
buffer_consumption <- function(amounts, solvent, solvent_L, subs = list(),
                               solvent_prepared = FALSE) {
  row <- function(role, component, kind, amount) {
    data.frame(role = role, component = component, kind = kind, amount = amount,
               stringsAsFactors = FALSE)
  }
  own <- lapply(amounts, function(a) {
    if (is.null(a) || a$kind == "none" || !is.null(a$recipe)) return(NULL)
    row(a$role, a$name, a$kind, a$amount)
  })
  do.call(rbind, c(own,
                   if (!solvent_prepared) list(row("Solvent", solvent, "volume", solvent_L)),
                   lapply(subs, function(s) s$technical_metadata$consumption)))
}
