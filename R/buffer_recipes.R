# ==============================================================================
# buffer_recipes.R
# Buffer recipes database for the Buffers & Solutions tab.
#
# File: data/private/buffer_recipes.xlsx, four sheets:
#   Groups   group                      (user-made groups, in display order)
#   Recipes  one row per recipe         (name, group, defaults, notes)
#   Items    the ordered steps of every recipe: components and actions
#   Built-in names of the built-in recipes the file has already received, so
#            that recipes added in a new version of the app appear once and
#            stay deleted when the user deletes them
#
# Item types:
#   component  substance (+ acceptable alternatives, e.g. hydrates), conc,
#              units, form (dry / liquid / both), scales with the
#              concentration factor or not, optional note (text);
#              `solutions`: stock solutions always offered besides the powder
#              ("10% w/v"), also when they are not in Liquid stocks
#   start      add the starting share of the solvent here, not as the first
#              step (e.g. after weighing the powder into a beaker)
#   ph         adjust pH: targets, default target, temperature, titrant
#   qs         bring to the final volume with the recipe's solvent
#   action     free text (filter, degas, add after autoclaving, ...)
# A component whose substance is the name of another recipe is a nested
# recipe (e.g. 10x PBS as a component).
#
# Allowed concentration factors (Recipes, `factors`) and pH targets (Items,
# `ph_targets`) are written the same way: one value ("7.4"), a set to choose
# from ("1; 10") or a range ("7.2-7.4", chosen in steps of 0.1); see
# parse_value_spec().
#
# The functions below are pure: they take the database (or a table) and
# return the updated one, or list(error = message). The UI saves the result.
# ==============================================================================

BUFFER_RECIPES_SHEETS <- c(groups = "Groups", recipes = "Recipes", items = "Items",
                           builtin = "Built-in")

RECIPE_ITEM_TYPES <- c("Component" = "component", "Starting solvent" = "start",
                       "Adjust pH" = "ph", "Bring to volume" = "qs", "Action / note" = "action")
COMPONENT_FORMS <- c("Dry or liquid stock" = "both", "Dry only" = "dry",
                     "Liquid stock only" = "liquid")
STERILIZATION_CHOICES <- c("None" = "", "Filter (0.22 \u00b5m)" = "filter",
                           "Autoclave" = "autoclave")

# Share of the final volume taken as solvent at the start; the rest is left
# for liquid stocks, the pH titrant and bringing to volume
DEFAULT_START_PCT <- 80

# --- Empty tables ---------------------------------------------------------------

empty_recipe_groups_df <- function() {
  data.frame(group = character(0), stringsAsFactors = FALSE)
}

empty_recipes_df <- function() {
  data.frame(
    recipe = character(0), group = character(0), description = character(0),
    volume = numeric(0), volume_units = character(0),
    factor = numeric(0), factors = character(0),
    solvent = character(0), start_pct = numeric(0), sterilization = character(0),
    storage = character(0), source = character(0), notes = character(0),
    stringsAsFactors = FALSE
  )
}

empty_recipe_items_df <- function() {
  data.frame(
    recipe = character(0), position = numeric(0), type = character(0),
    substance = character(0), alternatives = character(0),
    conc = numeric(0), units = character(0), form = character(0),
    solutions = character(0), scales = logical(0),
    ph_targets = character(0), ph_default = numeric(0), ph_temp = numeric(0),
    titrant = character(0),
    text = character(0),
    stringsAsFactors = FALSE
  )
}

#' One item row (fields not given are empty)
recipe_item <- function(type, substance = "", alternatives = "", conc = NA_real_,
                        units = "", form = "both", solutions = "", scales = TRUE,
                        ph_targets = "", ph_default = NA_real_, ph_temp = NA_real_,
                        titrant = "",
                        text = "", recipe = "", position = NA_real_) {
  data.frame(recipe = recipe, position = position, type = type,
             substance = substance, alternatives = alternatives,
             conc = as.numeric(conc), units = units, form = form,
             solutions = solutions, scales = as.logical(scales),
             ph_targets = ph_targets, ph_default = as.numeric(ph_default),
             ph_temp = as.numeric(ph_temp),
             titrant = titrant, text = text, stringsAsFactors = FALSE)
}

#' One recipe header row (fields not given take their defaults)
recipe_header <- function(recipe, group, description = "", volume = 1,
                          volume_units = "L", factor = 1, factors = "",
                          solvent = "Milli-Q water", start_pct = DEFAULT_START_PCT,
                          sterilization = "",
                          storage = "", source = "", notes = "") {
  data.frame(recipe = recipe, group = group, description = description,
             volume = as.numeric(volume), volume_units = volume_units,
             factor = as.numeric(factor), factors = factors,
             solvent = solvent, start_pct = as.numeric(start_pct),
             sterilization = sterilization,
             storage = storage, source = source, notes = notes,
             stringsAsFactors = FALSE)
}

empty_buffer_recipes_db <- function() {
  list(groups = character(0), recipes = empty_recipes_df(),
       items = empty_recipe_items_df())
}

# --- Built-in recipes -----------------------------------------------------------
# Written to the file when it is first created; recipes added here later are
# added once to existing files (see add_new_builtin_recipes()).

#' All built-in recipes: list(groups, recipes, items)
get_builtin_buffer_recipes <- function() {
  sets <- list(builtin_biacore_recipes(), builtin_cell_culture_recipes(),
               builtin_western_blotting_recipes())
  list(groups = vapply(sets, function(s) s$groups, character(1)),
       recipes = do.call(rbind, lapply(sets, function(s) s$recipes)),
       items = do.call(rbind, lapply(sets, function(s) s$items)))
}

#' Built-in recipes of the files written before the "Built-in" sheet
FIRST_BUILTIN_RECIPES <- c("HBS-EP+", "HBS-Ca")

#' Add the built-in recipes that a file has not received yet.
#' @param db cleaned database; a recipe of the user with the same name is kept
#' @param received names of the built-in recipes the file already received
add_new_builtin_recipes <- function(db, received) {
  b <- get_builtin_buffer_recipes()
  new <- b$recipes[!b$recipes$recipe %in% received &
                     !tolower(b$recipes$recipe) %in% tolower(db$recipes$recipe), , drop = FALSE]
  for (i in seq_len(nrow(new))) {
    h <- new[i, , drop = FALSE]
    g <- match(tolower(h$group), tolower(db$groups))
    if (is.na(g)) db$groups <- c(db$groups, h$group) else h$group <- db$groups[g]
    db$recipes <- rbind(db$recipes, h)
    db <- set_recipe_items(db, h$recipe, b$items[b$items$recipe == h$recipe, , drop = FALSE])
  }
  db
}

#' Steps of a built-in recipe: items in order, numbered
builtin_steps <- function(recipe, ...) {
  it <- rbind(...)
  it$recipe <- recipe
  it$position <- seq_len(nrow(it))
  it
}

#' Biacore: running buffers HBS-EP(+) and HBS-Ca, pH 7.4; sodium acetate and
#' MES coupling buffers, prepared as 100x
builtin_biacore_recipes <- function() {
  biacore <- "Biacore buffers"
  tween_note <- "HBS-EP: 0.005% Tween-20 / HBS-EP+: 0.05% Tween-20."
  hbs_items <- function(third) {
    rbind(
      recipe_item("component", "HEPES", conc = 10, units = "mM",
                  text = "free acid"),
      recipe_item("component", "NaCl", conc = 150, units = "mM"),
      third,
      recipe_item("component", "Sodium azide", conc = 0.05, units = "% w/v",
                  solutions = "10% w/v"),
      recipe_item("ph", ph_targets = "7.4", titrant = "NaOH"),
      recipe_item("component", "Tween-20", conc = 0.05, units = "% v/v",
                  text = "P20"),
      recipe_item("qs")
    )
  }
  ep <- hbs_items(recipe_item("component", "EDTA disodium dihydrate",
                                         alternatives = "EDTA", conc = 3, units = "mM"))
  ca <- hbs_items(recipe_item("component", "CaCl2", conc = 2, units = "mM"))
  ca <- rbind(ca, recipe_item("action",
    text = "Re-filter (0.22 \u00b5m) before use: micro-crystals of CaCO3 form on storage."))
  ep$recipe <- "HBS-EP+"
  ca$recipe <- "HBS-Ca"
  ep$position <- seq_len(nrow(ep))
  ca$position <- seq_len(nrow(ca))

  coupling_items <- function(recipe, substance, ph, titrant, note = "") {
    builtin_steps(recipe,
      recipe_item("component", substance, conc = 10, units = "mM", form = "dry", text = note),
      recipe_item("ph", ph_targets = ph, titrant = titrant),
      recipe_item("qs"))
  }
  acetate <- coupling_items("Sodium acetate buffer", "Sodium acetate", "4.0; 4.5; 5.0; 5.5",
                            "acetic acid or NaOH")
  # MES free acid is more acidic than the targets: NaOH, HCl only to go back
  mes <- coupling_items("MES coupling buffer", "MES", "5.0; 5.5; 6.0",
                        "NaOH (HCl if overshot)", note = "free acid")

  list(
    groups = biacore,
    recipes = rbind(
      recipe_header("HBS-EP+", biacore,
                    description = "Biacore running buffer: HEPES-buffered saline, EDTA, P20",
                    volume = 1, volume_units = "L", factor = 1, factors = "1; 10",
                    notes = paste("Prepare 1x or 10x solution.", tween_note)),
      recipe_header("HBS-Ca", biacore,
                    description = "Biacore running buffer with calcium (lectins)",
                    volume = 1, volume_units = "L", factor = 1, factors = "1",
                    notes = paste("Prepare 1x only. 0.5-5 mM CaCl2 works for most lectins.",
                                  tween_note)),
      # Less water at the start: the 100x concentrates take a lot of titrant
      # (about 33 ml glacial acetic acid per 100 ml of 1 M acetate at pH 4.0)
      recipe_header("Sodium acetate buffer", biacore,
                    description = "Coupling buffer: 10 mM sodium acetate, pH 4.0-5.5",
                    volume = 100, volume_units = "ml", factor = 100, factors = "1; 100",
                    start_pct = 50),
      recipe_header("MES coupling buffer", biacore,
                    description = "Coupling buffer: 10 mM MES, pH 5.0-6.0",
                    volume = 100, volume_units = "ml", factor = 100, factors = "1; 100",
                    start_pct = 70)
    ),
    items = rbind(ep, ca, acetate, mes)
  )
}

#' Cell culture: glycine (acid) wash, FACS buffer, paraformaldehyde fixative
builtin_cell_culture_recipes <- function() {
  group <- "Cell culture"
  action <- function(text) recipe_item("action", text = text)

  glycine <- builtin_steps("Glycine wash buffer",
    recipe_item("component", "Glycine", conc = 100, units = "mM", form = "dry",
                text = "free base"),
    recipe_item("component", "NaCl", conc = 150, units = "mM", form = "dry"),
    recipe_item("ph", ph_targets = "1.5-3.5", ph_default = 2,
                titrant = "HCl, adding the last 10% dropwise"),
    recipe_item("qs", text = "then re-check the pH"))

  facs <- builtin_steps("FACS buffer",
    recipe_item("component", "BSA", conc = 0.5, units = "% w/v", form = "dry"),
    recipe_item("component", "EDTA", conc = 2, units = "mM", form = "liquid",
                solutions = "0.5 M", text = "stock pH 8.0"),
    recipe_item("component", "Sodium azide", conc = 0.05, units = "% w/v", form = "liquid",
                solutions = "10% w/v"),
    recipe_item("qs"))

  # 1 M NaOH and 1 M HCl: 0.75 ml of each per litre
  pfa <- builtin_steps("3.4% PFA",
    recipe_item("component", "Paraformaldehyde", conc = 3.4, units = "% w/v", form = "dry",
                text = "into a suitable glass beaker"),
    recipe_item("start", text = "and a magnetic stir bar"),
    action("Cover the beaker with thick aluminium foil"),
    recipe_item("component", "NaOH", conc = 0.75, units = "mM", form = "liquid",
                solutions = "1 M", text = "to improve PFA solubility"),
    action(paste("Heat and stir the covered beaker in a chemical fume hood, monitoring",
                 "the temperature continuously")),
    action(paste("Once the PFA has dissolved, remove the beaker from the heat while",
                 "keeping it covered")),
    action("Allow the solution to cool until the beaker can be held comfortably in the hands"),
    recipe_item("component", "PBS", conc = 1, units = "x", form = "liquid", solutions = "10x"),
    action("Mix"),
    recipe_item("component", "HCl", conc = 0.75, units = "mM", form = "liquid",
                solutions = "1 M"),
    recipe_item("ph", ph_targets = "7.1-7.2", titrant = "1 M HCl, if needed"),
    action("Transfer the solution to a graduated cylinder of suitable volume"),
    recipe_item("qs"))

  list(
    groups = group,
    recipes = rbind(
      recipe_header("Glycine wash buffer", group,
                    description = "Acid wash: 100 mM glycine, 150 mM NaCl, pH 1.5-3.5",
                    volume = 1, volume_units = "L", factors = "1", sterilization = "filter"),
      recipe_header("FACS buffer", group,
                    description = "DPBS with 0.5% BSA, 2 mM EDTA and 0.05% sodium azide",
                    volume = 250, volume_units = "ml", factors = "1",
                    solvent = "DPBS without Ca2+/Mg2+", start_pct = 90),
      recipe_header("3.4% PFA", group,
                    description = "Paraformaldehyde in PBS for cell fixation, pH 7.1-7.2",
                    volume = 50, volume_units = "ml", factors = "1", start_pct = 75)
    ),
    items = rbind(glycine, facs, pfa)
  )
}

#' Western blotting: phosphatase inhibitor stocks
builtin_western_blotting_recipes <- function() {
  group <- "Western Blotting"
  action <- function(text) recipe_item("action", text = text)
  vanadate_name <- "200 mM Sodium orthovanadate stock"
  pyrophosphate_name <- "100 mM Sodium pyrophosphate stock"

  vanadate <- builtin_steps(vanadate_name,
    recipe_item("start", text = "to a heat-resistant glass beaker or flask"),
    recipe_item("component", "Sodium orthovanadate", conc = 200, units = "mM", form = "dry"),
    recipe_item("ph", ph_targets = "10.0", titrant = "NaOH solution"),
    action("Heat the solution to boiling while mixing periodically"),
    action(paste("Continue boiling until the solution becomes translucent and essentially",
                 "colourless")),
    action(paste("Remove the solution from heat and allow it to cool completely to room",
                 "temperature")),
    action("Measure the pH and readjust to pH 10.0 with NaOH or HCl, as required"),
    action(paste("If the solution remains orange or develops orange colour after cooling, repeat",
                 "the boiling, cooling and pH adjustment until it remains translucent and the pH",
                 "is stable at 10.0")),
    action("Transfer the cooled solution to a graduated cylinder or volumetric flask"),
    recipe_item("qs"))

  pyrophosphate <- builtin_steps(pyrophosphate_name,
    recipe_item("start", text = "to a clean beaker with a magnetic stir bar"),
    recipe_item("component", "Sodium pyrophosphate decahydrate", conc = 100, units = "mM",
                form = "dry", text = "tetrabasic, added gradually while stirring"),
    action(paste("Stir at room temperature until the powder has dissolved completely and the",
                 "solution is clear")),
    recipe_item("ph", ph_targets = "7.6",
                titrant = paste("1 M HCl, added dropwise while stirring",
                                "(7.60 \u00b1 0.05, measured at room temperature)")),
    action(paste("Transfer the solution quantitatively to a volumetric flask or graduated vessel",
                 "of the final volume")),
    action(paste("Rinse the preparation vessel with a small volume of Milli-Q water and transfer",
                 "the rinse to the solution")),
    recipe_item("qs"),
    action("Mix thoroughly by inversion or gentle stirring"),
    action("If required, filter the solution (0.22 \u00b5m)"),
    action("Dispense 1.5 ml aliquots into sterile 2 ml polypropylene tubes"),
    action(paste("Label each tube with \"100 mM Na\u2084P\u2082O\u2087, pH 7.6\" and the",
                 "preparation date")))

  list(
    groups = group,
    recipes = rbind(
      recipe_header(vanadate_name, group,
                    description = "Activated sodium orthovanadate, pH 10.0",
                    volume = 100, volume_units = "ml", factors = "1",
                    solvent = "ultrapure water"),
      recipe_header(pyrophosphate_name, group,
                    description = "Sodium pyrophosphate, pH 7.6, in 1.5 ml aliquots",
                    volume = 50, volume_units = "ml", factors = "1", start_pct = 75,
                    storage = "aliquots at -20 \u00b0C",
                    notes = paste("50 ml give up to 33 aliquots of 1.5 ml; about 0.5 ml remain",
                                  "before handling or filtration losses."))
    ),
    items = rbind(vanadate, pyrophosphate)
  )
}

# --- Load / save ----------------------------------------------------------------

#' Order recipes by group (in group order), then name; items by recipe, position.
sort_buffer_recipes <- function(db) {
  r <- db$recipes
  if (nrow(r) > 0) {
    r <- r[order(match(r$group, db$groups), tolower(r$recipe)), , drop = FALSE]
    rownames(r) <- NULL
  }
  it <- db$items
  if (nrow(it) > 0) {
    it <- it[order(match(it$recipe, r$recipe), it$position), , drop = FALSE]
    rownames(it) <- NULL
  }
  db$recipes <- r
  db$items <- it
  db
}

#' Early files had a single `max_factor` instead of the list of allowed
#' `factors`: the default and the maximum factor become the choices.
migrate_max_factor <- function(recipes) {
  if ("factors" %in% names(recipes) || !"max_factor" %in% names(recipes)) return(recipes)
  top <- suppressWarnings(as.numeric(recipes$max_factor))
  base <- suppressWarnings(as.numeric(recipes$factor %||% rep(1, nrow(recipes))))
  base[is.na(base)] <- 1
  recipes$factors <- vapply(seq_along(top), function(i) {
    if (is.na(top[i])) return("")
    paste(vapply(unique(c(base[i], top[i])), num_plain, character(1)), collapse = "; ")
  }, character(1))
  recipes
}

#' Files written before the `solutions` column: the HBS buffers offer sodium
#' azide as a 10% solution too, as the built-in recipes do.
migrate_azide_solution <- function(items) {
  if ("solutions" %in% names(items)) return(items)
  items$solutions <- rep("", nrow(items))
  azide <- grepl("^HBS-", items$recipe) & tolower(trimws(items$substance)) == "sodium azide" &
    !tolower(trimws(items$form)) %in% "dry"
  items$solutions[azide %in% TRUE] <- "10% w/v"
  items
}

#' Tidy a loaded database: types, defaults, unknown groups added, items of
#' missing recipes dropped, positions renumbered 1..n per recipe.
clean_buffer_recipes_db <- function(groups, recipes, items) {
  groups <- trimws(as.character(groups))
  groups <- unique(groups[!is.na(groups) & nzchar(groups)])

  recipes <- conform_to_template(migrate_max_factor(recipes), empty_recipes_df())
  recipes <- recipes[nzchar(recipes$recipe), , drop = FALSE]
  recipes <- recipes[!duplicated(tolower(recipes$recipe)), , drop = FALSE]
  recipes$group[!nzchar(recipes$group)] <- "Ungrouped"
  recipes$volume_units <- ifelse(recipes$volume_units %in% VOLUME_UNITS,
                                 recipes$volume_units, "ml")
  recipes$factor[is.na(recipes$factor) | recipes$factor <= 0] <- 1
  bad_pct <- is.na(recipes$start_pct) | recipes$start_pct <= 0 | recipes$start_pct > 100
  recipes$start_pct[bad_pct] <- DEFAULT_START_PCT
  groups <- unique(c(groups, recipes$group))

  if (all(c("recipe", "substance", "form") %in% names(items))) {
    items <- migrate_azide_solution(items)
  }
  scales_raw <- if ("scales" %in% names(items)) items$scales else NULL
  items <- conform_to_template(items, empty_recipe_items_df()[, setdiff(
    names(empty_recipe_items_df()), "scales")])
  scales <- if (is.null(scales_raw)) rep(TRUE, nrow(items))
            else toupper(trimws(as.character(scales_raw))) %in% c("TRUE", "T", "YES", "1", "") |
                 is.na(scales_raw)
  items$scales <- scales
  items <- items[, names(empty_recipe_items_df()), drop = FALSE]
  items$type <- tolower(items$type)
  items <- items[items$recipe %in% recipes$recipe & items$type %in% RECIPE_ITEM_TYPES, ,
                 drop = FALSE]
  items$units <- canonical_solution_unit(items$units)
  items$form[!items$form %in% COMPONENT_FORMS] <- "both"
  items <- items[order(match(items$recipe, recipes$recipe), items$position), , drop = FALSE]
  items$position <- stats::ave(seq_len(nrow(items)), items$recipe, FUN = seq_along)

  sort_buffer_recipes(list(groups = groups, recipes = recipes, items = items))
}

#' Load the buffer recipes database. A missing file gives the built-in
#' recipes; an unreadable one an empty database. Built-in recipes that are
#' new to the file are added (and written to it with the next change).
load_buffer_recipes_db <- function(data_dir = "data") {
  path <- db_file_path(data_dir, "buffer_recipes")
  if (!file.exists(path) || !requireNamespace("readxl", quietly = TRUE)) {
    b <- get_builtin_buffer_recipes()
    return(clean_buffer_recipes_db(b$groups, b$recipes, b$items))
  }
  tryCatch({
    sheets <- readxl::excel_sheets(path)
    read <- function(key, empty) {
      sn <- BUFFER_RECIPES_SHEETS[[key]]
      if (!sn %in% sheets) return(empty)
      as.data.frame(readxl::read_excel(path, sheet = sn), stringsAsFactors = FALSE)
    }
    g <- read("groups", empty_recipe_groups_df())
    db <- clean_buffer_recipes_db(g$group %||% character(0),
                                  read("recipes", empty_recipes_df()),
                                  read("items", empty_recipe_items_df()))
    received <- read("builtin", data.frame(recipe = FIRST_BUILTIN_RECIPES))
    add_new_builtin_recipes(db, received$recipe)
  }, error = function(e) {
    message("Could not read buffer recipes file ", path, ": ", e$message)
    empty_buffer_recipes_db()
  })
}

#' Save the buffer recipes database (four sheets). A loaded database has
#' received all built-in recipes, so all of them are listed as received.
save_buffer_recipes_db <- function(db, data_dir = "data") {
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop("Package 'openxlsx' is required to save buffer recipes.")
  }
  path <- db_file_path(data_dir, "buffer_recipes")
  if (!dir.exists(dirname(path))) dir.create(dirname(path), recursive = TRUE)
  db <- sort_buffer_recipes(db)
  sheets <- list(data.frame(group = db$groups, stringsAsFactors = FALSE),
                 db$recipes, db$items,
                 data.frame(recipe = get_builtin_buffer_recipes()$recipes$recipe,
                            stringsAsFactors = FALSE))
  names(sheets) <- unname(BUFFER_RECIPES_SHEETS)
  openxlsx::write.xlsx(sheets, path, overwrite = TRUE)
}

# --- Lookup ---------------------------------------------------------------------

#' Recipe names of a group (alphabetical); all recipes when group is NULL.
recipe_names <- function(db, group = NULL) {
  r <- db$recipes
  if (!is.null(group)) r <- r[r$group == group, , drop = FALSE]
  r$recipe[order(tolower(r$recipe))]
}

#' Header row of a recipe (NULL when absent).
get_recipe_header <- function(db, recipe) {
  idx <- match(recipe, db$recipes$recipe)
  if (is.na(idx)) return(NULL)
  db$recipes[idx, , drop = FALSE]
}

#' Items of a recipe, in order.
get_recipe_items <- function(db, recipe) {
  it <- db$items[db$items$recipe == recipe, , drop = FALSE]
  it <- it[order(it$position), , drop = FALSE]
  rownames(it) <- NULL
  it
}

#' Alternatives of a component as a character vector ("a; b" -> c("a", "b")).
split_alternatives <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || !nzchar(x)) return(character(0))
  parts <- trimws(strsplit(x, ";", fixed = TRUE)[[1]])
  parts[nzchar(parts)]
}

#' Stock solutions of a component: "10% w/v; 0.5 M" -> data frame of conc and
#' units (canonical spelling), or list(error = message).
parse_solutions <- function(x) {
  parts <- split_alternatives(gsub(",", ".", x %||% "", fixed = TRUE))
  re <- "^([0-9]*\\.?[0-9]+)\\s*([^0-9. ].*)$"
  conc <- suppressWarnings(as.numeric(ifelse(grepl(re, parts), sub(re, "\\1", parts), NA)))
  units <- canonical_solution_unit(sub(re, "\\2", parts))
  bad <- is.na(conc) | conc <= 0 | !units %in% SOLUTION_CONC_UNITS
  if (any(bad)) {
    return(list(error = tr("Cannot read stock solution '{value}'. Write it like 10% w/v or 0.5 M.",
                           value = parts[bad][1])))
  }
  unique(data.frame(conc = conc, units = units, stringsAsFactors = FALSE))
}

#' Can a stock in one unit supply a component in the other? Molar and mass
#' concentrations are converted through the MW, others need the same kind.
units_match_stock <- function(units, stock_units) {
  kinds <- c(solution_conc(1, units)$kind, solution_conc(1, stock_units)$kind)
  kinds[1] == kinds[2] || all(kinds %in% c("molar", "mass"))
}

#' Parse allowed values: "7.4" (one value), "7.4; 8.0" (a set: one of them
#' is chosen when the buffer is prepared) or "7.2-7.4" (a range: any value
#' inside it, offered in steps of 0.1). A decimal comma is accepted.
#' @param what name of the quantity, used in error messages
#' @return list(kind = "value"/"range"/"set", values = numeric) or
#'   list(error = message)
parse_value_spec <- function(x, what) {
  x <- trimws(gsub(",", ".", x %||% ""))
  if (is.na(x) || !nzchar(x)) return(list(error = tr("{field} is required.", field = tr(what))))
  range_re <- "^([0-9.]+)\\s*[-\u2013]\\s*([0-9.]+)$"
  kind <- if (grepl(";", x)) "set" else if (grepl(range_re, x)) "range" else "value"
  parts <- switch(kind,
    set   = strsplit(x, ";", fixed = TRUE)[[1]],
    range = c(sub(range_re, "\\1", x), sub(range_re, "\\2", x)),
    value = x)
  parts <- trimws(parts)
  vals <- suppressWarnings(as.numeric(parts[nzchar(parts)]))
  if (length(vals) == 0 || anyNA(vals)) {
    return(list(error = tr(paste("Cannot read {field} '{value}'. Use one value (7.4), a range (7.2-7.4)",
                                 "or a set (7.4; 8.0)."), field = tr(what), value = x)))
  }
  if (kind == "range" && vals[1] >= vals[2]) {
    return(list(error = tr("{field} range goes from the lower to the higher value.",
                           field = tr(what))))
  }
  if (kind == "set") {
    vals <- unique(vals)
    if (length(vals) == 1) kind <- "value"
  }
  list(kind = kind, values = vals)
}

parse_ph_targets <- function(x) {
  spec <- parse_value_spec(x, "pH target")
  if (is.null(spec$error) && any(spec$values > 14)) {
    return(list(error = tr("pH must be between 0 and 14.")))
  }
  spec
}

#' Allowed concentration factors of a recipe header (only the default
#' factor when the list is empty).
recipe_factors <- function(h) {
  if (!nzchar(trimws(h$factors %||% ""))) return(list(kind = "value", values = h$factor))
  spec <- parse_value_spec(h$factors, "allowed factor")
  if (is.null(spec$error) && any(spec$values <= 0)) {
    return(list(error = tr("Allowed factors must be positive numbers.")))
  }
  spec
}

#' Is a value allowed by a parsed specification?
spec_allows <- function(spec, value) {
  if (length(value) != 1 || is.na(value)) return(FALSE)
  eps <- 1e-9
  if (spec$kind == "range") {
    value >= spec$values[1] - eps && value <= spec$values[2] + eps
  } else {
    any(abs(spec$values - value) < eps)
  }
}

#' One-line description of an item, used in the editor's step list.
recipe_item_label <- function(item) {
  txt <- function(x) if (is.null(x) || is.na(x)) "" else trimws(as.character(x))
  switch(item$type,
    component = {
      alts <- split_alternatives(item$alternatives)
      name <- txt(item$substance)
      if (length(alts) > 0) name <- paste0(name, " (", tr("or"), " ", paste(alts, collapse = ", "), ")")
      form <- c(both = "", dry = paste0(", ", tr("dry")),
                liquid = paste0(", ", tr("liquid stock")))[[item$form %||% "both"]]
      if (nzchar(txt(item$solutions))) {
        form <- paste0(form, ", ", if (item$form == "liquid") "" else paste0(tr("or"), " "),
                       tr("{conc} solution", conc = txt(item$solutions)))
      }
      extra <- c(if (!isTRUE(item$scales)) tr("not scaled"), txt(item$text))
      extra <- extra[nzchar(extra)]
      paste0(name, " \u2014 ", format_value_unit(item$conc, item$units), form,
             if (length(extra) > 0) paste0(" [", paste(extra, collapse = "; "), "]") else "")
    },
    ph = {
      temp <- if (!is.na(item$ph_temp)) paste0(" ", tr("at {temp} \u00b0C", temp = num_plain(item$ph_temp))) else ""
      titr <- if (nzchar(txt(item$titrant))) paste0(" ", tr("with {titrant}", titrant = txt(item$titrant))) else ""
      def <- if (!is.na(item$ph_default)) {
        paste0(" (", tr("default {ph}", ph = num_plain(item$ph_default)), ")")
      } else ""
      paste0(tr("Adjust pH to {ph}", ph = txt(item$ph_targets)), def, temp, titr)
    },
    start = paste(c(tr("Add the starting solvent"), txt(item$text)[nzchar(txt(item$text))]),
                  collapse = " "),
    qs = paste0(tr("Bring to the final volume"),
                if (nzchar(txt(item$text))) paste0(" (", txt(item$text), ")") else ""),
    action = txt(item$text),
    txt(item$text))
}

# --- Validation -------------------------------------------------------------------

#' Check one item. @return error message or NULL
validate_recipe_item <- function(item) {
  if (!item$type %in% RECIPE_ITEM_TYPES) return(tr("Unknown step type."))
  if (item$type == "component") {
    if (!nzchar(trimws(item$substance %||% ""))) return(tr("Substance is required."))
    if (is.na(item$conc) || item$conc <= 0) return(tr("Concentration must be a positive number."))
    if (!item$units %in% SOLUTION_CONC_UNITS) return(tr("Unknown unit '{unit}'.", unit = item$units))
    if (item$units %in% PERCENT_CONC_UNITS && item$conc > 100) {
      return(tr("A percent concentration cannot exceed 100%."))
    }
    sol <- parse_solutions(item$solutions)
    if (!is.null(sol$error)) return(sol$error)
    if (nrow(sol) > 0 && item$form == "dry") {
      return(tr("A 'Dry only' component cannot have stock solutions."))
    }
    for (u in sol$units) {
      if (!units_match_stock(item$units, u)) {
        return(tr("A stock in {unit1} cannot supply a component in {unit2}.",
                  unit1 = u, unit2 = item$units))
      }
    }
  }
  if (item$type == "ph") {
    p <- parse_ph_targets(item$ph_targets)
    if (!is.null(p$error)) return(p$error)
    if (!is.na(item$ph_default) && !spec_allows(p, item$ph_default)) {
      return(tr("The default pH is not among the target pH values."))
    }
  }
  if (item$type == "action" && !nzchar(trimws(item$text %||% ""))) {
    return(tr("Describe the action."))
  }
  NULL
}

#' Check a recipe header. @return error message or NULL
validate_recipe_header <- function(h) {
  if (!nzchar(trimws(h$recipe %||% ""))) return(tr("Recipe name is required."))
  if (!nzchar(trimws(h$group %||% ""))) return(tr("Choose a group."))
  if (is.na(h$volume) || h$volume <= 0) return(tr("Default volume must be a positive number."))
  if (!h$volume_units %in% VOLUME_UNITS) return(tr("Unknown volume unit."))
  if (is.na(h$factor) || h$factor <= 0) return(tr("Default factor must be a positive number."))
  spec <- recipe_factors(h)
  if (!is.null(spec$error)) return(spec$error)
  if (!spec_allows(spec, h$factor)) return(tr("The default factor is not among the allowed factors."))
  if (is.na(h$start_pct) || h$start_pct <= 0 || h$start_pct > 100) {
    return(tr("The starting volume must be above 0 and at most 100% of the final volume."))
  }
  NULL
}

#' How a prepared recipe can be recorded in Liquid stocks: under its own name
#' with the factor (10x PBS), and, when it has a single component, also as a
#' stock of that substance (10% w/v sodium azide), which other recipes can
#' then use for the substance. The substance form comes first.
#' @return list of list(substance, conc, units), named "substance" / "recipe"
recipe_stock_forms <- function(db, recipe, factor) {
  out <- list(recipe = list(substance = recipe, conc = factor, units = "x"))
  comp <- get_recipe_items(db, recipe)
  comp <- comp[comp$type == "component", , drop = FALSE]
  if (nrow(comp) == 1 && !comp$substance %in% db$recipes$recipe) {
    conc <- comp$conc * if (isTRUE(comp$scales)) factor else 1
    out <- c(list(substance = list(substance = comp$substance, conc = conc,
                                   units = comp$units)), out)
  }
  out
}

#' Recipes a recipe uses as components, directly or through others.
nested_recipes <- function(db, recipe, seen = character(0)) {
  it <- get_recipe_items(db, recipe)
  subs <- it$substance[it$type == "component"]
  direct <- intersect(subs, db$recipes$recipe)
  out <- character(0)
  for (r in setdiff(direct, seen)) {
    out <- c(out, r, nested_recipes(db, r, c(seen, out, r)))
  }
  unique(out)
}

#' Recipes with a component that names a substance, as the main substance or
#' as an alternative (case-insensitive).
recipes_using_substance <- function(db, substance) {
  it <- db$items[db$items$type == "component", , drop = FALSE]
  name <- tolower(trimws(substance))
  uses <- vapply(seq_len(nrow(it)), function(i) {
    name %in% tolower(c(trimws(it$substance[i]), split_alternatives(it$alternatives[i])))
  }, logical(1))
  unique(it$recipe[uses])
}

#' Warnings about a recipe that do not prevent saving it.
buffer_recipe_warnings <- function(db, recipe) {
  it <- get_recipe_items(db, recipe)
  w <- character(0)
  if (!any(it$type == "component")) w <- c(w, tr("The recipe has no components."))
  if (!any(it$type == "qs")) {
    w <- c(w, tr("No 'Bring to the final volume' step: the instructions will not say when to make up the volume."))
  }
  if (sum(it$type == "start") > 1) w <- c(w, tr("More than one 'Starting solvent' step."))
  if (sum(it$type == "qs") > 1) {
    w <- c(w, tr("More than one 'Bring to the final volume' step."))
  }
  if (recipe %in% nested_recipes(db, recipe)) {
    w <- c(w, tr("The recipe uses itself as a component (directly or through another recipe)."))
  }
  w
}

# --- Groups -------------------------------------------------------------------------

add_recipe_group <- function(db, name) {
  name <- trimws(name %||% "")
  if (!nzchar(name)) return(list(error = tr("Group name is required.")))
  if (tolower(name) %in% tolower(db$groups)) {
    return(list(error = tr("Group '{name}' already exists.", name = name)))
  }
  db$groups <- c(db$groups, name)
  list(db = db)
}

rename_recipe_group <- function(db, old, new) {
  new <- trimws(new %||% "")
  if (!old %in% db$groups) return(list(error = tr("Group not found.")))
  if (!nzchar(new)) return(list(error = tr("New group name is required.")))
  if (tolower(new) %in% tolower(setdiff(db$groups, old))) {
    return(list(error = tr("Group '{name}' already exists.", name = new)))
  }
  db$groups[db$groups == old] <- new
  db$recipes$group[db$recipes$group == old] <- new
  list(db = sort_buffer_recipes(db))
}

#' Delete a group together with its recipes.
delete_recipe_group <- function(db, group) {
  gone <- db$recipes$recipe[db$recipes$group == group]
  db$groups <- setdiff(db$groups, group)
  db$recipes <- db$recipes[db$recipes$group != group, , drop = FALSE]
  db$items <- db$items[!db$items$recipe %in% gone, , drop = FALSE]
  list(db = db)
}

# --- Recipes ------------------------------------------------------------------------

recipe_name_taken <- function(db, name, except = NULL) {
  tolower(trimws(name)) %in% tolower(setdiff(db$recipes$recipe, except))
}

#' Add a new recipe (header only, no steps).
add_recipe <- function(db, header) {
  header$recipe <- trimws(header$recipe)
  err <- validate_recipe_header(header)
  if (is.null(err) && recipe_name_taken(db, header$recipe)) {
    err <- tr("Recipe '{name}' already exists.", name = header$recipe)
  }
  if (is.null(err) && !header$group %in% db$groups) err <- tr("Group not found.")
  if (!is.null(err)) return(list(error = err))
  db$recipes <- rbind(db$recipes, header[, names(empty_recipes_df())])
  list(db = sort_buffer_recipes(db))
}

#' Replace a recipe's header; renaming also renames its items and the
#' components of other recipes that use it.
update_recipe_header <- function(db, old_name, header) {
  header$recipe <- trimws(header$recipe)
  idx <- match(old_name, db$recipes$recipe)
  if (is.na(idx)) return(list(error = tr("Recipe not found.")))
  err <- validate_recipe_header(header)
  if (is.null(err) && recipe_name_taken(db, header$recipe, except = old_name)) {
    err <- tr("Recipe '{name}' already exists.", name = header$recipe)
  }
  if (is.null(err) && !header$group %in% db$groups) err <- tr("Group not found.")
  if (!is.null(err)) return(list(error = err))
  db$recipes[idx, ] <- header[, names(empty_recipes_df())]
  if (!identical(old_name, header$recipe)) {
    db$items$recipe[db$items$recipe == old_name] <- header$recipe
    uses <- db$items$type == "component" & db$items$substance == old_name
    db$items$substance[uses] <- header$recipe
  }
  list(db = sort_buffer_recipes(db))
}

#' Copy a recipe with all its steps under a new name (and group).
clone_recipe <- function(db, recipe, new_name, group = NULL) {
  h <- get_recipe_header(db, recipe)
  if (is.null(h)) return(list(error = tr("Recipe not found.")))
  h$recipe <- trimws(new_name %||% "")
  if (!is.null(group)) h$group <- group
  res <- add_recipe(db, h)
  if (!is.null(res$error)) return(res)
  it <- get_recipe_items(db, recipe)
  it$recipe <- rep(h$recipe, nrow(it))
  res$db$items <- rbind(res$db$items, it)
  list(db = sort_buffer_recipes(res$db))
}

delete_recipe <- function(db, recipe) {
  db$recipes <- db$recipes[db$recipes$recipe != recipe, , drop = FALSE]
  db$items <- db$items[db$items$recipe != recipe, , drop = FALSE]
  list(db = db)
}

# --- Steps of one recipe ------------------------------------------------------------

#' Replace the steps of a recipe (positions renumbered in the given order).
set_recipe_items <- function(db, recipe, items) {
  items$recipe <- rep(recipe, nrow(items))
  items$position <- seq_len(nrow(items))
  db$items <- rbind(db$items[db$items$recipe != recipe, , drop = FALSE],
                    items[, names(empty_recipe_items_df()), drop = FALSE])
  sort_buffer_recipes(db)
}

#' Insert a step after position `after` (at the end when NULL/NA).
insert_recipe_item <- function(items, item, after = NULL) {
  err <- validate_recipe_item(item)
  if (!is.null(err)) return(list(error = err))
  item <- item[, names(empty_recipe_items_df()), drop = FALSE]
  n <- nrow(items)
  at <- if (is.null(after) || length(after) == 0 || is.na(after)) n else min(max(after, 0), n)
  out <- rbind(items[seq_len(at), , drop = FALSE], item,
               items[seq_len(n - at) + at, , drop = FALSE])
  out$position <- seq_len(nrow(out))
  rownames(out) <- NULL
  list(items = out)
}

#' Replace step i.
update_recipe_item <- function(items, i, item) {
  if (i < 1 || i > nrow(items)) return(list(error = tr("Select a step.")))
  err <- validate_recipe_item(item)
  if (!is.null(err)) return(list(error = err))
  item <- item[, names(empty_recipe_items_df()), drop = FALSE]
  item$recipe <- items$recipe[i]
  item$position <- i
  items[i, ] <- item
  list(items = items)
}

#' Move step i up (-1) or down (+1); out-of-range moves change nothing.
move_recipe_item <- function(items, i, direction) {
  j <- i + direction
  if (i < 1 || i > nrow(items) || j < 1 || j > nrow(items)) return(items)
  ord <- seq_len(nrow(items))
  ord[c(i, j)] <- c(j, i)
  out <- items[ord, , drop = FALSE]
  out$position <- seq_len(nrow(out))
  rownames(out) <- NULL
  out
}

delete_recipe_item <- function(items, i) {
  if (i < 1 || i > nrow(items)) return(items)
  out <- items[-i, , drop = FALSE]
  out$position <- seq_len(nrow(out))
  rownames(out) <- NULL
  out
}
