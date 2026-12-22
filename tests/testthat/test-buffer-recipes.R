# Buffer recipes database (Buffers & Solutions tab): groups, recipes, steps

builtin_db <- function() {
  b <- get_builtin_buffer_recipes()
  clean_buffer_recipes_db(b$groups, b$recipes, b$items)
}

# Without the groups other than Biacore buffers
biacore_only <- function(db) {
  for (g in c("Cell culture", "Western Blotting")) db <- delete_recipe_group(db, g)$db
  db
}
biacore_db <- function() biacore_only(builtin_db())

test_that("built-in recipes: the Biacore buffers", {
  db <- builtin_db()
  expect_equal(db$groups, c("Biacore buffers", "Cell culture", "Western Blotting"))
  expect_equal(recipe_names(db, "Biacore buffers"), 
               c("HBS-Ca", "HBS-EP+", "MES coupling buffer", "Sodium acetate buffer"))
  ep <- get_recipe_items(db, "HBS-EP+")
  expect_equal(ep$type, c("component", "component", "component", "component", "ph",
                          "component", "qs"))
  expect_equal(ep$substance[ep$type == "component"],
               c("HEPES", "NaCl", "EDTA disodium dihydrate", "Sodium azide", "Tween-20"))
  expect_equal(ep$conc[ep$type == "component"], c(10, 150, 3, 0.05, 0.05))
  expect_equal(get_recipe_header(db, "HBS-EP+")$factors, "1; 10")
  expect_equal(get_recipe_header(db, "HBS-EP+")$start_pct, 80)
  expect_equal(get_recipe_header(db, "HBS-Ca")$factors, "1")
  expect_match(tail(get_recipe_items(db, "HBS-Ca")$text, 1), "Re-filter")
  expect_length(buffer_recipe_warnings(db, "HBS-EP+"), 0)
})

test_that("the recipes file is created with the built-in recipes and round-trips", {
  d <- local_data_dir()
  suppressMessages(init_data_files(d))
  expect_true(file.exists(db_file_path(d, "buffer_recipes")))
  expect_equal(readxl::excel_sheets(db_file_path(d, "buffer_recipes")),
               c("Groups", "Recipes", "Items", "Built-in"))
  db <- load_buffer_recipes_db(d)
  expect_equal(db, builtin_db())

  db <- add_recipe_group(db, "Flow cytometry buffers")$db
  db <- add_recipe(db, recipe_header("Staining buffer", "Flow cytometry buffers",
                                     volume = 500, volume_units = "ml",
                                     solvent = "PBS"))$db
  db <- set_recipe_items(db, "Staining buffer", rbind(
    recipe_item("component", "FBS", conc = 2, units = "% v/v", form = "liquid", scales = FALSE),
    recipe_item("qs")))
  save_buffer_recipes_db(db, d)
  re <- load_buffer_recipes_db(d)
  expect_equal(re, db)
  expect_false(get_recipe_items(re, "Staining buffer")$scales[1])
  # empty groups are kept, in their order
  re <- add_recipe_group(re, "Empty group")$db
  save_buffer_recipes_db(re, d)
  expect_equal(load_buffer_recipes_db(d)$groups,
               c("Biacore buffers", "Cell culture", "Western Blotting", "Flow cytometry buffers",
                 "Empty group"))
})

test_that("built-in recipes: the Cell culture group", {
  db <- builtin_db()
  expect_equal(recipe_names(db, "Cell culture"),
               c("3.4% PFA", "FACS buffer", "Glycine wash buffer"))
  volumes <- vapply(recipe_names(db, "Cell culture"), function(r) {
    h <- get_recipe_header(db, r)
    paste(h$volume, h$volume_units)
  }, "")
  expect_equal(unname(volumes), c("50 ml", "250 ml", "1 L"))
  for (r in db$recipes$recipe) {
    expect_null(validate_recipe_header(get_recipe_header(db, r)))
    expect_length(buffer_recipe_warnings(db, r), 0)
    it <- get_recipe_items(db, r)
    for (i in seq_len(nrow(it))) expect_null(validate_recipe_item(it[i, ]))
  }
})

test_that("an existing file receives new built-in recipes once", {
  d <- local_data_dir()
  path <- db_file_path(d, "buffer_recipes")
  dir.create(dirname(path), recursive = TRUE)
  # A file of the previous version: no "Built-in" sheet, no ph_default, the
  # user's own FACS buffer, HBS-Ca deleted
  db <- builtin_db()
  own <- recipe_header("facs buffer", "My buffers", volume = 500, volume_units = "ml")
  old <- list(Groups = data.frame(group = c("Biacore buffers", "My buffers")),
              Recipes = rbind(get_recipe_header(db, "HBS-EP+"), own),
              Items = rbind(get_recipe_items(db, "HBS-EP+"), recipe_item("qs", recipe = "facs buffer")))
  old$Items$ph_default <- NULL
  openxlsx::write.xlsx(old, path)
  loaded <- load_buffer_recipes_db(d)
  expect_equal(loaded$groups, c("Biacore buffers", "My buffers", "Cell culture", "Western Blotting"))
  expect_equal(loaded$recipes$recipe,
               c("HBS-EP+", "MES coupling buffer", "Sodium acetate buffer", "facs buffer",
                 "3.4% PFA", "Glycine wash buffer", "100 mM Sodium pyrophosphate stock",
                 "200 mM Sodium orthovanadate stock"))
  expect_equal(get_recipe_header(loaded, "facs buffer")$volume, 500)
  expect_equal(get_recipe_items(loaded, "3.4% PFA"), get_recipe_items(db, "3.4% PFA"))
  # deleted by the user: they do not come back
  save_buffer_recipes_db(biacore_only(loaded), d)
  expect_equal(load_buffer_recipes_db(d)$recipes$recipe,
               c("HBS-EP+", "MES coupling buffer", "Sodium acetate buffer", "facs buffer"))
})

test_that("a hand-edited file is tidied on loading", {
  d <- local_data_dir()
  path <- db_file_path(d, "buffer_recipes")
  dir.create(dirname(path), recursive = TRUE)
  openxlsx::write.xlsx(list(
    Recipes = data.frame(recipe = c("TBS", "TBS", NA), group = c("", "x", "y"),
                         volume = c(1, 1, 1), volume_units = c("L", "L", "L"),
                         stringsAsFactors = FALSE),
    Items = data.frame(recipe = c("TBS", "TBS", "Ghost", "TBS"), position = c(5, 2, 1, 9),
                       type = c("Component", "qs", "qs", "bogus"),
                       substance = c("Tris", "", "", ""), conc = c(50, NA, NA, NA),
                       units = c("MM", "", "", ""), scales = c("FALSE", NA, NA, NA),
                       stringsAsFactors = FALSE),
    "Built-in" = get_builtin_buffer_recipes()$recipes["recipe"]), path)
  db <- load_buffer_recipes_db(d)
  expect_equal(db$recipes$recipe, "TBS")
  expect_equal(db$groups, "Ungrouped")
  it <- get_recipe_items(db, "TBS")
  expect_equal(it$type, c("qs", "component"))           # ordered by position, bogus dropped
  expect_equal(it$position, 1:2)
  expect_equal(it$units[2], "mM")
  expect_false(it$scales[2])
  expect_equal(db$recipes$factor, 1)
})

test_that("pH targets: a value, a range or a set", {
  expect_equal(parse_ph_targets("7.4"), list(kind = "value", values = 7.4))
  expect_equal(parse_ph_targets("7.2-7.4"), list(kind = "range", values = c(7.2, 7.4)))
  expect_equal(parse_ph_targets("7,4; 8.0"), list(kind = "set", values = c(7.4, 8)))
  expect_match(parse_ph_targets("")$error, "required")
  expect_match(parse_ph_targets("neutral")$error, "Cannot read")
  expect_match(parse_ph_targets("7.4-7.2")$error, "lower")
  expect_match(parse_ph_targets("15")$error, "between")
})

test_that("steps are validated and described", {
  expect_match(validate_recipe_item(recipe_item("component", "", conc = 1, units = "mM")),
               "Substance")
  expect_match(validate_recipe_item(recipe_item("component", "NaCl", conc = 0, units = "mM")),
               "positive")
  expect_match(validate_recipe_item(recipe_item("component", "NaCl", conc = 1, units = "g")),
               "Unknown unit")
  expect_match(validate_recipe_item(recipe_item("component", "X", conc = 150, units = "% w/v")),
               "100%")
  expect_match(validate_recipe_item(recipe_item("ph", ph_targets = "abc")), "Cannot read")
  expect_match(validate_recipe_item(recipe_item("action")), "Describe")
  expect_null(validate_recipe_item(recipe_item("qs")))
  expect_null(validate_recipe_item(recipe_item("ph", ph_targets = "1.5-3.5", ph_default = 2)))
  expect_match(validate_recipe_item(recipe_item("ph", ph_targets = "1.5-3.5", ph_default = 4)),
               "default pH")

  expect_equal(recipe_item_label(recipe_item("component", "EDTA", alternatives = "EDTA Na2; X",
                                             conc = 3, units = "mM", form = "dry",
                                             scales = FALSE, text = "dissolve first")),
               "EDTA (or EDTA Na2, X) \u2014 3 mM, dry [not scaled; dissolve first]")
  expect_equal(recipe_item_label(recipe_item("ph", ph_targets = "7.4; 8.0", ph_temp = 25,
                                             titrant = "HCl")),
               "Adjust pH to 7.4; 8.0 at 25 \u00b0C with HCl")
  expect_equal(recipe_item_label(recipe_item("ph", ph_targets = "1.5-3.5", ph_default = 2)),
               "Adjust pH to 1.5-3.5 (default 2)")
  expect_equal(recipe_item_label(recipe_item("start", text = "and a stir bar")),
               "Add the starting solvent and a stir bar")
  expect_equal(recipe_item_label(recipe_item("qs")), "Bring to the final volume")
  expect_equal(split_alternatives(" a ; ;b"), c("a", "b"))
})

test_that("stock solutions of a component are parsed and checked", {
  expect_equal(parse_solutions("10 %w/v; 0,5 M"),
               data.frame(conc = c(10, 0.5), units = c("% w/v", "M")))
  expect_equal(nrow(parse_solutions("")), 0)
  expect_match(parse_solutions("strong")$error, "Cannot read")
  expect_match(parse_solutions("10")$error, "Cannot read")
  item <- function(...) validate_recipe_item(recipe_item("component", "X", conc = 1, ...))
  expect_null(item(units = "mM", solutions = "10% w/v"))
  expect_match(item(units = "x", solutions = "10% w/v"), "cannot supply")
  expect_match(item(units = "mM", form = "dry", solutions = "1 M"), "Dry only")
  expect_match(recipe_item_label(get_recipe_items(builtin_db(), "HBS-Ca")[4, ]),
               "0.05% w/v, or 10% w/v solution", fixed = TRUE)
})

test_that("older files get the 10% azide solution in the HBS buffers once", {
  d <- local_data_dir()
  db <- biacore_db()
  db <- add_recipe(db, recipe_header("Other", "Biacore buffers"))$db
  db <- set_recipe_items(db, "Other", recipe_item("component", "Sodium azide", conc = 0.05,
                                                  units = "% w/v"))
  path <- db_file_path(d, "buffer_recipes")
  dir.create(dirname(path), recursive = TRUE)
  old <- db$items[, setdiff(names(db$items), "solutions")]
  openxlsx::write.xlsx(list(Groups = data.frame(group = db$groups), Recipes = db$recipes,
                            Items = old), path)
  loaded <- load_buffer_recipes_db(d)
  loaded <- biacore_only(loaded)
  expect_equal(loaded, db)                       # both HBS buffers, not the other recipe
  # removed by the user: it stays removed
  loaded$items$solutions <- ""
  save_buffer_recipes_db(loaded, d)
  expect_true(all(load_buffer_recipes_db(d)$items$solutions == ""))
})

test_that("steps can be inserted, replaced, moved and deleted", {
  it <- get_recipe_items(builtin_db(), "HBS-Ca")
  n <- nrow(it)
  ins <- insert_recipe_item(it, recipe_item("action", text = "Degas"), after = 0)$items
  expect_equal(ins$text[1], "Degas")
  expect_equal(ins$position, seq_len(n + 1))
  expect_equal(insert_recipe_item(it, recipe_item("action", text = "End"))$items$text[n + 1], "End")
  expect_match(insert_recipe_item(it, recipe_item("action"))$error, "Describe")

  up <- move_recipe_item(it, 2, -1)
  expect_equal(up$substance[1:2], c("NaCl", "HEPES"))
  expect_equal(move_recipe_item(it, 1, -1), it)                # out of range: unchanged
  expect_equal(nrow(delete_recipe_item(it, 1)), n - 1)

  rep <- update_recipe_item(it, 3, recipe_item("component", "CaCl2", conc = 5, units = "mM"))$items
  expect_equal(rep$conc[3], 5)
  expect_equal(rep$recipe[3], "HBS-Ca")
  expect_match(update_recipe_item(it, 99, recipe_item("qs"))$error, "Select")
})

test_that("groups and recipes: add, rename, clone, delete", {
  db <- biacore_db()
  expect_match(add_recipe_group(db, "biacore BUFFERS")$error, "already exists")
  expect_match(add_recipe(db, recipe_header("hbs-ca", "Biacore buffers"))$error, "already exists")
  expect_match(add_recipe(db, recipe_header("New", "No such group"))$error, "Group not found")
  expect_match(add_recipe(db, recipe_header("New", "Biacore buffers", volume = 0))$error,
               "volume")
  expect_match(add_recipe(db, recipe_header("New", "Biacore buffers", factor = 10,
                                            factors = "1-5"))$error, "not among")
  expect_match(add_recipe(db, recipe_header("New", "Biacore buffers", start_pct = 0))$error, "%")

  db <- rename_recipe_group(db, "Biacore buffers", "SPR buffers")$db
  expect_equal(unique(db$recipes$group), "SPR buffers")

  db <- clone_recipe(db, "HBS-Ca", "HBS-Mg")$db
  expect_equal(nrow(get_recipe_items(db, "HBS-Mg")), nrow(get_recipe_items(db, "HBS-Ca")))
  expect_match(clone_recipe(db, "HBS-Ca", "HBS-Mg")$error, "already exists")

  # a nested recipe follows a rename of the recipe it uses
  db <- add_recipe_group(db, "Stocks")$db
  db <- add_recipe(db, recipe_header("Mix", "Stocks"))$db
  db <- set_recipe_items(db, "Mix", recipe_item("component", "HBS-Mg", conc = 1, units = "x"))
  h <- get_recipe_header(db, "HBS-Mg")
  h$recipe <- "HBS-Mg2"
  db <- update_recipe_header(db, "HBS-Mg", h)$db
  expect_equal(get_recipe_items(db, "Mix")$substance, "HBS-Mg2")
  expect_equal(nested_recipes(db, "Mix"), "HBS-Mg2")

  # self-use is reported, not blocked
  loop <- set_recipe_items(db, "HBS-Mg2", rbind(get_recipe_items(db, "HBS-Mg2"),
    recipe_item("component", "Mix", conc = 1, units = "x")))
  expect_true(any(grepl("uses itself", buffer_recipe_warnings(loop, "Mix"))))
  expect_true(any(grepl("no components", buffer_recipe_warnings(
    set_recipe_items(db, "Mix", recipe_item("qs")), "Mix"))))

  db <- delete_recipe(db, "Mix")$db
  expect_false("Mix" %in% db$items$recipe)
  db <- delete_recipe_group(db, "SPR buffers")$db
  expect_equal(nrow(db$recipes), 0)
  expect_equal(db$groups, "Stocks")
})

test_that("the recipe editor (Databases tab) edits recipes and saves the file", {
  a <- module_args()
  suppressMessages(init_data_files(a$data_dir))
  rdb <- reactiveVal(load_buffer_recipes_db(a$data_dir))
  testServer(recipe_editor_server,
             args = list(recipes_db = rdb, substances_db = a$substances_db,
                         liquid_stocks_db = a$liquid_stocks_db, data_dir = a$data_dir), {
    session$setInputs(group = "Biacore buffers", recipe = "HBS-Ca")
    expect_equal(current_recipe(), "HBS-Ca")

    # new group and recipe (starts with a 'bring to volume' step)
    session$setInputs(group_name = "Flow cytometry buffers", create_group = 1)
    expect_true("Flow cytometry buffers" %in% rdb()$groups)
    session$setInputs(group = "Flow cytometry buffers", recipe_name = "Staining buffer",
                      new_recipe = 1)
    expect_equal(get_recipe_items(rdb(), "Staining buffer")$type, "qs")
    session$setInputs(recipe = "Staining buffer")

    # add a component before the qs step
    session$setInputs(step = "1", s_type = "component", s_substance = "FBS",
                      s_alternatives = NULL, s_conc = 2, s_units = "% v/v", s_form = "liquid", s_solutions = "50% v/v",
                      s_scales = FALSE, s_note = "")
    session$setInputs(insert_step = 1)
    expect_equal(get_recipe_items(rdb(), "Staining buffer")$type, c("component", "qs"))
    expect_equal(get_recipe_items(rdb(), "Staining buffer")$substance[1], "FBS")
    expect_equal(get_recipe_items(rdb(), "Staining buffer")$solutions[1], "50% v/v")

    # an action at the end, then moved up above 'bring to volume'
    session$setInputs(s_type = "action", s_action = "Filter (0.22 um)", append_step = 1)
    session$setInputs(step = "3", step_up = 1)
    expect_equal(get_recipe_items(rdb(), "Staining buffer")$type, c("component", "action", "qs"))
    session$setInputs(step = "2", step_delete = 1)

    # starting solvent and a pH step with a default, then removed again
    session$setInputs(s_type = "start", s_start_note = "and a stir bar", step = "1",
                      insert_step = 11)
    session$setInputs(s_type = "ph", s_ph_targets = "7.0-8.0", s_ph_default = 7.2,
                      s_ph_temp = NA, s_titrant = "HCl", append_step = 11)
    it <- get_recipe_items(rdb(), "Staining buffer")
    expect_equal(it$type, c("start", "component", "qs", "ph"))
    expect_equal(c(it$text[1], it$ph_default[4]), c("and a stir bar", "7.2"))
    session$setInputs(step = "4", step_delete = 2)
    session$setInputs(step = "1", step_delete = 3)

    # invalid step is rejected
    session$setInputs(s_type = "component", s_conc = NA, insert_step = 2)
    expect_equal(nrow(get_recipe_items(rdb(), "Staining buffer")), 2)

    # details: rename and save; file on disk follows
    session$setInputs(h_name = "Staining buffer 2% FBS", h_group = "Flow cytometry buffers",
                      h_description = "", h_volume = 500, h_volume_units = "ml",
                      h_factor = 1, h_factors = "1-10", h_start_pct = 70, h_solvent = "PBS",
                      h_sterilization = "filter", h_storage = "4 \u00b0C", h_source = "",
                      h_notes = "", save_header = 1)
    on_disk <- load_buffer_recipes_db(a$data_dir)
    expect_equal(get_recipe_header(on_disk, "Staining buffer 2% FBS")$solvent, "PBS")
    expect_equal(get_recipe_header(on_disk, "Staining buffer 2% FBS")$factors, "1-10")
    expect_equal(get_recipe_header(on_disk, "Staining buffer 2% FBS")$start_pct, 70)
    expect_equal(get_recipe_items(on_disk, "Staining buffer 2% FBS")$substance[1], "FBS")

    # delete the step, then the recipe (after confirmation)
    session$setInputs(recipe = "Staining buffer 2% FBS", step = "1", step_delete = 1)
    expect_equal(get_recipe_items(rdb(), "Staining buffer 2% FBS")$type, "qs")
    session$setInputs(delete_recipe = 1, confirm_delete_recipe = 1)
    expect_false("Staining buffer 2% FBS" %in% rdb()$recipes$recipe)
  })
})

test_that("the recipe editor adds the solution of a recipe to Liquid stocks", {
  a <- module_args()
  suppressMessages(init_data_files(a$data_dir))
  db <- builtin_db()
  db <- add_recipe(db, recipe_header("Azide stock", "Biacore buffers", factors = "0.5-1"))$db
  db <- set_recipe_items(db, "Azide stock", rbind(
    recipe_item("component", "Sodium azide", conc = 10, units = "% w/v"),
    recipe_item("ph", ph_targets = "7.0-8.0"), recipe_item("qs")))
  rdb <- reactiveVal(db)
  testServer(recipe_editor_server,
             args = list(recipes_db = rdb, substances_db = a$substances_db,
                         liquid_stocks_db = a$liquid_stocks_db, data_dir = a$data_dir), {
    set <- function(what, value) {
      do.call(session$setInputs, setNames(list(value), stock_id(what)))
    }
    stocks <- function() load_liquid_stocks_db(a$data_dir)$data
    session$setInputs(group = "Biacore buffers", recipe = "HBS-EP+", stock_date = "21.12.2026",
                      stock_comments = "fridge 2")
    set("factor", "10")
    session$setInputs(to_stocks_btn = 1)
    s <- stocks()
    expect_equal(s$substance, "HBS-EP+")
    expect_equal(c(s$conc, s$pH), c(10, 7.4))
    expect_equal(c(s$units, s$solvent, s$date, s$comments),
                 c("x", "Milli-Q water", "21.12.2026", "fridge 2"))
    session$setInputs(to_stocks_btn = 2)                     # the same stock again: refused
    expect_equal(nrow(stocks()), 1)

    # a single component: a stock of the substance, within the limits of the recipe
    session$setInputs(recipe = "Azide stock")
    set("factor", 2)
    set("ph", 7.5)
    session$setInputs(to_stocks_btn = 3)
    expect_equal(nrow(stocks()), 1)
    set("factor", 0.5)
    session$setInputs(to_stocks_btn = 4)
    s <- stocks()[stocks()$substance == "Sodium azide", ]
    expect_equal(c(s$conc, s$pH), c(5, 7.5))
    expect_equal(s$units, "% w/v")
    set("form", "recipe")
    session$setInputs(to_stocks_btn = 5)
    expect_true("Azide stock" %in% stocks()$substance)
  })
})

test_that("the Databases tab shows the recipe editor for Buffer recipes", {
  html <- as.character(mw_database_ui("db"))
  expect_match(html, "buffer_recipes", fixed = TRUE)
  expect_match(html, "db-recipes-recipe", fixed = TRUE)
  a <- module_args()
  testServer(mw_database_server,
             args = list(proteins_db = a$proteins_db, substances_db = a$substances_db,
                         stocks_db = a$stocks_db, liquid_stocks_db = a$liquid_stocks_db,
                         buffer_recipes_db = a$buffer_recipes_db,
                         pipettes_db = a$pipettes_db, data_dir = a$data_dir), {
    session$setInputs(db_selector = "buffer_recipes")
    expect_null(current_df())
    expect_equal(db_info()$type, "buffer_recipes")
  })
})
