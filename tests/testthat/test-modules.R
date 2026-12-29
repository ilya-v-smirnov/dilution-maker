# Tab modules end-to-end with shiny::testServer: inputs -> instruction ->
# memory, and Databases add/edit/remove (saved to a temporary data folder).

test_that("Single Dilution tab calculates and saves to memory", {
  a <- module_args()
  testServer(single_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db, pipettes_db = a$pipettes_db), {
    session$setInputs(stock_val = 1.7, stock_unit = "mg/ml", target_val = 10, target_unit = UGML,
                      final_vol = 10, final_vol_unit = "ml", diluent = "PBS", solution_name = "Ab",
                      use_approx = TRUE, use_stock = FALSE,
                      precision_mode = "manual", stock_precision = 3, diluent_precision = 3)
    expect_equal(output$instruction_text,
                 paste0("10 ", UGML, " Ab in PBS\n58.8 ", UL, " stock + 10 ml PBS | DF: 170x"))

    # pipette mode with pipette names shown
    session$setInputs(precision_mode = "pipette", pipette_group = DEFAULT_PIPETTE_GROUP,
                      show_pipettes = TRUE)
    expect_match(output$instruction_text, "(P100)", fixed = TRUE)

    session$setInputs(save_btn = 1)
    expect_equal(length(a$memory()$single_dilution), 1)

    # impossible dilution: no instruction, error shown
    session$setInputs(target_val = 5, target_unit = "mg/ml")
    expect_error(output$instruction_text)
    expect_match(as.character(output$errors_ui$html), "dilution is impossible")
  })
})

test_that("Single Dilution tab uses an available stock", {
  a <- module_args()
  a$stocks_db(list(data = data.frame(substance = "IgG", date = "01.01.2026", conc = 2,
                                     units = "mg/ml", comments = "lot 7",
                                     stringsAsFactors = FALSE),
                   sheet_name = "Available stocks"))
  testServer(single_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db, pipettes_db = a$pipettes_db), {
    session$setInputs(use_stock = TRUE, stock_substance = "IgG", stock_variant = "01.01.2026 - lot 7",
                      stock_val = 2, stock_unit = "mg/ml", target_val = 20, target_unit = UGML,
                      final_vol = 1, final_vol_unit = "ml", diluent = "PBS", use_approx = TRUE,
                      precision_mode = "manual", stock_precision = 3, diluent_precision = 3)
    # 2 mg/ml -> 20 µg/ml in 1 ml: DF 100, 10 µl + 0.99 ml
    expect_equal(output$instruction_text, paste0(
      "20 ", UGML, " IgG\t\t\t(01.01.2026 - lot 7) in PBS\n10 ", UL, " stock + 0.99 ml PBS | DF: 100x"))
  })
})

test_that("Multi-Step Planner tab builds the plan", {
  a <- module_args()
  testServer(multistep_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db, pipettes_db = a$pipettes_db), {
    session$setInputs(stock_val = 10, stock_unit = "mg/ml", target_val = 1, target_unit = "ng/ml",
                      final_vol = 10, final_vol_unit = "ml", diluent = "PBS", solution_name = "",
                      use_stock = FALSE, max_df = 500, min_pipette = 0.5, intermediate_vol = 500,
                      precision_mode = "manual", stock_precision = 3, diluent_precision = 3)
    expect_match(output$instruction_text, "Total DF: 10000000x in 3 step(s)", fixed = TRUE)
    session$setInputs(n_steps = "5")
    expect_match(output$instruction_text, "Total DF: 10000000x in 5 step(s)", fixed = TRUE)
    session$setInputs(n_steps = "auto")
    expect_match(output$instruction_text, "Total DF: 10000000x in 3 step(s)", fixed = TRUE)
    session$setInputs(save_btn = 1)
    expect_equal(length(a$memory()$multistep_dilution), 1)
  })
})

test_that("Multi-Step Planner header shows an available stock", {
  a <- module_args()
  a$stocks_db(list(data = data.frame(substance = "Antibody", date = "12.10.2026", conc = 10,
                                     units = "mg/ml", comments = "AF647 DOL 1.73",
                                     stringsAsFactors = FALSE),
                   sheet_name = "Available stocks"))
  testServer(multistep_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db, pipettes_db = a$pipettes_db), {
    session$setInputs(use_stock = TRUE, stock_substance = "Antibody",
                      stock_variant = "12.10.2026 - AF647 DOL 1.73",
                      stock_val = 10, stock_unit = "mg/ml", target_val = 1, target_unit = "ng/ml",
                      final_vol = 10, final_vol_unit = "ml", diluent = "PBS", n_steps = "auto",
                      max_df = 500, min_pipette = 0.5, intermediate_vol = 500,
                      precision_mode = "manual", stock_precision = 3, diluent_precision = 3)
    expect_match(output$instruction_text, paste0(
      "10 mg/ml Antibody \u2192 1 ng/ml in PBS \t\t (12.10.2026 - AF647 DOL 1.73)\n",
      "Total DF: 10000000x in 3 step(s)"), fixed = TRUE)
    # saved results keep naming the stock variant (history, consumption)
    session$setInputs(save_btn = 1)
    expect_match(a$memory()$multistep_dilution[[1]]$solution_name, "AF647 DOL 1.73")
  })
})

test_that("MW-Based tab converts with a database MW", {
  a <- module_args()
  testServer(mw_based_server,
             args = list(memory = a$memory, mw_db = a$proteins_db, stocks_db = a$stocks_db,
                         pipettes_db = a$pipettes_db), {
    session$setInputs(mw_source = "Common proteins", substance_db = "IgG (human)",
                      use_stock = FALSE, stock_val = 1, stock_unit = "mg/ml",
                      target_val = 10, target_unit = "nM", final_vol = 1, final_vol_unit = "ml",
                      diluent = "PBS", precision_mode = "manual",
                      stock_precision = 3, diluent_precision = 3)
    expect_match(output$instruction_text, "6670 nM (MW: 150000 Da)", fixed = TRUE)
    expect_match(output$instruction_text, paste0("1.5 ", UL, " stock + 1 ml PBS | DF: 667x"), fixed = TRUE)
  })
})

test_that("Dry Substance tab applies purity for custom and manual entries", {
  a <- module_args()
  db <- isolate(a$substances_db())
  db[["Custom substances"]] <- data.frame(substance = "EDTA Na2", MW = 372.24, supplier = "Merck",
                                          purity = 99, cat = "E5134", location = "shelf 3",
                                          stringsAsFactors = FALSE)
  a$substances_db(rebuild_mw_all(db))
  testServer(dry_substance_server, args = list(memory = a$memory, mw_db = a$substances_db), {
    session$setInputs(mw_source = "Custom substances", substance_db = "EDTA Na2 Merck 99%",
                      target_val = 0.5, target_unit = "M", final_vol = 100, final_vol_unit = "ml",
                      solvent = "Water")
    html <- as.character(output$instruction_text$html)
    expect_match(html, "<strong>EDTA Na2</strong> [MW: 372.24] \u2192 <strong>0.5 M</strong>:",
                 fixed = TRUE)
    expect_match(html, "18.8 g + 100 ml Water", fixed = TRUE)
    expect_match(html, "Merck | cat# E5134 | purity 99% | shelf 3", fixed = TRUE)
    # Details name the location of a custom substance
    expect_match(output$details_table, "<td> Location </td> <td> shelf 3 </td>", fixed = TRUE)

    # manual entry: 100 mM NaCl, 100 ml, 99% -> 584.4 mg / 0.99 = 590 mg
    session$setInputs(mw_source = "manual", substance_manual = "NaCl", mw_manual = 58.44,
                      purity_manual = 99, target_val = 100, target_unit = "mM")
    html <- as.character(output$instruction_text$html)
    expect_match(html, "590 mg + 100 ml Water", fixed = TRUE)
    expect_match(html, "purity 99%", fixed = TRUE)
    expect_false(grepl("Location", output$details_table))
    session$setInputs(purity_manual = 120)                          # invalid -> no result
    expect_error(output$instruction_text)
    session$setInputs(purity_manual = NA, save_btn = 1)
    expect_equal(length(a$memory()$dry_substance), 1)
  })
})

test_that("Databases tab adds and removes custom substances and saves the file", {
  a <- module_args()
  testServer(mw_database_server,
             args = list(proteins_db = a$proteins_db, substances_db = a$substances_db,
                         stocks_db = a$stocks_db, liquid_stocks_db = a$liquid_stocks_db,
                         buffer_recipes_db = a$buffer_recipes_db,
                         pipettes_db = a$pipettes_db, data_dir = a$data_dir), {
    session$setInputs(db_selector = "subst_custom", new_substance = "EDTA Na2", new_mw = 372.24,
                      new_supplier = "Merck", new_purity = 97, new_cat = "E5134",
                      new_location = "shelf 3", add_btn = 1)
    expect_equal(sheet_labels(a$substances_db()[["Custom substances"]]), "EDTA Na2 Merck 97%")

    # duplicate (case-insensitive) and invalid purity are rejected
    session$setInputs(new_substance = "edta na2", new_mw = 372.24, new_supplier = "merck",
                      new_purity = 97, add_btn = 2)
    session$setInputs(new_substance = "X", new_mw = 10, new_supplier = "", new_purity = 150, add_btn = 3)
    expect_equal(nrow(a$substances_db()[["Custom substances"]]), 1)

    # saved to the (temporary) data folder
    on_disk <- load_substances_db(a$data_dir)[["Custom substances"]]
    expect_equal(on_disk$cat, "E5134")
    expect_equal(on_disk$location, "shelf 3")

    session$setInputs(entry = "EDTA Na2 Merck 97%", remove_btn = 1)
    expect_equal(nrow(a$substances_db()[["Custom substances"]]), 0)
  })
})

test_that("Databases tab adds stocks and pipettes", {
  a <- module_args()
  testServer(mw_database_server,
             args = list(proteins_db = a$proteins_db, substances_db = a$substances_db,
                         stocks_db = a$stocks_db, liquid_stocks_db = a$liquid_stocks_db,
                         buffer_recipes_db = a$buffer_recipes_db,
                         pipettes_db = a$pipettes_db, data_dir = a$data_dir), {
    session$setInputs(db_selector = "stocks", new_substance = "IgG", new_date = "01.01.2026",
                      new_conc = 2, new_units = "mg/ml", new_comments = "", add_btn = 1)
    expect_equal(nrow(load_stocks_db(a$data_dir)$data), 1)

    session$setInputs(db_selector = "pipettes", pip_group = DEFAULT_PIPETTE_GROUP,
                      new_pip_name = "P5000", new_pip_min = 500, new_pip_max = 5000,
                      new_pip_inc = 10, add_btn = 2)
    expect_true("P5000" %in% load_pipettes_db(a$data_dir)$data$name)

    # max <= min is rejected
    session$setInputs(new_pip_name = "Pbad", new_pip_min = 10, new_pip_max = 5,
                      new_pip_inc = 1, add_btn = 3)
    expect_false("Pbad" %in% a$pipettes_db()$data$name)
  })
})

test_that("Databases tab adds and removes liquid stocks and saves the file", {
  a <- module_args()
  testServer(mw_database_server,
             args = list(proteins_db = a$proteins_db, substances_db = a$substances_db,
                         stocks_db = a$stocks_db, liquid_stocks_db = a$liquid_stocks_db,
                         buffer_recipes_db = a$buffer_recipes_db,
                         pipettes_db = a$pipettes_db, data_dir = a$data_dir), {
    session$setInputs(db_selector = "liquid_stocks", new_substance = "Sodium azide",
                      new_liq_conc = 10, new_liq_units = "% w/v", new_liq_solvent = "water",
                      new_liq_ph = NA, new_liq_date = "", new_liq_comments = "fridge 2",
                      add_btn = 1)
    session$setInputs(new_substance = "EDTA", new_liq_conc = 0.5, new_liq_units = "M",
                      new_liq_solvent = "water", new_liq_ph = 8, new_liq_date = "12.10.2025",
                      new_liq_comments = "", add_btn = 2)
    expect_equal(a$liquid_stocks_db()$data$substance, c("EDTA", "Sodium azide"))
    on_disk <- load_liquid_stocks_db(a$data_dir)$data
    expect_equal(on_disk$pH, c(8, NA))
    expect_equal(on_disk$units, c("M", "% w/v"))

    # the same stock again, a bad pH and a missing concentration are rejected
    session$setInputs(new_substance = "edta", new_liq_conc = 0.5, new_liq_units = "M",
                      new_liq_solvent = "water", new_liq_ph = 8, new_liq_date = "12.10.2025",
                      add_btn = 3)
    session$setInputs(new_substance = "Tris", new_liq_conc = 1, new_liq_ph = 15, add_btn = 4)
    session$setInputs(new_substance = "Tris", new_liq_conc = NA, new_liq_ph = 8, add_btn = 5)
    expect_equal(nrow(a$liquid_stocks_db()$data), 2)

    # the variant list follows the chosen substance; removal saves the file
    session$setInputs(entry = "Sodium azide")
    session$setInputs(entry_variant = "10% w/v, water - fridge 2", remove_btn = 1)
    expect_equal(load_liquid_stocks_db(a$data_dir)$data$substance, "EDTA")
  })
})

# Databases tab server with temporary databases; `a` = module_args()
test_databases_tab <- function(a, expr) {
  args <- a[c("proteins_db", "substances_db", "stocks_db", "liquid_stocks_db",
              "buffer_recipes_db", "pipettes_db", "data_dir")]
  expr <- substitute(expr)
  eval(bquote(testServer(mw_database_server, args = args, .(expr))),
       list(args = args), parent.frame())
}

test_that("Databases tab edits custom substances in place and saves the file", {
  a <- module_args()
  db <- isolate(a$substances_db())
  db[["Custom substances"]] <- data.frame(
    substance = c("EDTA Na2", "EDTA Na2"), MW = 372.24, supplier = c("Merck", "Sigma"),
    purity = c(97, NA), cat = c("E5134", ""), location = "", stringsAsFactors = FALSE)
  a$substances_db(rebuild_mw_all(db))
  test_databases_tab(a, {
    session$setInputs(db_selector = "subst_custom", entry = "EDTA Na2 Merck 97%", edit_btn = 1)
    session$setInputs(edit_substance = "EDTA Na2", edit_mw = 372.3, edit_supplier = "Merck",
                      edit_purity = 99, edit_cat = "E5134", edit_location = " room 12 ",
                      edit_save = 1)
    on_disk <- load_substances_db(a$data_dir)[["Custom substances"]]
    expect_equal(sheet_labels(on_disk), c("EDTA Na2 Merck 99%", "EDTA Na2 Sigma"))
    expect_equal(on_disk$MW, c(372.3, 372.24))
    expect_equal(on_disk$location, c("room 12", ""))
    expect_equal(sum(a$substances_db()$all$substance == "EDTA Na2"), 2)

    # another entry's identity and invalid values are rejected; the dialog can
    # then be corrected and saved
    session$setInputs(entry = "EDTA Na2 Sigma", edit_btn = 2)
    session$setInputs(edit_supplier = "merck", edit_save = 2)
    session$setInputs(edit_supplier = "Sigma", edit_mw = -1, edit_save = 3)
    expect_equal(load_substances_db(a$data_dir)[["Custom substances"]], on_disk)
    session$setInputs(edit_mw = 372, edit_save = 4)
    expect_equal(a$substances_db()[["Custom substances"]]$MW, c(372.3, 372))
  })
})

test_that("Databases tab edits common substances and proteins", {
  a <- module_args()
  test_databases_tab(a, {
    session$setInputs(db_selector = "subst_common", entry = "NaCl", edit_btn = 1)
    session$setInputs(edit_substance = "NaCl", edit_mw = 58.443, edit_save = 1)
    expect_equal(lookup_mw("NaCl", load_substances_db(a$data_dir)), 58.443)
    expect_false(file.exists(db_file_path(a$data_dir, "custom_substances")))

    session$setInputs(db_selector = "prot_common", entry = "BSA", edit_btn = 2)
    session$setInputs(edit_substance = "BSA (bovine)", edit_mw = 66430, edit_save = 2)
    p <- load_proteins_db(a$data_dir)
    expect_equal(lookup_mw("BSA (bovine)", p), 66430)
    expect_true(is.na(lookup_mw("BSA", p)))
  })
})

test_that("Databases tab edits one variant of an available stock", {
  a <- module_args()
  a$stocks_db(list(data = data.frame(
    substance = "IgG", date = c("01.01.2026", "02.01.2026"), conc = c(2, 3),
    units = c("mg/ml", "g/L"), comments = "", stringsAsFactors = FALSE),
    sheet_name = "Available stocks"))
  test_databases_tab(a, {
    session$setInputs(db_selector = "stocks", entry = "IgG", entry_variant = "02.01.2026",
                      edit_btn = 1)
    # the unknown unit is not silently replaced
    session$setInputs(edit_substance = "IgG", edit_date = "02.01.2026", edit_conc = 2.5,
                      edit_units = "g/L", edit_comments = "lot 7", edit_save = 1)
    expect_equal(a$stocks_db()$data$conc, c(2, 3))
    session$setInputs(edit_units = "mg/ml", edit_save = 2)
    s <- load_stocks_db(a$data_dir)$data
    expect_equal(s$conc, c(2, 2.5))
    expect_equal(s$units, c("mg/ml", "mg/ml"))
    expect_equal(s$comments, c("", "lot 7"))
  })
})

test_that("Databases tab edits liquid stocks", {
  a <- module_args()
  a$liquid_stocks_db(list(data = add_liquid_stock(
    empty_liquid_stocks_df(), "EDTA", 0.5, "M", solvent = "water", pH = 8)$data,
    sheet_name = LIQUID_STOCKS_SHEET))
  test_databases_tab(a, {
    session$setInputs(db_selector = "liquid_stocks", entry = "EDTA",
                      entry_variant = "0.5 M, water, pH 8", edit_btn = 1)
    session$setInputs(edit_substance = "EDTA", edit_liq_conc = 0.25, edit_liq_units = "M",
                      edit_liq_solvent = "water", edit_liq_ph = 8, edit_liq_date = "",
                      edit_liq_comments = "fridge 2", edit_save = 1)
    s <- load_liquid_stocks_db(a$data_dir)$data
    expect_equal(liquid_stock_labels(s), "0.25 M, water, pH 8 - fridge 2")
  })
})

test_that("Databases tab edits a pipette of the selected group only", {
  a <- module_args()
  p <- isolate(a$pipettes_db())
  p$data$enabled[p$data$name == "P20"] <- FALSE
  p$data <- rbind(p$data, transform(p$data[p$data$name == "P20", ], group = "Culture"))
  p$groups <- c(p$groups, "Culture")
  a$pipettes_db(p)
  test_databases_tab(a, {
    session$setInputs(db_selector = "pipettes", pip_group = "Culture", entry = "P20",
                      edit_btn = 1)
    session$setInputs(edit_pip_name = "P25", edit_pip_min = 2.5, edit_pip_max = 25,
                      edit_pip_inc = 0.05, edit_save = 1)
    re <- load_pipettes_db(a$data_dir)
    changed <- group_pipettes(re, "Culture")
    expect_equal(changed$name, "P25")
    expect_equal(changed$max_volume, 25)
    expect_false(changed$enabled)                              # state kept
    expect_equal(group_pipettes(re, DEFAULT_PIPETTE_GROUP)$name,
                 c("P2", "P10", "P20", "P100", "P200", "P1000"))
  })
})

stock_row <- function(conc, units, substance = "IgG") {
  list(data = data.frame(substance = substance, date = "01.01.2026", conc = conc,
                         units = units, comments = "", stringsAsFactors = FALSE),
       sheet_name = "Available stocks")
}

test_that("an available stock is used directly, whatever the locked fields show", {
  a <- module_args()
  a$stocks_db(stock_row(2, "mg/ml"))
  testServer(single_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db, pipettes_db = a$pipettes_db), {
    # the stock fields still hold the values of a previous calculation
    session$setInputs(use_stock = TRUE, stock_substance = "IgG", stock_variant = "01.01.2026",
                      stock_val = 999, stock_unit = "M", target_val = 20, target_unit = UGML,
                      final_vol = 1, final_vol_unit = "ml", diluent = "PBS", use_approx = TRUE,
                      precision_mode = "manual", stock_precision = 3, diluent_precision = 3)
    expect_match(output$instruction_text, paste0("10 ", UL, " stock + 0.99 ml PBS | DF: 100x"),
                 fixed = TRUE)
  })
})

test_that("a stock with an unrecognised unit is reported instead of silently miscalculated", {
  a <- module_args()
  a$stocks_db(stock_row(2, "g/L"))
  testServer(single_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db, pipettes_db = a$pipettes_db), {
    session$setInputs(use_stock = TRUE, stock_substance = "IgG", stock_variant = "01.01.2026",
                      stock_val = 2, stock_unit = "mg/ml", target_val = 20, target_unit = UGML,
                      final_vol = 1, final_vol_unit = "ml", diluent = "PBS", use_approx = TRUE,
                      precision_mode = "manual", stock_precision = 3, diluent_precision = 3)
    expect_error(output$instruction_text)
    expect_match(as.character(output$errors_ui$html), "g/L.+is not recognised")
    session$setInputs(save_btn = 1)
    expect_equal(count_saved(a$memory()), 0)
  })
  testServer(multistep_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db, pipettes_db = a$pipettes_db), {
    session$setInputs(use_stock = TRUE, stock_substance = "IgG", stock_variant = "01.01.2026",
                      stock_val = 2, stock_unit = "mg/ml", target_val = 1, target_unit = "ng/ml",
                      final_vol = 1, final_vol_unit = "ml", diluent = "PBS",
                      max_df = 500, min_pipette = 0.5, intermediate_vol = 500,
                      precision_mode = "manual", stock_precision = 3, diluent_precision = 3)
    expect_error(output$instruction_text)
    expect_match(as.character(output$errors_ui$html), "is not recognised")
  })
})

test_that("MW-Based tab takes concentration and unit from the selected stock", {
  a <- module_args()
  a$stocks_db(stock_row(2, "mg/ml", substance = "IgG (human)"))
  testServer(mw_based_server,
             args = list(memory = a$memory, mw_db = a$proteins_db, stocks_db = a$stocks_db,
                         pipettes_db = a$pipettes_db), {
    session$setInputs(mw_source = "Common proteins", substance_db = "IgG (human)",
                      use_stock = TRUE, stock_variant = "01.01.2026",
                      stock_val = 1, stock_unit = "mg/ml",         # stale field values
                      target_val = 10, target_unit = "nM", final_vol = 1, final_vol_unit = "ml",
                      diluent = "PBS", precision_mode = "manual",
                      stock_precision = 3, diluent_precision = 3)
    # 2 mg/ml = 13333 nM -> DF 1333, 0.75 µl
    expect_match(output$instruction_text, "Stock: 2 mg/ml = 13300 nM (MW: 150000 Da)", fixed = TRUE)
    expect_match(output$instruction_text, paste0("0.75 ", UL, " stock + 1 ml PBS | DF: 1330x"),
                 fixed = TRUE)

    a$stocks_db(stock_row(2, "g/L", substance = "IgG (human)"))
    session$flushReact()
    expect_error(output$instruction_text)
    expect_match(as.character(output$stock_match_msg$html), "is not recognised")
  })
})

test_that("Multi-Step Planner tab rejects a max DF of 1 with a message", {
  a <- module_args()
  testServer(multistep_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db, pipettes_db = a$pipettes_db), {
    session$setInputs(stock_val = 10, stock_unit = "mg/ml", target_val = 1, target_unit = "ng/ml",
                      final_vol = 10, final_vol_unit = "ml", diluent = "PBS", solution_name = "",
                      use_stock = FALSE, max_df = 1, min_pipette = 0.5, intermediate_vol = 500,
                      precision_mode = "manual", stock_precision = 3, diluent_precision = 3)
    expect_error(output$instruction_text)
    expect_match(as.character(output$errors_ui$html), "Max DF per step must be greater than 1")
  })
})
