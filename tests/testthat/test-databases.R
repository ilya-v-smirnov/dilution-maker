# Databases: load/save round-trips in temporary folders (never data/)

test_that("missing MW files fall back to the built-in databases", {
  d <- local_data_dir()
  s <- load_substances_db(d)
  expect_equal(s$sheet_names, c("Common substances", "Custom substances"))
  expect_equal(lookup_mw("NaCl", s, "Common substances"), 58.44)
  expect_equal(nrow(s[["Custom substances"]]), 0)
  expect_named(s[["Custom substances"]], c("substance", "MW", "supplier", "purity", "cat", "location"))
  p <- load_proteins_db(d)
  expect_equal(lookup_mw("bsa", p), 66500)                     # case-insensitive
  expect_true(is.na(lookup_mw("unobtainium", p)))
})

test_that("custom substances round-trip with supplier, purity and cat#", {
  d <- local_data_dir()
  db <- load_substances_db(d)
  db[["Custom substances"]] <- data.frame(
    substance = c("EDTA Na2", "EDTA Na2"), MW = 372.24,
    supplier = c("Sigma", "Merck"), purity = c(NA, 97), cat = c("", "E5134"),
    stringsAsFactors = FALSE)
  db <- rebuild_mw_all(db)
  save_substances_db(db, d)

  re <- load_substances_db(d)
  expect_equal(get_substance_labels_from_sheet(re, "Custom substances"),
               c("EDTA Na2 Merck 97%", "EDTA Na2 Sigma"))
  e <- lookup_substance_entry(re, "Custom substances", "EDTA Na2 Merck 97%")
  expect_equal(e$purity, 97)
  expect_equal(e$cat, "E5134")
  expect_null(lookup_substance_entry(re, "Custom substances", "nope"))
  expect_equal(nrow(re$all), nrow(re[["Common substances"]]) + 2)
})

test_that("a custom substances file without the new columns still loads", {
  d <- local_data_dir()
  write_db_sheet(data.frame(substance = "EDTA Na2", MW = 372.24),
                 db_file_path(d, "custom_substances"), "Custom substances")
  db <- load_substances_db(d)
  cs <- db[["Custom substances"]]
  expect_equal(cs$supplier, "")
  expect_equal(cs$location, "")
  expect_true(is.na(cs$purity))
  expect_equal(sheet_labels(cs), "EDTA Na2")
  expect_equal(lookup_mw("NaCl", db, "Common substances"), 58.44)   # common file missing -> built-in
})

test_that("substance labels skip empty parts", {
  expect_equal(substance_label(c("A", "A", "A", "A"), c("Merck", "", "Merck", NA),
                               c(97, 99.5, NA, NA)),
               c("A Merck 97%", "A 99.5%", "A Merck", "A"))
})

test_that("available stocks round-trip and resolve variants", {
  d <- local_data_dir()
  expect_equal(nrow(load_stocks_db(d)$data), 0)                 # missing file -> empty
  stocks <- list(data = data.frame(
    substance = c("IgG", "IgG", "BSA"), date = c("02.01.2026", "01.01.2026", "05.01.2026"),
    conc = c(1.2, 2, 10), units = "mg/ml", comments = c("AF647", "", ""),
    stringsAsFactors = FALSE), sheet_name = "Available stocks")
  save_stocks_db(stocks, d)
  re <- load_stocks_db(d)
  expect_equal(get_unique_stock_substances(re), c("BSA", "IgG"))
  v <- get_stock_variants(re, "IgG")
  expect_equal(v$labels, c("01.01.2026", "02.01.2026 - AF647"))
  row <- get_stock_by_variant(re, "IgG", "02.01.2026 - AF647")
  expect_equal(row$conc, 1.2)
  expect_null(get_stock_by_variant(re, "IgG", "missing"))
  expect_equal(augment_name_with_stock("IgG", row), "IgG\t\t\t(02.01.2026 - AF647)")
})

test_that("pipettes round-trip with groups (incl. an empty group)", {
  d <- local_data_dir()
  def <- load_pipettes_db(d)                                    # missing file -> built-in
  expect_equal(nrow(def$data), 6)
  expect_equal(def$groups, DEFAULT_PIPETTE_GROUP)

  db <- def
  db$groups <- c(DEFAULT_PIPETTE_GROUP, "Tissue culture")
  db$data$enabled[db$data$name == "P2"] <- FALSE
  save_pipettes_db(db, d)
  re <- load_pipettes_db(d)
  expect_equal(re$groups, c(DEFAULT_PIPETTE_GROUP, "Tissue culture"))
  expect_false(re$data$enabled[re$data$name == "P2"])
  expect_equal(nrow(enabled_pipettes(re, DEFAULT_PIPETTE_GROUP)), 5)
  expect_equal(nrow(group_pipettes(re, "Tissue culture")), 0)
})

test_that("stocks edited by hand in Excel load with canonical units", {
  d <- local_data_dir()
  dir.create(file.path(d, PRIVATE_DATA_DIR))
  greek_mu <- intToUtf8(0x3bc)
  openxlsx::write.xlsx(
    data.frame(substance = c("A", "B", "C", "D"), date = "01.01.2026",
               conc = c("5", "2", "abc", "1"),
               units = c(paste0(greek_mu, "g/ml"), "mg/mL", "nM", "g/L"),
               comments = "", stringsAsFactors = FALSE),
    db_file_path(d, "stocks"))
  expect_no_warning(s <- load_stocks_db(d)$data)
  expect_equal(s$units, c(UGML, "mg/ml", "nM", "g/L"))    # unknown unit kept for reporting
  expect_true(all(s$units[1:3] %in% ALL_CONC_UNITS))
  expect_equal(s$conc, c(5, 2, NA, 1))                    # non-numeric -> NA, no crash
})

test_that("MW entries are added and edited with the same checks", {
  df <- get_builtin_substances()[["Common substances"]]
  add <- function(..., d = df) add_mw_entry(d, "Common substances", ...)
  expect_match(add(" ", 10)$error, "name is required")
  expect_match(add("X", NA)$error, "MW")
  expect_match(add("X", NULL)$error, "MW")
  expect_match(add("nacl", 58)$error, "already exists")
  i <- match("NaCl", df$substance)
  res <- add("nacl", 58, replace = i)                      # own name: not a duplicate
  expect_equal(nrow(res$data), nrow(df))
  expect_equal(res$data$MW[res$data$substance == "nacl"], 58)
  expect_match(add("KCl", 58, replace = i)$error, "already exists")

  custom <- add_mw_entry(empty_custom_substances_df(), "Custom substances", "X", 10,
                         supplier = "Merck", purity = 97)
  expect_equal(custom$label, "X Merck 97%")
  expect_match(add_mw_entry(custom$data, "Custom substances", "X", 10, purity = 150)$error,
               "Purity")
})

test_that("recipes that name a substance are found, alternatives included", {
  db <- load_buffer_recipes_db(local_data_dir())
  used <- recipes_using_substance(db, "sodium azide")
  expect_true(length(used) > 0)
  expect_equal(recipes_using_substance(db, "unobtainium"), character(0))
  i <- which(db$items$type == "component")[1]
  db$items$alternatives[i] <- "Salt A; Salt B"
  expect_equal(recipes_using_substance(db, "salt b"), db$items$recipe[i])
})
