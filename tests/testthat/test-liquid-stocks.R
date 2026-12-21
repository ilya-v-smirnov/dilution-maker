# Liquid stocks database: reagent stock solutions used by buffer recipes

liquid_df <- function() {
  r1 <- add_liquid_stock(empty_liquid_stocks_df(), "Sodium azide", 10, "% w/v",
                         solvent = "water", comments = "fridge 2")$data
  add_liquid_stock(r1, "EDTA", 0.5, "M", solvent = "water", pH = 8,
                   date = "12.10.2025")$data
}

test_that("solution units include percent, fold and activity units", {
  expect_true(all(c("M", "mM", UM, "mg/ml", UGML, "% w/v", "% v/v", "x", "U/ml") %in%
                  SOLUTION_CONC_UNITS))
  expect_equal(canonical_solution_unit(c("%w/v", "% (v/v)", "w/v %", "X", "u/mL", "MM",
                                         "ug/ml", "%")),
               c("% w/v", "% v/v", "% w/v", "x", "U/ml", "mM", UGML, "%"))
  expect_equal(format_value_unit(c(10, 10, 0.5), c("% w/v", "x", "M")),
               c("10% w/v", "10x", "0.5 M"))
})

test_that("labels show concentration, solvent, pH, date and comments", {
  expect_equal(liquid_stock_label(10, "% w/v", "water", NA, "", "fridge 2"),
               "10% w/v, water - fridge 2")
  expect_equal(liquid_stock_label(0.5, "M", "water", 8, "12.10.2025", ""),
               "0.5 M, water, pH 8, 12.10.2025")
  expect_equal(liquid_stock_label(100, "x", "", NA, "", ""), "100x")
  expect_equal(liquid_stock_label(numeric(0), character(0)), character(0))
})

test_that("entries are validated and duplicates rejected", {
  df <- liquid_df()
  expect_equal(df$substance, c("EDTA", "Sodium azide"))
  expect_match(add_liquid_stock(df, "", 1, "M")$error, "Substance")
  expect_match(add_liquid_stock(df, "Tris", 0, "M")$error, "positive")
  expect_match(add_liquid_stock(df, "Tris", 1, "mg")$error, "Unknown unit")
  expect_match(add_liquid_stock(df, "Glycerol", 120, "% v/v")$error, "100%")
  expect_match(add_liquid_stock(df, "Tris", 1, "M", pH = 15)$error, "pH")
  expect_match(add_liquid_stock(df, "edta", 0.5, "M", solvent = "water", pH = 8,
                                date = "12.10.2025")$error, "already exists")
  # same substance, another concentration: a second variant
  two <- add_liquid_stock(df, "EDTA", 0.25, "M", solvent = "water", pH = 8)$data
  expect_length(get_liquid_stock_variants(list(data = two), "EDTA")$labels, 2)
})

test_that("editing replaces one stock and allows keeping its label", {
  df <- liquid_df()
  i <- find_liquid_stock(df, "edta", "0.5 M, water, pH 8, 12.10.2025")
  same <- add_liquid_stock(df, "EDTA", 0.5, "M", solvent = "water", pH = 8,
                           date = "12.10.2025", replace = i)
  expect_equal(same$data, df)
  moved <- add_liquid_stock(df, "Tris", 1, "M", solvent = "water", pH = 7.5, replace = i)$data
  expect_equal(moved$substance, c("Sodium azide", "Tris"))
  # the label of another stock is still a duplicate
  expect_match(add_liquid_stock(df, "Sodium azide", 10, "% w/v", solvent = "water",
                                comments = "fridge 2", replace = i)$error, "already exists")
  expect_true(is.na(find_liquid_stock(df, "EDTA", "nope")))
})

test_that("lookup and removal work by substance and label", {
  db <- list(data = liquid_df())
  expect_equal(get_liquid_stock_substances(db), c("EDTA", "Sodium azide"))
  v <- get_liquid_stock_variants(db, "sodium azide")
  expect_equal(v$labels, "10% w/v, water - fridge 2")
  expect_equal(get_liquid_stock(db, "EDTA", "0.5 M, water, pH 8, 12.10.2025")$pH, 8)
  expect_null(get_liquid_stock(db, "EDTA", "nope"))
  expect_equal(remove_liquid_stock(db$data, "EDTA", "nope"), db$data)
  expect_equal(remove_liquid_stock(db$data, "EDTA", "0.5 M, water, pH 8, 12.10.2025")$substance,
               "Sodium azide")
})

test_that("liquid stocks round-trip through the file, also when edited in Excel", {
  d <- local_data_dir()
  expect_equal(nrow(load_liquid_stocks_db(d)$data), 0)          # missing file -> empty
  save_liquid_stocks_db(list(data = liquid_df()), d)
  expect_equal(load_liquid_stocks_db(d)$data, liquid_df())

  # hand-made file: own unit spelling, no pH/date columns, an empty row
  openxlsx::write.xlsx(data.frame(substance = c("Tween-20", NA), conc = c(10, 1),
                                  units = c("%v/v", "M"), solvent = c("water", ""),
                                  comments = c("", ""), stringsAsFactors = FALSE),
                       db_file_path(d, "liquid_stocks"))
  s <- load_liquid_stocks_db(d)$data
  expect_equal(s$substance, "Tween-20")
  expect_equal(s$units, "% v/v")
  expect_true(is.na(s$pH))
  expect_equal(s$date, "")
})
