# Dilution series made from a saved recipe

test_that("first transfer must fit the volumes printed in both instructions", {
  for (calculate in list(calculate_single_dilution, plan_multistep_dilution)) {
    r <- calculate(100, "mM", 10, "mM", 1.54, "ml", precision = manual_precision(1, 1))
    expect_equal(series_stock_info(r)$volume_L, 0.0012)
    for (ignore in c(FALSE, TRUE)) {
      expect_error(calculate_dilution_series(r, "factor", 1.1, 1, volume = 0.14,
                   volume_unit = "ml", ignore_insufficient = ignore),
                   "1.2 ml prepared, but dilution 2 alone takes 1.4 ml", fixed = TRUE)
    }
  }
  r <- calculate_single_dilution(100, "mM", 10, "mM", 1.6, "ml")
  # The P1000 rounds 359 ul up to 360 ul, exceeding the prepared 359 ul.
  dry <- calculate_dry_substance("NaCl", 58.44, 1, "M", 359.04, UL)
  expect_equal(series_stock_info(dry)$volume_L, 359e-6)
  expect_error(calculate_dilution_series(dry, "factor", 2, 1, volume = 359, volume_unit = UL,
               precision = pipette_precision(), ignore_insufficient = TRUE),
               "dilution 2 alone takes 0.36 ml", fixed = TRUE)
  expect_error(calculate_dilution_series(r, "factor", 2, 1, volume = 1.6, volume_unit = "ml",
               precision = manual_precision(1, 3), ignore_insufficient = TRUE),
               "dilution 2 alone takes 2 ml")
})

test_that("rounded volumes govern later transfers and visible remaining volumes", {
  r <- calculate_single_dilution(100, "mM", 10, "mM", 10, "ml")
  expect_error(calculate_dilution_series(r, "targets", targets = c(6.5, 6.4, 6.3, 6.2),
               volume = 0.55, volume_unit = "ml", precision = manual_precision(1, 1)),
               "dilution 2 makes 1.8 ml but dilution 3 takes 2 ml", fixed = TRUE)
  s <- calculate_dilution_series(r, "factor", 2, 2, volume = 1.4, volume_unit = "ml",
                                 precision = manual_precision(1, 1))
  expect_match(s$warnings, "below the requested 1.4 ml", fixed = TRUE)
  expect_equal(dilution_series_table(s)$Remains, c("1 ml", "2 ml"))
  expect_equal(s$steps[[1]]$remains_L, 0.0014)
  expect_error(calculate_dilution_series(r, "factor", 10001, 1, volume = 1,
               volume_unit = UL, precision = pipette_precision()), "rounds to zero")
})

UNM <- "nM"

dextran_memory <- function() {
  r <- calculate_mw_based_preparation("Dextran-647, 10 kDa\t\t\t(30.09.2026 - AF647 DOL 2.0)",
                                      10000, "Custom", 2, "mg/ml", 50, UNM, 4, "ml",
                                      diluent = "cRPMI")
  save_to_memory(init_memory(), r)
}

test_that("fixed-factor series reproduces the bench example", {
  m <- dextran_memory()
  r <- m$mw_based_preparation[[1]]
  s <- calculate_dilution_series(r, "factor", factor = 2, n_dilutions = 3,
                                 volume = 2, volume_unit = "ml")
  expect_equal(s$lines, c(
    "\t2) 25 nM: 2 ml + 2 ml cRPMI | DF: 8000x",
    "\t3) 12.5 nM: 2 ml + 2 ml cRPMI | DF: 16000x",
    "\t4) 6.25 nM: 2 ml + 2 ml cRPMI | DF: 32000x"))
  expect_false(s$insufficient)

  m <- attach_series(m, r$memory_id, s)
  txt <- recipe_text(m$mw_based_preparation[[1]], FALSE)
  expect_match(txt, "| DF: 4000x\n\nDilution series:\n\t2) 25 nM", fixed = TRUE)

  # fractional factor: total T = V f / (f - 1), take T / f, add V
  s3 <- calculate_dilution_series(r, "factor", factor = 2.5, n_dilutions = 1,
                                  volume = 0.6, volume_unit = "ml")
  expect_equal(s3$steps[[1]]$total_L, 1e-3)
  expect_equal(s3$steps[[1]]$transfer_L, 4e-4)
  expect_equal(s3$steps[[1]]$diluent_L, 6e-4)
  expect_equal(s3$steps[[1]]$conc_text, "20")
})

test_that("target-concentration series is calculated backwards from the minimum volume", {
  r <- dextran_memory()$mw_based_preparation[[1]]
  s <- calculate_dilution_series(r, "targets", targets = c(30, 10, 6, 3),
                                 volume = 1, volume_unit = "ml")
  tot <- vapply(s$steps, function(x) x$total_L, numeric(1)) * 1e3
  take <- vapply(s$steps, function(x) x$transfer_L, numeric(1)) * 1e3
  rem <- vapply(s$steps, function(x) x$remains_L, numeric(1)) * 1e3
  expect_equal(tot, c(1.9 / 3 + 1, 1.9, 1.5, 1))
  expect_equal(take, c((1.9 / 3 + 1) * 30 / 50, 1.9 / 3, 0.9, 0.5))
  expect_equal(rem, c(1, 1, 1, 1))
  expect_equal(s$lines[4], "\t5) 3 nM: 0.5 ml + 0.5 ml cRPMI | DF: 66700x")

  # targets in another unit of the same kind
  s2 <- calculate_dilution_series(r, "targets", targets = 0.01, target_unit = "\u00b5M",
                                  volume = 1, volume_unit = "ml")
  expect_equal(s2$steps[[1]]$step_df, 5)

  expect_error(calculate_dilution_series(r, "targets", targets = c(10, 30),
                                         volume = 1, volume_unit = "ml"),
               "must decrease: 30 nM is not lower than 10 nM")
  expect_error(calculate_dilution_series(r, "targets", targets = 60,
                                         volume = 1, volume_unit = "ml"),
               "not lower than the stock")
  expect_error(calculate_dilution_series(r, "targets", targets = 1, target_unit = "ng/ml",
                                         volume = 1, volume_unit = "ml"),
               "must be molar")
})

test_that("too little stock is an error unless ignored", {
  r <- dextran_memory()$mw_based_preparation[[1]]
  expect_error(calculate_dilution_series(r, "factor", factor = 2, n_dilutions = 3,
                                         volume = 3, volume_unit = "ml"),
               "Not enough stock solution: 4 ml prepared, but 6 ml is needed")
  s <- calculate_dilution_series(r, "factor", factor = 2, n_dilutions = 3,
                                 volume = 3, volume_unit = "ml", ignore_insufficient = TRUE)
  expect_true(s$insufficient)
  expect_true(any(grepl("Stock volume check ignored", s$warnings)))
  # the transfer to dilution 2 itself must fit even when the check is ignored
  expect_error(calculate_dilution_series(r, "factor", factor = 1.5, n_dilutions = 2,
                                         volume = 3, volume_unit = "ml",
                                         ignore_insufficient = TRUE),
               "4 ml prepared, but dilution 2 alone takes 6 ml")
  s4 <- calculate_dilution_series(r, "factor", factor = 2, n_dilutions = 1,
                                  volume = 4, volume_unit = "ml", ignore_insufficient = TRUE)
  expect_equal(s4$steps[[1]]$transfer_L, 0.004)   # exactly what was prepared
  expect_error(calculate_dilution_series(r, "factor", factor = 1, n_dilutions = 3,
                                         volume = 1, volume_unit = "ml"), "greater than 1")
  expect_error(calculate_dilution_series(r, "factor", factor = 2, n_dilutions = 1.5,
                                         volume = 1, volume_unit = "ml"), "whole number")
})

test_that("stock info covers every recipe type", {
  m <- init_memory()
  m <- save_to_memory(m, calculate_single_dilution(1, "mg/ml", 10, UGML, 10, "ml",
                                                   use_approximation = FALSE))
  m <- save_to_memory(m, calculate_dry_substance("NaCl", 58.44, 1, "M", 100, "ml",
                                                 solvent = "water"))
  m <- save_to_memory(m, plan_multistep_dilution(1, "mg/ml", 1, "ng/ml", 10, "ml"))
  sd <- series_stock_info(m$single_dilution[[1]])
  expect_equal(sd$volume_L, 0.01)
  expect_equal(sd$base_df, 100)
  dry <- series_stock_info(m$dry_substance[[1]])
  expect_equal(dry$base_df, 1)
  expect_equal(dry$diluent, "water")
  ms <- series_stock_info(m$multistep_dilution[[1]])
  expect_equal(ms$volume_L, 0.01, tolerance = 1e-6)
  expect_equal(ms$base_df, 1e6)

  ch <- series_stock_choices(m)
  expect_equal(names(ch), c("Single Dilution", "Multi-Step Dilution",
                            "Dry Substance Preparation"))
  # an unnamed plan is not labelled with its whole header
  expect_match(names(ch[["Multi-Step Dilution"]]), "^1 ng/ml solution in PBS \u2014 10 ml")
})

test_that("series diluent counts in reagent consumption; series can be removed", {
  m <- dextran_memory()
  r <- m$mw_based_preparation[[1]]
  m <- attach_series(m, r$memory_id,
                     calculate_dilution_series(r, "factor", factor = 2, n_dilutions = 3,
                                               volume = 2, volume_unit = "ml"))
  cons <- reagent_consumption(m$mw_based_preparation)
  expect_equal(cons$amount[cons$component == "cRPMI"], 0.01)

  # dry substance: the same solvent stays one row
  d <- save_to_memory(init_memory(), calculate_dry_substance("NaCl", 58.44, 1, "M", 100, "ml",
                                                             solvent = "Water"))
  dr <- d$dry_substance[[1]]
  d <- attach_series(d, dr$memory_id,
                     calculate_dilution_series(dr, "factor", factor = 10, n_dilutions = 1,
                                               volume = 9, volume_unit = "ml", diluent = "water"))
  dc <- reagent_consumption(d$dry_substance)
  expect_equal(nrow(dc), 2)
  expect_equal(dc$amount[dc$component == "Water"], 0.109)

  m <- remove_series(m, r$memory_id)
  expect_null(m$mw_based_preparation[[1]]$series)
  expect_false(grepl("Dilution series", recipe_text(m$mw_based_preparation[[1]])))
})

test_that("Word export formats the series block", {
  m <- dextran_memory()
  r <- m$mw_based_preparation[[1]]
  m <- attach_series(m, r$memory_id,
                     calculate_dilution_series(r, "factor", factor = 2, n_dilutions = 3,
                                               volume = 2, volume_unit = "ml"))
  f <- withr::local_tempfile(fileext = ".docx")
  export_word_document(m, f, show_pipettes = FALSE)
  x <- withr::local_tempdir()
  utils::unzip(f, exdir = x)
  xml <- paste(readLines(file.path(x, "word", "document.xml"), warn = FALSE, encoding = "UTF-8"),
               collapse = "")
  paras <- regmatches(xml, gregexpr("<w:p>.*?</w:p>|<w:p .*?</w:p>", xml, perl = TRUE))[[1]]
  header <- paras[grepl("Dilution series:", paras, fixed = TRUE)]
  expect_length(header, 1)
  expect_match(header, "<w:tab/>", fixed = TRUE)
  expect_match(header, "<w:b w:val=\"true\"/>", fixed = TRUE)
  line <- paras[grepl("2) 25 nM: 2 ml + 2 ml cRPMI | DF: 8000x", paras, fixed = TRUE)]
  expect_length(line, 1)
  expect_match(line, "<w:tab/>", fixed = TRUE)
  expect_match(line, "Calibri Light", fixed = TRUE)
  expect_match(line, 'w:val="28"', fixed = TRUE)    # 14 pt
})

test_that("Dilution Series tab calculates and saves the series into the stock recipe", {
  a <- module_args()
  a$memory(dextran_memory())
  stock_mid <- isolate(a$memory())$mw_based_preparation[[1]]$memory_id
  testServer(dilution_series_server,
             args = list(memory = a$memory, pipettes_db = a$pipettes_db), {
    session$setInputs(stock_id = stock_mid, series_mode = "factor", factor = 2, n_dilutions = 3,
                      remain_vol = 2, remain_vol_unit = "ml", diluent = "cRPMI",
                      ignore_insufficient = FALSE, precision_mode = "manual",
                      stock_precision = 3, diluent_precision = 3)
    expect_match(output$instruction_text, "\t4) 6.25 nM: 2 ml + 2 ml cRPMI | DF: 32000x",
                 fixed = TRUE)
    session$setInputs(save_btn = 1)
    expect_length(a$memory()$mw_based_preparation[[1]]$series$steps, 3)

    # not enough stock: error, nothing to save
    session$setInputs(remain_vol = 3)
    expect_match(as.character(output$errors_ui$html), "Not enough stock solution")
    session$setInputs(ignore_insufficient = TRUE)
    expect_match(output$instruction_text, "\t2) 25 nM: 3 ml + 3 ml", fixed = TRUE)

    session$setInputs(series_mode = "targets", targets = "30, 10, 6, 3", target_unit = UNM,
                      min_vol = 1, min_vol_unit = "ml")
    expect_match(output$instruction_text, "\t5) 3 nM: 0.5 ml + 0.5 ml cRPMI", fixed = TRUE)
  })
})
