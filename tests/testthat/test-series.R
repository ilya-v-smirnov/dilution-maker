# Series of solutions: lists of target concentrations and final volumes

test_that("parse_value_list accepts lists, numbers and reports bad input", {
  expect_equal(parse_value_list("100, 30, 10, 6, 3", "T")$values, c(100, 30, 10, 6, 3))
  expect_equal(parse_value_list("1;2 3,,4", "T")$values, c(1, 2, 3, 4))
  expect_equal(parse_value_list(" 0.5 ", "T")$values, 0.5)
  expect_equal(parse_value_list(10, "T")$values, 10)           # numeric input
  expect_equal(parse_value_list("10, 10, 5", "T")$values, c(10, 5))   # duplicates dropped
  expect_equal(parse_value_list("1e-3", "T")$values, 0.001)

  expect_match(parse_value_list("", "Target")$error, "Target is required")
  expect_match(parse_value_list(NA_real_, "Target")$error, "is required")
  expect_match(parse_value_list("10, abc", "Target")$error, "'abc' is not a number")
  expect_match(parse_value_list("10, 0", "Target")$error, "greater than zero")
  expect_match(parse_value_list("-5", "Target")$error, "greater than zero")
  expect_match(parse_value_list("Inf", "Target")$error, "finite")
})

test_that("series_grid builds target x volume combinations, target outer", {
  s <- series_grid("100, 30", "nM", "1, 3", "ml")
  expect_true(s$ok)
  expect_equal(s$grid$target, c(100, 100, 30, 30))
  expect_equal(s$grid$volume, c(1, 3, 1, 3))
  expect_equal(s$grid$label[1], "100 nM, 1 ml")

  bad <- series_grid("x", "nM", "0", "ml")
  expect_false(bad$ok)
  expect_length(bad$errors, 2)

  big <- series_grid(paste(1:20, collapse = ","), "nM", paste(1:6, collapse = ","), "ml")
  expect_false(big$ok)
  expect_match(big$errors, "Too many combinations")
})

test_that("group_series_messages merges shared messages and labels the rest", {
  m <- group_series_messages(list(c("a", "b"), "a", character(0)), c("L1", "L2", "L3"))
  expect_equal(m, c("[L1; L2] a", "[L1] b"))
  expect_equal(group_series_messages(list("a", "a"), c("L1", "L2")), "a")
  expect_equal(group_series_messages(list("a"), "L1"), "a")
  expect_equal(group_series_messages(list(character(0)), "L1"), character(0))
})

test_that("MW-Based tab: series of target concentrations (818C5 example)", {
  a <- module_args()
  testServer(mw_based_server,
             args = list(memory = a$memory, mw_db = a$proteins_db, stocks_db = a$stocks_db,
                         pipettes_db = a$pipettes_db), {
    session$setInputs(mw_source = "manual", substance_manual = "818C5", mw_manual = 146711,
                      use_stock = FALSE, stock_val = 1.434, stock_unit = "mg/ml",
                      target_val = "100, 30, 10, 6, 3", target_unit = "nM",
                      final_vol = "3", final_vol_unit = "ml", diluent = "cRPMI",
                      precision_mode = "manual", stock_precision = 3, diluent_precision = 4)
    txt <- output$instruction_text
    blocks <- strsplit(txt, "\n\n", fixed = TRUE)[[1]]
    expect_length(blocks, 5)
    expect_match(blocks[1], paste0(
      "Stock: 1.434 mg/ml = 9770 nM (MW: 146711 Da) \u2192 100 nM in cRPMI\n",
      "30.7 ", UL, " stock + 2.969 ml cRPMI | DF: 97.7x"), fixed = TRUE)
    expect_match(blocks[2], paste0("9.21 ", UL, " stock + 3 ml cRPMI | DF: 326x"), fixed = TRUE)
    expect_match(blocks[3], paste0("3.07 ", UL, " stock + 3 ml cRPMI | DF: 977x"), fixed = TRUE)
    expect_match(blocks[5], "| DF: 3260x", fixed = TRUE)

    # series overview in Details
    expect_match(output$details_table, "3260x", fixed = TRUE)

    session$setInputs(save_btn = 1)
    saved <- a$memory()$mw_based_preparation
    expect_length(saved, 5)
    expect_equal(vapply(saved, function(r) r$input_parameters$target_concentration, numeric(1)),
                 c(100, 30, 10, 6, 3))
  })
})

test_that("Single Dilution tab: target x volume series and per-combination errors", {
  a <- module_args()
  testServer(single_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db, pipettes_db = a$pipettes_db), {
    session$setInputs(stock_val = 1, stock_unit = "mg/ml", target_val = "10, 20", target_unit = UGML,
                      final_vol = "1, 2", final_vol_unit = "ml", diluent = "PBS", solution_name = "Ab",
                      use_approx = TRUE, use_stock = FALSE,
                      precision_mode = "manual", stock_precision = 3, diluent_precision = 3)
    blocks <- strsplit(output$instruction_text, "\n\n", fixed = TRUE)[[1]]
    expect_equal(blocks, c(
      paste0("10 ", UGML, " Ab in PBS\n10 ", UL, " stock + 0.99 ml PBS | DF: 100x"),
      paste0("10 ", UGML, " Ab in PBS\n20 ", UL, " stock + 1.98 ml PBS | DF: 100x"),
      paste0("20 ", UGML, " Ab in PBS\n20 ", UL, " stock + 0.98 ml PBS | DF: 50x"),
      paste0("20 ", UGML, " Ab in PBS\n40 ", UL, " stock + 1.96 ml PBS | DF: 50x")))
    session$setInputs(save_btn = 1)
    expect_length(a$memory()$single_dilution, 4)

    # one impossible combination: nothing is calculated, the culprit is named
    session$setInputs(target_val = "10, 2000")
    expect_error(output$instruction_text)
    err <- as.character(output$errors_ui$html)
    expect_match(err, "2000 ", fixed = TRUE)
    expect_match(err, "dilution is impossible")

    session$setInputs(target_val = "10, x")
    expect_match(as.character(output$errors_ui$html), "is not a number")
  })
})

test_that("Multi-Step and Dry Substance tabs calculate series", {
  a <- module_args()
  testServer(multistep_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db, pipettes_db = a$pipettes_db), {
    session$setInputs(stock_val = 10, stock_unit = "mg/ml", target_val = "1, 10", target_unit = "ng/ml",
                      final_vol = "10", final_vol_unit = "ml", diluent = "PBS", solution_name = "",
                      use_stock = FALSE, max_df = 500, min_pipette = 0.5, intermediate_vol = 500,
                      precision_mode = "manual", stock_precision = 3, diluent_precision = 3)
    txt <- output$instruction_text
    expect_match(txt, "Total DF: 10000000x in 3 step(s)", fixed = TRUE)
    expect_match(txt, "Total DF: 1000000x in 3 step(s)", fixed = TRUE)
    session$setInputs(save_btn = 1)
    expect_length(a$memory()$multistep_dilution, 2)
  })

  testServer(dry_substance_server,
             args = list(memory = a$memory, mw_db = a$substances_db), {
    session$setInputs(mw_source = "manual", substance_manual = "NaCl", mw_manual = 58.44,
                      purity_manual = NA, target_val = "1, 0.5", target_unit = "M",
                      final_vol = "100, 50", final_vol_unit = "ml", solvent = "Water")
    blocks <- strsplit(as.character(output$instruction_text$html), "\n\n", fixed = TRUE)[[1]]
    expect_length(blocks, 4)
    expect_match(blocks[1], "5.84 g + 100 ml Water", fixed = TRUE)
    expect_match(blocks[4], "1.46 g + 50 ml Water", fixed = TRUE)
    session$setInputs(save_btn = 1)
    expect_length(a$memory()$dry_substance, 4)
  })
})

test_that("series overview ends with a Total row of volumes / masses", {
  res <- lapply(c(10, 20), function(t)
    calculate_single_dilution(1, "mg/ml", t, UGML, 1, "ml", use_approximation = FALSE))
  tbl <- series_details_table(res)
  expect_equal(nrow(tbl), 3)
  expect_equal(unname(unlist(tbl[3, ])),
               c("Total", "2 ml", "", paste0("30 ", UL), "1.97 ml"))
  # a single recipe gets no Total row
  expect_equal(nrow(series_details_table(res[1])), 1)

  ms <- lapply(c(1, 10), function(t)
    plan_multistep_dilution(10, "mg/ml", t, "ng/ml", 10, "ml"))
  mt <- series_details_table(ms)
  expect_equal(mt$Target[3], "Total")
  expect_equal(mt$Steps[3], "")
  expect_equal(mt$`Total DF`[3], "")

  dry <- lapply(c(100, 50), function(v) calculate_dry_substance("NaCl", 58.44, 1, "M", v, "ml"))
  dt <- series_details_table(dry)
  expect_equal(unname(unlist(dt[3, ])), c("Total", "150 ml", "8.77 g"))
})
