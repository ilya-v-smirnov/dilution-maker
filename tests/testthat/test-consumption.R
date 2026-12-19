# Reagent consumption of saved recipe groups

test_that("equivalent stock units merge without mixing concentration types or strengths", {
  stock <- function(value, unit) {
    calculate_single_dilution(value, unit, value / 10, unit, 10, "ml", solution_name = "X")
  }
  recipes <- list(stock(100, "mM"), stock(0.1, "M"), stock(100, UGML),
                  stock(0.1, "mg/ml"), stock(101, "mM"))
  cons <- reagent_consumption(recipes)
  expect_equal(cons$component, c("X (stock 100 mM)", paste0("X (stock 100 ", UGML, ")"),
                                 "X (stock 101 mM)", "PBS"))
  expect_equal(cons$n_recipes, c(2, 2, 1, 5))
  expect_equal(cons$amount, c(0.002, 0.002, 0.001, 0.045))
})

test_that("single dilutions: stocks by name + concentration, diluents summed", {
  m <- init_memory()
  m <- save_to_memory(m, calculate_single_dilution(1, "mg/ml", 10, UGML, 1, "ml",
                                                   diluent = "PBS", solution_name = "Ab",
                                                   use_approximation = FALSE))
  m <- save_to_memory(m, calculate_single_dilution(2, "mg/ml", 20, UGML, 2, "ml",
                                                   diluent = "RPMI", solution_name = "IgG",
                                                   use_approximation = FALSE))
  m <- save_to_memory(m, calculate_single_dilution(1, "mg/ml", 20, UGML, 1, "ml",
                                                   diluent = "pbs", solution_name = "Ab",
                                                   use_approximation = FALSE))
  cons <- reagent_consumption(m$single_dilution)
  expect_equal(cons$role, c("Stock", "Stock", "Diluent", "Diluent"))
  expect_equal(cons$component, c("Ab (stock 1 mg/ml)", "IgG (stock 2 mg/ml)", "PBS", "RPMI"))
  # Ab: 10 + 20 ul; IgG: 20 ul; PBS: 0.99 + 0.98 ml; RPMI: 1.98 ml
  expect_equal(cons$amount, c(30e-6, 20e-6, 1.97e-3, 1.98e-3), tolerance = 1e-12)
  expect_equal(cons$amount_fmt, c(paste0("30 ", UL), paste0("20 ", UL), "1.97 ml", "1.98 ml"))
  expect_equal(cons$n_recipes, c(2, 1, 2, 1))

  # order follows the recipe order of the group
  m2 <- m
  m2$single_dilution <- rev(m2$single_dilution)
  # (names match case-insensitively; the first spelling met is shown)
  expect_equal(reagent_consumption(m2$single_dilution)$component,
               c("Ab (stock 1 mg/ml)", "IgG (stock 2 mg/ml)", "pbs", "RPMI"))
  m2$single_dilution <- m$single_dilution[c(2, 1, 3)]
  expect_equal(reagent_consumption(m2$single_dilution)$component,
               c("IgG (stock 2 mg/ml)", "Ab (stock 1 mg/ml)", "RPMI", "PBS"))
})

test_that("stock labels lose tab separators; empty group gives zero rows", {
  r <- calculate_single_dilution(2, "mg/ml", 20, UGML, 1, "ml",
                                 solution_name = "IgG\t\t\t(01.01.2026 - lot 7)")
  expect_equal(recipe_components(r)$component[1], "IgG (01.01.2026 - lot 7) (stock 2 mg/ml)")
  r2 <- calculate_single_dilution(2, "mg/ml", 20, UGML, 1, "ml", solution_name = "")
  expect_equal(recipe_components(r2)$component[1], "unnamed solution (stock 2 mg/ml)")
  expect_equal(nrow(reagent_consumption(list())), 0)
})

test_that("multi-step: stock from step 1 only, diluent of all steps", {
  r <- plan_multistep_dilution(10, "mg/ml", 1, "ng/ml", 10, "ml", diluent = "PBS")
  comp <- recipe_components(r)
  expect_equal(comp$amount[1], r$steps[[1]]$stock_volume_L)
  expect_equal(comp$amount[2], sum(vapply(r$steps, `[[`, numeric(1), "diluent_volume_L")))
})

test_that("MW-based uses the original stock; dry substance sums masses and solvent", {
  r <- calculate_mw_based_preparation("818C5", 146711, "manual", 1.434, "mg/ml",
                                      100, "nM", 3, "ml", diluent = "cRPMI")
  expect_equal(recipe_components(r)$component, c("818C5 (stock 1.434 mg/ml)", "cRPMI"))

  m <- init_memory()
  for (v in c(100, 50)) {
    m <- save_to_memory(m, calculate_dry_substance("NaCl", 58.44, 1, "M", v, "ml",
                                                   solvent = "Water"))
  }
  cons <- reagent_consumption(m$dry_substance)
  expect_equal(cons$role, c("Substance", "Solvent"))
  expect_equal(cons$amount, c(58.44 * 0.15, 0.15), tolerance = 1e-9)
  expect_equal(cons$amount_fmt, c("8.77 g", "150 ml"))
})

test_that("Saved Recipes shows consumption only when the box is ticked", {
  m <- init_memory()
  m <- save_to_memory(m, calculate_single_dilution(1, "mg/ml", 10, UGML, 1, "ml",
                                                   solution_name = "Ab"))
  mem <- reactiveVal(m)
  testServer(saved_recipes_server, args = list(memory = mem, data_dir = local_data_dir()), {
    session$setInputs(show_pipettes = FALSE, keep_warnings = TRUE, show_consumption = FALSE)
    expect_false(grepl("Reagent consumption", output$single_dilution_recipes$html))
    session$setInputs(show_consumption = TRUE)
    html <- as.character(output$single_dilution_recipes$html)
    expect_match(html, "Reagent consumption")
    expect_match(html, "Ab (stock 1 mg/ml)", fixed = TRUE)
    # empty groups show no consumption block
    expect_false(grepl("Reagent consumption", output$dry_substance_recipes$html))
  })
})

test_that("Word and Excel export include consumption when requested", {
  m <- init_memory()
  m <- save_to_memory(m, calculate_single_dilution(1, "mg/ml", 10, UGML, 1, "ml",
                                                   solution_name = "Ab"))
  f <- withr::local_tempfile(fileext = ".docx")
  export_word_document(m, f, show_consumption = TRUE)
  s <- officer::docx_summary(officer::read_docx(f))
  expect_true("Reagent consumption" %in% s$text)
  expect_true("Ab (stock 1 mg/ml)" %in% s$text)

  f2 <- withr::local_tempfile(fileext = ".docx")
  export_word_document(m, f2)
  expect_false("Reagent consumption" %in% officer::docx_summary(officer::read_docx(f2))$text)

  f3 <- withr::local_tempfile(fileext = ".xlsx")
  export_scenario_excel(m, "single_dilution", f3, show_consumption = TRUE)
  expect_true("Reagent consumption" %in% readxl::excel_sheets(f3))
  x <- readxl::read_excel(f3, sheet = "Reagent consumption")
  expect_equal(x$Name, c("Ab (stock 1 mg/ml)", "PBS"))
  expect_false("Component" %in% names(x))
  expect_equal(x$Amount, c(10, 990))
})
