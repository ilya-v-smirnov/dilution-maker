# Preparing a recipe in the Buffers & Solutions tab: masses, volumes, choices.
# Reference amounts are calculated by hand (see the comments).

# Small databases with known molecular weights
test_dbs <- function() {
  common <- data.frame(substance = c("NaCl", "HEPES", "EDTA"), MW = c(58.44, 238.3, 292.24),
                       stringsAsFactors = FALSE)
  custom <- data.frame(substance = c("NaCl", "EDTA disodium dihydrate"), MW = c(58.44, 372.24),
                       supplier = c("Merck", "Sigma"), purity = c(99, NA), cat = c("S1", ""),
                       location = c("shelf 3", ""),
                       stringsAsFactors = FALSE)
  liquid <- empty_liquid_stocks_df()
  add <- function(...) liquid <<- add_liquid_stock(liquid, ...)$data
  add("NaCl", 5, "M", "water")
  add("Sodium azide", 10, "% w/v", "water")
  add("PMSF", 100, "mM", "isopropanol")
  add("PBS", 10, "x", "water", pH = 7.4)
  list(substances = rebuild_mw_all(list("Common substances" = common,
                                        "Custom substances" = custom,
                                        sheet_names = c("Common substances", "Custom substances"))),
       liquid_stocks = list(data = liquid, sheet_name = LIQUID_STOCKS_SHEET),
       recipes = get_builtin_buffer_recipes() |>
         (\(b) clean_buffer_recipes_db(b$groups, b$recipes, b$items))())
}

add_test_recipe <- function(dbs, name, items, ...) {
  res <- add_recipe(dbs$recipes, recipe_header(name, "Biacore buffers", ...))
  stopifnot(is.null(res$error))
  dbs$recipes <- set_recipe_items(res$db, name, items)
  dbs
}
comp <- function(...) recipe_item("component", ...)

amounts_of <- function(r) {
  x <- r$technical_metadata$composition
  setNames(x$Amount, x$Component)
}

test_that("HBS-EP+ gives the masses of the lab sheet", {
  r <- prepare_buffer(test_dbs(), "HBS-EP+", 1, "L", use_purity = FALSE,
                      sources = list("4" = "dry||Sodium azide"))      # not the 10% stock
  a <- amounts_of(r)
  # 0.01 * 238.3; 0.15 * 58.44; 0.003 * 372.24; 0.05% w/v; 0.05% v/v
  expect_equal(unname(a[1:5]), c("2.38 g", "8.77 g", "1.12 g", "500 mg", "0.5 ml"))
  expect_equal(r$technical_metadata$start_volume_L, 0.8)
  expect_match(r$instruction_text, "HBS-EP+, 1x, pH 7.4, 1 L", fixed = TRUE)
  expect_match(r$instruction_text, "Adjust pH to 7.4 with NaOH", fixed = TRUE)
  expect_match(tail(unlist(r$steps), 1), "Bring to 1 L")
})

test_that("the factor and the volume scale the components, except unscaled ones", {
  dbs <- test_dbs()
  r <- prepare_buffer(dbs, "HBS-EP+", 500, "ml", factor = 10, use_purity = FALSE,
                      sources = list("4" = "dry||Sodium azide"))
  expect_equal(unname(amounts_of(r)[1:5]), c("11.9 g", "43.8 g", "5.58 g", "2.5 g", "2.5 ml"))
  expect_true(any(grepl("10x concentrate", r$warnings)))

  dbs <- add_test_recipe(dbs, "T", rbind(comp("NaCl", conc = 100, units = "mM"),
    comp("HEPES", conc = 10, units = "mM", scales = FALSE)), factors = "1-10")
  a <- amounts_of(prepare_buffer(dbs, "T", 1, "L", factor = 2.5, use_purity = FALSE))
  expect_equal(unname(a[1:2]), c("14.6 g", "2.38 g"))      # 0.25 M NaCl; 10 mM HEPES
})

test_that("factor and pH stay within the limits of the recipe", {
  dbs <- test_dbs()
  expect_equal(prepare_buffer(dbs, "HBS-Ca", 1, "L", factor = 10)$errors, "Factor must be 1x.")
  expect_match(prepare_buffer(dbs, "HBS-EP+", 1, "L", factor = 5)$errors, "1x or 10x")
  expect_match(prepare_buffer(dbs, "HBS-EP+", NA, "L")$errors, "positive")
  expect_match(prepare_buffer(dbs, "Nope", 1, "L")$errors, "not found")

  dbs <- add_test_recipe(dbs, "T", rbind(comp("NaCl", conc = 1, units = "mM"),
    recipe_item("ph", ph_targets = "7.2-7.6"), recipe_item("ph", ph_targets = "8.0; 8.5")),
    factors = "1-10")
  r <- prepare_buffer(dbs, "T", 1, "L", factor = 7.3, ph = list("2" = 7.5, "3" = 8.5))
  expect_equal(r$input_parameters$ph, c("7.5", "8.5"))
  expect_equal(prepare_buffer(dbs, "T", 1, "L")$input_parameters$ph, c("7.4", "8"))
  expect_match(prepare_buffer(dbs, "T", 1, "L", ph = list("2" = 7.7))$errors, "from 7.2 to 7.6")
  expect_match(prepare_buffer(dbs, "T", 1, "L", ph = list("3" = 8.2))$errors, "8 or 8.5")
  expect_match(prepare_buffer(dbs, "T", 1, "L", factor = 10.5)$errors, "from 1x to 10x")
})

test_that("each component can come from any suitable powder or stock", {
  dbs <- test_dbs()
  it <- comp("NaCl", conc = 150, units = "mM")
  src <- component_sources(it, dbs)
  expect_equal(vapply(src, function(s) s$type, ""), c("dry", "dry", "stock"))
  expect_equal(src[[1]]$purity, 99)                            # the lab's own powder first
  expect_length(component_sources(comp("NaCl", conc = 150, units = "mM", form = "dry"), dbs), 2)
  expect_length(component_sources(comp("NaCl", conc = 150, units = "mM", form = "liquid"), dbs), 1)

  dbs <- add_test_recipe(dbs, "T", it)
  mass <- function(...) {
    prepare_buffer(dbs, "T", 1, "L", ...)$technical_metadata$consumption$amount[1]
  }
  expect_equal(mass(), 8.766 / 0.99)                           # corrected for 99%
  expect_equal(mass(use_purity = FALSE), 8.766)
  expect_equal(mass(mode = "general"), 8.766)
  expect_equal(mass(sources = list("1" = src[[2]]$key)), 8.766)
  expect_equal(mass(sources = list("1" = src[[3]]$key)), 0.15 / 5)   # 30 ml of 5 M

  text <- prepare_buffer(dbs, "T", 1, "L")$instruction_text
  expect_match(text, "8.85 g NaCl Merck 99% (150 mM) [purity-corrected; 8.77 g at 100%]",
               fixed = TRUE)
})

test_that("stocks in mass units serve molar components and the other way round", {
  dbs <- test_dbs()
  key <- function(it) Filter(function(s) s$type == "stock", component_sources(it, dbs))[[1]]$key
  vol <- function(it, ...) {
    d <- add_test_recipe(dbs, "T", it)
    prepare_buffer(d, "T", 1, "L", sources = list("1" = key(it)), ...)
  }
  # 0.05% w/v from 10% w/v: 5 ml
  r <- vol(comp("Sodium azide", conc = 0.05, units = "% w/v"))
  expect_equal(r$technical_metadata$consumption$amount[1], 0.005)
  # 5.844 mg/ml NaCl = 0.1 M from 5 M: 20 ml
  r <- vol(comp("NaCl", conc = 5.844, units = "mg/ml"))
  expect_equal(r$technical_metadata$consumption$amount[1], 0.02)
  # 1 mM azide (65.01 g/mol) from 100 g/L needs the MW: 0.6501 ml
  it <- comp("Sodium azide", conc = 1, units = "mM")
  expect_equal(vol(it)$needs_mw, "Sodium azide")
  r <- vol(it, manual_mw = c("sodium azide" = 65.01))
  expect_equal(r$technical_metadata$consumption$amount[1], 0.0006501)
})

test_that("the HBS buffers offer sodium azide as powder or 10% solution", {
  dbs <- test_dbs()
  dbs$liquid_stocks$data <- empty_liquid_stocks_df()         # no azide stock in the lab
  for (r in c("HBS-EP+", "HBS-Ca")) {
    azide <- get_recipe_items(dbs$recipes, r)[4, ]
    src <- component_sources(azide, dbs)
    expect_equal(vapply(src, function(s) s$key, ""),
                 c("dry||Sodium azide", "solution|Sodium azide|10% w/v"))
    amount <- function(key, ...) {
      res <- prepare_buffer(dbs, r, 1, "L", sources = list("4" = key),
                            manual_mw = c(CaCl2 = 110.98), ...)
      amounts_of(res)[["Sodium azide"]]
    }
    expect_equal(amount(src[[1]]$key), "500 mg")               # 0.05 g per 100 ml
    expect_equal(amount(src[[2]]$key), "5 ml")                 # 200-fold dilution
    expect_equal(amount("general", mode = "general"), "500 mg")
    expect_equal(amount(src[[2]]$key, mode = "general"), "5 ml")
  }
  # a 10% stock in Liquid stocks takes the place of the general one
  src <- component_sources(get_recipe_items(dbs$recipes, "HBS-Ca")[4, ], test_dbs())
  expect_equal(vapply(src, function(s) s$type, ""), c("stock", "dry"))
  expect_match(src[[1]]$label, "10% w/v, water")
})

test_that("the Biacore coupling buffers give the masses of the lab sheet", {
  prep <- function(r, ...) {
    prepare_buffer(test_dbs(), r, 100, "ml", use_purity = FALSE,
                   manual_mw = c("Sodium acetate" = 82.03, MES = 195.2), ...)
  }
  # 100 x 10 mM = 1 M; 0.1 L * 82.03 and 0.1 L * 195.2
  acetate <- prep("Sodium acetate buffer")
  mes <- prep("MES coupling buffer")
  expect_equal(acetate$input_parameters$factor, 100)
  expect_equal(acetate$technical_metadata$consumption$amount[1], 8.203)
  expect_equal(mes$technical_metadata$consumption$amount[1], 19.52)
  expect_equal(unname(amounts_of(prep("MES coupling buffer", factor = 1))[1]), "195 mg")
  expect_equal(prep("Sodium acetate buffer", ph = list("2" = 5.5))$input_parameters$ph, "5.5")
  expect_match(prep("Sodium acetate buffer", ph = list("2" = 6))$errors, "4 or 4.5 or 5 or 5.5")
  expect_match(prep("MES coupling buffer", ph = list("2" = 4.5))$errors, "5 or 5.5 or 6")
})

test_that("the Western Blotting stocks give the masses of the lab protocols", {
  prep <- function(r, volume) {
    prepare_buffer(test_dbs(), r, volume, "ml", use_purity = FALSE,
                   manual_mw = c("Sodium orthovanadate" = 183.91,
                                 "Sodium pyrophosphate decahydrate" = 446.06))
  }
  r <- prep("200 mM Sodium orthovanadate stock", 100)
  expect_equal(r$technical_metadata$consumption$amount[1], 3.678, tolerance = 1e-4)
  expect_equal(r$input_parameters$ph, "10")
  expect_equal(unlist(r$steps)[1],
               "Add 80 ml ultrapure water to a heat-resistant glass beaker or flask")
  expect_equal(tail(unlist(r$steps), 1), "Bring to 100 ml with ultrapure water")
  expect_length(r$warnings, 0)

  r <- prep("100 mM Sodium pyrophosphate stock", 50)
  expect_equal(r$technical_metadata$consumption$amount[1], 2.230, tolerance = 1e-3)
  expect_equal(r$technical_metadata$start_volume_L, 0.0375)          # 35-40 ml
  expect_match(r$instruction_text, "Storage: aliquots at -20", fixed = TRUE)
})

test_that("the Cell culture recipes give the amounts of the lab protocols", {
  dbs <- test_dbs()
  dbs$liquid_stocks$data <- add_liquid_stock(dbs$liquid_stocks$data, "NaOH", 5, "M", "water")$data
  steps_of <- function(r) unlist(r$steps)

  # Glycine: 0.1 * 75.07; NaCl: 0.15 * 58.44; pH 2 unless chosen otherwise
  gly <- function(...) prepare_buffer(dbs, "Glycine wash buffer", 1, "L", use_purity = FALSE,
                                      manual_mw = c(Glycine = 75.07), ...)
  r <- gly()
  expect_equal(unname(amounts_of(r)[1:2]), c("7.51 g", "8.77 g"))
  expect_equal(r$input_parameters$ph, "2")
  expect_equal(steps_of(r)[c(1, 3:5)], c(
    "Start with about 800 ml Milli-Q water",
    "Adjust pH to 2 with HCl, adding the last 10% dropwise",
    "Bring to 1 L with Milli-Q water (then re-check the pH)", "Filter (0.22 \u00b5m)"))
  expect_equal(gly(ph = list("3" = 3.5))$input_parameters$ph, "3.5")
  expect_match(gly(ph = list("3" = 3.6))$errors, "from 1.5 to 3.5")

  r <- prepare_buffer(dbs, "FACS buffer", 250, "ml")
  expect_equal(unname(amounts_of(r)[1:3]), c("1.25 g", "1 ml", "1.25 ml"))
  expect_equal(steps_of(r)[1], "Start with about 225 ml DPBS without Ca2+/Mg2+")

  # PFA: g; ml of water at the start and of 10x PBS; ul of 1 M NaOH and HCl
  table <- list("40" = c(1.36, 30, 4, 30), "50" = c(1.7, 37.5, 5, 37.5),
                "80" = c(2.72, 60, 8, 60), "100" = c(3.4, 75, 10, 75))
  for (v in names(table)) {
    r <- prepare_buffer(dbs, "3.4% PFA", as.numeric(v), "ml")
    a <- r$technical_metadata$consumption$amount
    expect_equal(c(a[1], r$technical_metadata$start_volume_L * 1e3, a[3] * 1e3, a[2] * 1e6),
                 table[[v]])
    expect_equal(a[4], a[2])                 # 1 M NaOH, although the lab also has 5 M
    expect_length(r$warnings, 0)
  }
  s <- steps_of(r)
  expect_match(s[1], "^Weigh:\n   - 3.4 g Paraformaldehyde")
  expect_equal(s[2], "Add 75 ml Milli-Q water and a magnetic stir bar")
  expect_equal(tail(s, 1), "Bring to 100 ml with Milli-Q water")
  expect_false(any(grepl("Start with", s)))
})

test_that("an alternative hydrate or salt replaces the substance mole for mole", {
  dbs <- test_dbs()
  r <- prepare_buffer(dbs, "HBS-EP+", 1, "L", sources = list("3" = "dry|Common substances|EDTA"))
  expect_equal(unname(amounts_of(r)["EDTA disodium dihydrate"]), "877 mg")     # 0.003 * 292.24
  # the same for a mass concentration: 3.7224 g/L of the dihydrate = 2.9224 g/L EDTA
  dbs <- add_test_recipe(dbs, "T", comp("EDTA disodium dihydrate", alternatives = "EDTA; Other",
                                        conc = 3.7224, units = "mg/ml"))
  r <- prepare_buffer(dbs, "T", 1, "L", sources = list("1" = "dry|Common substances|EDTA"))
  expect_equal(r$technical_metadata$consumption$amount[1], 2.9224)
  # unknown MW: same mass, with a warning
  r <- prepare_buffer(dbs, "T", 1, "L", sources = list("1" = "dry||Other"))
  expect_equal(r$technical_metadata$consumption$amount[1], 3.7224)
  expect_true(any(grepl("mole for mole", r$warnings)))
})

test_that("a missing MW is asked for and can be entered by hand", {
  dbs <- test_dbs()
  dbs <- add_test_recipe(dbs, "T", comp("Mystery", conc = 10, units = "mM"))
  r <- prepare_buffer(dbs, "T", 100, "ml")
  expect_equal(r$needs_mw, "Mystery")
  expect_length(r$errors, 0)
  r <- prepare_buffer(dbs, "T", 100, "ml", manual_mw = c(Mystery = 200))
  expect_equal(r$technical_metadata$consumption$amount[1], 0.2)
  expect_equal(prepare_buffer(dbs, "T", 100, "ml", manual_mw = c(Mystery = 0))$needs_mw, "Mystery")
})

test_that("impossible and doubtful recipes are reported", {
  dbs <- test_dbs()
  liq <- function(conc) comp("NaCl", conc = conc, units = "M", form = "liquid")
  dbs <- add_test_recipe(dbs, "Strong", liq(6))
  expect_match(prepare_buffer(dbs, "Strong", 1, "L")$errors, "more than the final volume")
  dbs <- add_test_recipe(dbs, "None", comp("Trypsin", conc = 5, units = "U/ml"))
  expect_match(prepare_buffer(dbs, "None", 1, "L")$errors, "no suitable stock")
  dbs <- add_test_recipe(dbs, "FBS mix", comp("FBS", conc = 20, units = "% v/v"), factors = "1; 10")
  expect_match(prepare_buffer(dbs, "FBS mix", 1, "L", factor = 10)$errors, "more than 100%")

  dbs <- add_test_recipe(dbs, "PMSF", comp("PMSF", conc = 1, units = "mM", form = "liquid"))
  expect_true(any(grepl("about 1% v/v isopropanol",
                        prepare_buffer(dbs, "PMSF", 1, "L")$warnings)))
  dbs <- add_test_recipe(dbs, "Tiny", comp("NaCl", conc = 1, units = "\u00b5M", form = "dry"))
  expect_true(any(grepl("too little to weigh", prepare_buffer(dbs, "Tiny", 10, "ml")$warnings)))
})

test_that("the solvent at the start leaves room for liquid components", {
  dbs <- test_dbs()
  dbs <- add_test_recipe(dbs, "T", rbind(comp("FBS", conc = 50, units = "% v/v"),
                                         recipe_item("qs")), start_pct = 80)
  r <- prepare_buffer(dbs, "T", 1, "L")
  expect_equal(r$technical_metadata$start_volume_L, 0.4)      # 80% of the free 0.5 L
  expect_equal(r$technical_metadata$solvent_L, 0.5)
})

test_that("a recipe can be a component of another recipe", {
  dbs <- test_dbs()
  dbs <- add_test_recipe(dbs, "TBS", comp("NaCl", conc = 150, units = "mM"), factors = "1; 10")
  dbs <- add_test_recipe(dbs, "TBST", rbind(comp("TBS", conc = 1, units = "x"),
                                            comp("Tween-20", conc = 0.1, units = "% v/v")))
  # 100 ml of 10x TBS for 1 L: 1.5 M * 0.1 L * 58.44 = 8.766 g NaCl
  r <- prepare_buffer(dbs, "TBST", 1, "L", use_purity = FALSE, sources = list("1" = "recipe|TBS|10"))
  expect_match(r$instruction_text, "First prepare TBS, 10x, 100 ml", fixed = TRUE)
  expect_match(r$instruction_text, "100 ml TBS (10x) (1x)", fixed = TRUE)
  cons <- r$technical_metadata$consumption
  expect_equal(cons$amount[grepl("NaCl", cons$component)], 8.766)
  expect_false(any(grepl("TBS", cons$component)))             # broken down to reagents

  # self-nesting is an error, not an endless loop
  dbs$recipes <- set_recipe_items(dbs$recipes, "TBS", comp("TBST", conc = 1, units = "x"))
  expect_true(any(grepl("uses itself", prepare_buffer(dbs, "TBST", 1, "L")$errors)))
})

test_that("the solvent can be diluted from a stock or prepared from its recipe", {
  dbs <- test_dbs()
  dbs <- add_test_recipe(dbs, "PBS", comp("NaCl", conc = 137, units = "mM", form = "dry"))
  dbs <- add_test_recipe(dbs, "FACS", comp("FBS", conc = 2, units = "% v/v"), solvent = "PBS")
  src <- solvent_sources(get_recipe_header(dbs$recipes, "FACS"), dbs)
  expect_equal(vapply(src, function(s) s$type, ""), c("ready", "stock", "prepare"))
  expect_length(solvent_sources(get_recipe_header(dbs$recipes, "FACS"), dbs, "general"), 1)

  # 1 L with 20 ml FBS: 980 ml PBS = 98 ml 10x stock + 882 ml water
  r <- prepare_buffer(dbs, "FACS", 1, "L", solvent_source = src[[2]]$key)
  expect_equal(r$technical_metadata$consumption$amount, c(0.02, 0.098, 0.882))
  r <- prepare_buffer(dbs, "FACS", 1, "L", solvent_source = "prepare", use_purity = FALSE)
  expect_match(r$instruction_text, "First prepare PBS, 1x, 980 ml", fixed = TRUE)
  expect_equal(r$technical_metadata$consumption$amount[2], 0.98 * 0.137 * 58.44)
})

test_that("the recipe ends with a checklist of the reagents to collect", {
  dbs <- test_dbs()
  lines_of <- function(...) {
    strsplit(prepare_buffer(...)$instruction_text, "\n")[[1]]
  }
  x <- lines_of(dbs, "HBS-EP+", 1, "L", sources = list("4" = "dry||Sodium azide"))
  i <- which(x == "Reagents to collect:")
  expect_equal(x[(i + 1):length(x)], paste("\u2610", c(
    "HEPES | MW 238.3 | not in Custom substances",
    "NaCl | Merck | purity 99% | cat# S1 | MW 58.44 | location: shelf 3",
    "EDTA disodium dihydrate | Sigma | MW 372.24",
    "Sodium azide | not in Custom substances",
    "Tween-20 | not in Custom substances")))
  # only with the user's own reagents
  expect_false(any(grepl("collect|\u2610", lines_of(dbs, "HBS-EP+", 1, "L", mode = "general"))))

  # undiluted liquids recorded in Custom substances
  cs <- dbs$substances[["Custom substances"]]
  dbs$substances[["Custom substances"]] <- rbind(cs, data.frame(substance = "Tween-20", MW = 1228,
    supplier = "Sigma", purity = NA, cat = "P1379", location = "shelf 5"))
  x <- lines_of(dbs, "HBS-EP+", 1, "L")
  expect_equal(tail(x, 1), "\u2610 Tween-20 | Sigma | cat# P1379 | MW 1228 | location: shelf 5")
  expect_true(any(grepl("0.5 ml Tween-20 Sigma (0.05% v/v)", x, fixed = TRUE)))

  # nested recipes: one list at the end, without repeats
  dbs <- add_test_recipe(dbs, "TBS", comp("NaCl", conc = 150, units = "mM", form = "dry"))
  dbs <- add_test_recipe(dbs, "Mix", rbind(comp("NaCl", conc = 10, units = "mM", form = "dry"),
                                           comp("FBS", conc = 2, units = "% v/v")), solvent = "TBS")
  x <- lines_of(dbs, "Mix", 1, "L", solvent_source = "prepare")
  expect_equal(sum(x == "Reagents to collect:"), 1)
  expect_equal(sum(grepl("^\u2610 NaCl", x)), 1)
  expect_equal(tail(lines_of(dbs, "Mix", 1, "L"), 1), "\u2610 TBS")     # ready solvent
})

test_that("files with the former maximum factor are read as a list of factors", {
  d <- local_data_dir()
  path <- db_file_path(d, "buffer_recipes")
  dir.create(dirname(path), recursive = TRUE)
  openxlsx::write.xlsx(list(
    Groups = data.frame(group = "G"),
    Recipes = data.frame(recipe = c("A", "B", "C"), group = "G", volume = 1, volume_units = "L",
                         factor = c(1, 1, 5), max_factor = c(10, 1, NA)),
    Items = empty_recipe_items_df()), path)
  db <- load_buffer_recipes_db(d)
  mine <- db$recipes[db$recipes$group == "G", ]
  expect_equal(mine$factors, c("1; 10", "1", ""))
  expect_equal(mine$start_pct, rep(80, 3))
  expect_equal(recipe_factors(get_recipe_header(db, "C"))$values, 5)
})

test_that("buffers are saved, counted and exported with the other results", {
  dbs <- test_dbs()
  m <- save_to_memory(init_memory(), prepare_buffer(dbs, "HBS-EP+", 1, "L", use_purity = FALSE))
  m <- save_to_memory(m, prepare_buffer(dbs, "HBS-EP+", 1, "L", use_purity = FALSE))
  expect_length(m$buffer, 2)
  cons <- reagent_consumption(m$buffer)
  expect_equal(cons$amount[grepl("^HEPES", cons$component)], 4.766)

  f <- withr::local_tempfile(fileext = ".xlsx")
  export_scenario_excel(m, "buffer", f)
  expect_true("Composition" %in% readxl::excel_sheets(f))
  x <- readxl::read_excel(f)
  expect_equal(x$pH, c("7.4", "7.4"))
  expect_equal(nrow(readxl::read_excel(f, sheet = "Composition")), 12)

  f <- withr::local_tempfile(fileext = ".docx")
  export_word_document(m, f)
  text <- officer::docx_summary(officer::read_docx(f))$text
  expect_true("Buffers & Solutions" %in% text)
  expect_true(any(grepl("2.38 g HEPES", text, fixed = TRUE)))
  expect_true(any(grepl("^\u2610 NaCl \\| Merck", text)))
  expect_equal(text[which(text == CHECKLIST_HEADER)[1] - 1], "")
})

test_that("the Buffers & Solutions tab calculates and saves", {
  a <- module_args()
  suppressMessages(init_data_files(a$data_dir))
  substances <- test_dbs()$substances
  sdb <- reactiveVal(substances)
  testServer(buffers_server,
             args = list(memory = a$memory, recipes_db = a$buffer_recipes_db, substances_db = sdb,
                         liquid_stocks_db = a$liquid_stocks_db), {
    session$setInputs(group = "Biacore buffers", recipe = "HBS-EP+", volume = 1,
                      volume_units = "L", mode = "reagents", use_purity = TRUE)
    expect_null(result()$errors)
    expect_match(output$instruction_text, "HBS-EP+, 1x", fixed = TRUE)
    do.call(session$setInputs, setNames(list("10"), recipe_id("factor")))
    expect_match(output$instruction_text, "HBS-EP+, 10x", fixed = TRUE)
    do.call(session$setInputs, setNames(list("dry|Common substances|EDTA"), recipe_id("src", 3)))
    expect_match(output$instruction_text, "8.77 g EDTA (30 mM)", fixed = TRUE)

    session$setInputs(save_btn = 1)
    expect_length(memory()$buffer, 1)

    # without a MW nothing is saved until it is entered
    sdb(local({ s <- substances
                s[["Custom substances"]] <- s[["Custom substances"]][1, ]
                rebuild_mw_all(s) }))
    do.call(session$setInputs, setNames(list("dry||EDTA disodium dihydrate"), recipe_id("src", 3)))
    expect_equal(result()$needs_mw, "EDTA disodium dihydrate")
    session$setInputs(save_btn = 2)
    expect_length(memory()$buffer, 1)
    do.call(session$setInputs, setNames(list(372.24), mw_id("EDTA disodium dihydrate")))
    expect_match(output$instruction_text, "11.2 g EDTA disodium dihydrate", fixed = TRUE)
  })
})
