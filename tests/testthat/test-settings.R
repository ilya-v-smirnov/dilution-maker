# Settings tab: tab defaults and the volume precision dialog switch of each
# tab, kept in data/private/settings.json

test_that("tab defaults fall back to factory values and drop invalid entries", {
  expect_equal(tab_defaults(list(), "single")$stock_unit, "mg/ml")
  s <- list(tab_defaults = list(single = list(
    stock_val = 5, stock_unit = "no such unit", diluent = "Medium",
    use_approx = "yes", stock_precision = 0)))
  d <- tab_defaults(s, "single")
  expect_equal(d$stock_val, 5)
  expect_equal(d$stock_unit, "mg/ml")        # invalid unit -> factory
  expect_equal(d$diluent, "Medium")
  expect_true(d$use_approx)                  # not logical -> factory
  expect_equal(d$stock_precision, 3)         # below min -> factory
  expect_null(tab_defaults(list(), "dry")$precision_mode)  # no precision panel
  expect_true(ask_precision_setting(list(), "single"))
  s2 <- list(tab_defaults = list(mw = list(ask_precision = FALSE)))
  expect_false(ask_precision_setting(s2, "mw"))
  expect_true(ask_precision_setting(s2, "single"))   # each tab has its own switch
})

test_that("saved defaults survive a restart and keep the export folder", {
  d <- local_data_dir()
  set_export_dir("/some/folder", d)
  defs <- list(multi = list(diluent = "Medium", max_df = 100, target_unit = UGML),
               series = list(series_mode = "targets", ask_precision = FALSE))
  save_user_defaults(defs, data_dir = d)

  s <- load_app_settings(d)
  expect_equal(s$export_dir, "/some/folder")
  expect_false(ask_precision_setting(s, "series"))
  expect_true(ask_precision_setting(s, "multi"))
  m <- tab_defaults(s, "multi")
  expect_equal(m$diluent, "Medium")
  expect_equal(m$max_df, 100)
  expect_equal(m$target_unit, UGML)
  expect_equal(m$stock_unit, "mg/ml")
  expect_equal(tab_defaults(s, "series")$series_mode, "targets")
})

test_that("tab UIs start with the saved defaults", {
  d <- tab_defaults(list(tab_defaults = list(single = list(
    diluent = "Medium", final_vol_unit = UL, precision_mode = "manual",
    stock_precision = 4))), "single")
  doc <- xml2::read_html(as.character(single_dilution_ui("t", d, ask_precision = FALSE)))
  val <- function(id) xml2::xml_attr(xml2::xml_find_first(doc, paste0("//*[@id='t-", id, "']")), "value")
  expect_equal(val("diluent"), "Medium")
  expect_equal(val("stock_precision"), "4")
  sel <- xml2::xml_find_first(doc, "//*[@id='t-final_vol_unit']/option[@selected]")
  expect_equal(xml2::xml_text(sel), UL)
  checked <- xml2::xml_find_first(doc, "//input[@name='t-precision_mode'][@checked]")
  expect_equal(xml2::xml_attr(checked, "value"), "manual")
  panel <- xml2::xml_find_first(doc, "//*[@id='t-precision_panel']")
  expect_match(xml2::xml_attr(panel, "class"), "precision-chosen")

  doc2 <- xml2::read_html(as.character(single_dilution_ui("t")))
  panel2 <- xml2::xml_find_first(doc2, "//*[@id='t-precision_panel']")
  expect_false(grepl("precision-chosen", xml2::xml_attr(panel2, "class")))
})

test_that("with the dialog switched off the precision counts as chosen", {
  a <- module_args()
  testServer(single_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db,
                         pipettes_db = a$pipettes_db,
                         ask_precision = reactive(FALSE)), {
    session$setInputs(precision_mode = "pipette")
    session$flushReact()
    expect_true(attr(precision, "dialog_done")())
  })
})

test_that("Settings tab saves the form", {
  a <- module_args()
  app_settings <- reactiveVal(load_app_settings(a$data_dir))
  testServer(settings_server,
             args = list(app_settings = app_settings, pipettes_db = a$pipettes_db,
                         data_dir = a$data_dir), {
    session$setInputs(single__ask_precision = FALSE, dry__solvent = "DMSO",
                      dry__target_unit = "mM", single__stock_val = 2)
    session$setInputs(save_btn = 1)
  })
  s <- load_app_settings(a$data_dir)
  expect_false(ask_precision_setting(s, "single"))
  expect_true(ask_precision_setting(s, "mw"))
  expect_equal(tab_defaults(s, "dry")$solvent, "DMSO")
  expect_equal(tab_defaults(s, "single")$stock_val, 2)
  expect_equal(tab_defaults(isolate(app_settings()), "dry")$solvent, "DMSO")
})

test_that("precision dialog is filled in with the tab's settings", {
  dlg <- volume_precision_dialog(NS("t"), "Tab", groups = c("A", "B"),
                                 stock_sig = 4, diluent_sig = 2,
                                 mode = "pipette", group = "B")
  doc <- xml2::read_html(as.character(dlg))
  checked <- function(name) xml2::xml_attr(
    xml2::xml_find_first(doc, paste0("//input[@name='", name, "'][@checked]")), "value")
  expect_equal(checked("t-dlg_mode"), "pipette")
  expect_equal(checked("t-dlg_group"), "B")
  expect_equal(xml2::xml_attr(xml2::xml_find_first(doc, "//*[@id='t-dlg_stock_sig']"), "value"), "4")

  a <- module_args()
  testServer(single_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db,
                         pipettes_db = a$pipettes_db), {
    session$setInputs(precision_mode = "manual", stock_precision = 3, diluent_precision = 3)
    session$setInputs(precision_interaction = 1)
    # accepting the prefilled settings as they are
    session$setInputs(dlg_mode = "manual", dlg_stock_sig = 3, dlg_diluent_sig = 3)
    expect_true(attr(precision, "dialog_valid")())
    session$setInputs(dlg_apply = 1)
    expect_true(attr(precision, "dialog_done")())
  })
})

test_that("the default number of steps of the Multi-Step Planner can be set", {
  n_steps <- function(v) tab_defaults(list(tab_defaults = list(multi = list(n_steps = v))),
                                      "multi")$n_steps
  expect_equal(n_steps(NULL), "auto")
  expect_equal(n_steps("4"), "4")
  expect_equal(n_steps("11"), "auto")        # not offered -> factory
  doc <- xml2::read_html(as.character(multistep_dilution_ui("t",
    tab_defaults(list(tab_defaults = list(multi = list(n_steps = "4"))), "multi"))))
  sel <- xml2::xml_find_first(doc, "//*[@id='t-n_steps']/option[@selected]")
  expect_equal(xml2::xml_attr(sel, "value"), "4")
})
