# Volume precision dialog shown on the first interaction with a calculation tab

test_that("Clear resets the recipe fields but excludes volume precision on both tabs", {
  # shinyjs::reset("inputs_panel") works on DOM descendants in the browser.
  for (ui in list(single_dilution_ui, multistep_dilution_ui)) {
    doc <- xml2::read_html(as.character(ui("test")))
    panel <- xml2::xml_find_first(doc, "//*[@id='test-inputs_panel']")
    ids <- xml2::xml_attr(xml2::xml_find_all(panel, ".//*[@id]"), "id")
    expect_true(all(c("test-stock_val", "test-target_val", "test-final_vol") %in% ids))
    precision <- c("test-precision_mode", "test-pipette_group", "test-show_pipettes",
                   "test-stock_precision", "test-diluent_precision")
    expect_true(all(precision %in% xml2::xml_attr(xml2::xml_find_all(doc, "//*[@id]"), "id")))
    expect_false(any(precision %in% ids))
  }
})

test_that("precision dialog applies the chosen mode once per session", {
  a <- module_args()
  testServer(single_dilution_server,
             args = list(memory = a$memory, stocks_db = a$stocks_db,
                         pipettes_db = a$pipettes_db), {
    chosen <- attr(precision, "dialog_done")
    dialog_choice_valid <- attr(precision, "dialog_valid")
    session$setInputs(precision_mode = "pipette", stock_precision = 3, diluent_precision = 3)
    expect_false(chosen())

    session$setInputs(precision_interaction = 1)      # first click on the tab
    expect_false(dialog_choice_valid())          # nothing chosen yet

    session$setInputs(dlg_mode = "manual", dlg_stock_sig = 2, dlg_diluent_sig = 4)
    expect_true(dialog_choice_valid())
    session$setInputs(dlg_apply = 1)
    expect_true(chosen())

    # pipette mode needs a group
    session$setInputs(dlg_mode = "pipette")
    expect_false(dialog_choice_valid())
    session$setInputs(dlg_group = "no such group")
    expect_false(dialog_choice_valid())
    session$setInputs(dlg_group = a$pipettes_db()$groups[1])
    expect_true(dialog_choice_valid())
  })
})

test_that("Apply starts disabled in the dialog HTML, without the delayed shinyjs class", {
  # shinyjs::disabled() acts after a delay and could undo the server's enabling
  html <- as.character(volume_precision_dialog(NS("test"), "Tab", "Bench",
                                               mode = "pipette", group = "Bench"))
  button <- xml2::xml_find_first(xml2::read_html(html), "//*[@id='test-dlg_apply']")
  expect_false(is.na(xml2::xml_attr(button, "disabled")))
  expect_no_match(xml2::xml_attr(button, "class"), "shinyjs-disabled")
})
