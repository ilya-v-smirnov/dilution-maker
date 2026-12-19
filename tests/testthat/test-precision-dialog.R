# Volume precision dialog shown on the first interaction with a calculation tab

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
