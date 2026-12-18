# History panel: saved recipes listed newest first, with a summary per type

test_that("history lists saved recipes in the order of saving", {
  m <- init_memory()
  expect_equal(nrow(history_entries(m)), 0)

  a <- calculate_single_dilution(1, "mg/ml", 10, UGML, 10, "ml", diluent = "PBS",
                                 solution_name = "Ab")
  m <- save_to_memory(m, a)
  Sys.sleep(0.01)
  d <- calculate_dry_substance("NaCl", 58.44, 150, "mM", 50, "ml", solvent = "Water")
  m <- save_to_memory(m, d)

  h <- history_entries(m)
  expect_equal(h$name, c("Ab", "NaCl"))
  expect_equal(h$type, c("Single", "Dry Substance"))
  expect_equal(h$target[1], paste0("10 ", UGML))
  expect_equal(h$volume, c("10 ml", "50 ml"))
  expect_equal(h$medium, c("PBS", "Water"))

  # a series keeps the order of its values
  for (t in c(30, 3)) {
    m <- save_to_memory(m, calculate_single_dilution(1, "mg/ml", t, UGML, 1, "ml",
                                                     solution_name = "S"))
  }
  expect_equal(tail(history_entries(m)$target, 2), paste0(c(30, 3), " ", UGML))
  m <- clear_scenario_memory(m, "single_dilution")
  m <- save_to_memory(m, a)

  # removed recipes disappear from the history
  m <- remove_from_memory_by_id(m, history_entries(m)$id[1])
  expect_equal(history_entries(m)$name, "Ab")
})

test_that("history panel shows count, summary and filter", {
  memory <- reactiveVal(init_memory())
  testServer(history_panel_server, args = list(memory = memory), {
    expect_match(as.character(output$list$html), "Nothing saved yet")
    m <- init_memory()
    for (n in c("Alpha", "Beta")) {
      m <- save_to_memory(m, calculate_single_dilution(1, "mg/ml", 10, UGML, 1, "ml",
                                                       solution_name = n))
    }
    memory(m)
    session$flushReact()
    expect_match(as.character(output$count_badge$html), ">2<")
    expect_match(as.character(output$summary$html), "Single 2")
    # newest first by default, oldest first on request; numbers stay
    pos <- function(html, x) regexpr(x, html, fixed = TRUE)
    html <- as.character(output$list$html)
    expect_match(html, 'data-latest="top"')
    expect_lt(pos(html, "Beta"), pos(html, "Alpha"))
    session$setInputs(order = "asc")
    html <- as.character(output$list$html)
    expect_match(html, 'data-latest="bottom"')
    expect_lt(pos(html, "Alpha"), pos(html, "Beta"))
    expect_match(html, "2.</span>", fixed = TRUE)

    session$setInputs(filter = "beta")
    html <- as.character(output$list$html)
    expect_match(html, "Beta")
    expect_false(grepl("Alpha", html))
  })
})
