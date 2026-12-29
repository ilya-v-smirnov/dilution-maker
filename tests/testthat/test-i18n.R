# Interface languages: completeness of the dictionaries, tr(), results in both
# languages, saving the chosen language

ru <- TRANSLATIONS$ru
placeholders <- function(x) sort(unique(regmatches(x, gregexpr("\\{[a-z0-9_]+\\}", x))[[1]]))

# English texts of all tr("...") calls and of the labels in tr_choices()
code_texts <- function() {
  out <- character(0)
  literal <- function(e) {
    if (is.character(e)) return(e)
    if (!is.call(e)) return(character(0))
    fn <- as.character(e[[1]])[1]
    if (fn == "paste") return(tryCatch(eval(e, baseenv()), error = function(err) character(0)))
    if (fn == "if") return(unlist(lapply(as.list(e)[-(1:2)], literal)))
    if (fn %in% c("c", "{", "(")) return(unlist(lapply(as.list(e)[-1], literal)))
    character(0)
  }
  walk <- function(e) {
    if (is.call(e) && length(e) > 1) {
      fn <- as.character(e[[1]])[1]
      if (fn == "tr") out <<- c(out, literal(e[[2]]))
      if (fn == "tr_choices") out <<- c(out, setdiff(names(as.list(e[[2]])), ""))
    }
    if (is.recursive(e)) for (x in as.list(e)) if (!missing(x)) walk(x)
  }
  for (f in list.files(file.path(app_root, "R"), full.names = TRUE)) {
    for (e in parse(f, encoding = "UTF-8", keep.source = FALSE)) walk(e)
  }
  unique(out)
}

test_that("every text of the code has a Russian translation", {
  texts <- code_texts()
  expect_gt(length(texts), 300)
  expect_equal(setdiff(texts, names(ru)), character(0))
  # texts that tr() gets through variables
  by_variable <- c(NEGATIVE_DILUENT_WARNING, SERIES_HEADER, CHECKLIST_HEADER,
                   unname(RECIPE_SHORT_LABELS), names(SORT_KEYS),
                   vapply(unname(RECIPE_SCENARIOS), scenario_display_name, character(1)),
                   LIQUID_STOCKS_SHEET)
  expect_equal(setdiff(by_variable, names(ru)), character(0))
})

test_that("every text of the page has a Russian translation", {
  page <- tagList(
    lapply(names(SETTINGS_TABS), function(tab) SETTINGS_TABS[[tab]]$label),
    single_dilution_ui("a"), multistep_dilution_ui("b"), mw_based_ui("c"), dry_substance_ui("d"),
    dilution_series_ui("e"), buffers_ui("f"), saved_recipes_ui("g"), mw_database_ui("h"),
    settings_ui("i", list()), history_panel_ui("j"))
  html <- as.character(htmltools::renderTags(page)$html)
  attrs <- regmatches(html, gregexpr('(placeholder|title)="[^"]*"', html))[[1]]
  body <- gsub("(?s)<(script|style)[^>]*>.*?</\\1>", "<", html, perl = TRUE)
  texts <- c(strsplit(body, "<[^>]*>")[[1]], sub('^[a-z]+="(.*)"$', "\\1", attrs))
  for (e in list(c("&lt;", "<"), c("&gt;", ">"), c("&quot;", '"'), c("&#39;", "'"), c("&amp;", "&"))) {
    texts <- gsub(e[1], e[2], texts, fixed = TRUE)
  }
  texts <- unique(trimws(gsub("[[:space:]]+", " ", texts)))
  texts <- texts[grepl("[A-Za-z]{2}", texts)]
  units <- c(ALL_CONC_UNITS, VOLUME_UNITS, SOLUTION_CONC_UNITS)
  expect_gt(length(texts), 200)
  expect_equal(setdiff(texts, c(names(ru), units)), character(0))
})

test_that("the texts of the built-in recipes have a Russian translation", {
  b <- get_builtin_buffer_recipes()
  texts <- unique(c(b$recipes$description, b$recipes$solvent, b$recipes$notes, b$recipes$storage,
                    b$items$text, b$items$titrant))
  expect_equal(setdiff(texts[nzchar(texts)], c(names(ru), "P20", "NaOH")), character(0))
})

test_that("translations are complete, unique and keep the placeholders", {
  expect_false(anyDuplicated(names(ru)) > 0)
  expect_true(all(nzchar(ru)))
  same <- vapply(seq_along(ru), function(i) {
    identical(placeholders(names(ru)[i]), placeholders(ru[[i]]))
  }, logical(1))
  expect_equal(names(ru)[!same], character(0))
  # the warning is recognised by its start (MW-based tab)
  expect_match(with_language("ru", calculate_single_dilution(1, "mM", 10, "mM", 1, "ml"))$warnings[1],
               paste0("^", ru[[NEGATIVE_DILUENT_WARNING]]))
  # Excel: names of sheets
  sheets <- ru[c(vapply(unname(RECIPE_SCENARIOS), scenario_display_name, character(1)),
                 "Composition", "Reagent consumption")]
  expect_true(all(nchar(sheets) <= 31 & !grepl("[][*?:/\\\\]", sheets)))
})

test_that("tr() translates, fills placeholders and leaves unknown texts alone", {
  expect_equal(tr("Step {i}", i = 2), "Step 2")
  expect_equal(with_language("ru", tr("Step {i}", i = 2)), "\u0428\u0430\u0433 2")
  expect_equal(with_language("ru", tr(c(a = "My buffer", b = "stock"))),
               c(a = "My buffer", b = "\u0441\u0442\u043e\u043a"))
  expect_equal(tr("Group '{name}' created.", name = "{name} \\1"), "Group '{name} \\1' created.")
  expect_equal(current_language(), "en")
  expect_error(with_language("ru", stop("x")))
  expect_equal(current_language(), "en")
  expect_equal(valid_language("xx"), "en")
  expect_equal(valid_language(NULL), "en")
})

test_that("a saved result is shown and exported in the language in use", {
  r <- in_every_language(function() calculate_single_dilution(10, "mM", 1, "mM", 1, "ml"))
  expect_match(r$instruction_text, "1 mM solution in PBS", fixed = TRUE)
  m <- save_to_memory(init_memory(), r)
  saved <- m$single_dilution[[1]]
  shown <- with_language("ru", localized(saved))
  expect_match(shown$instruction_text,
               "\u0440\u0430\u0441\u0442\u0432\u043e\u0440 1 mM \u0432 PBS", fixed = TRUE)
  expect_equal(shown$memory_id, saved$memory_id)
  expect_equal(localized(saved)$instruction_text, r$instruction_text)
  # results without versions are shown as they are
  plain <- calculate_single_dilution(10, "mM", 1, "mM", 1, "ml")
  expect_identical(with_language("ru", localized(plain)), plain)
  # a name typed by the user is never translated
  named <- in_every_language(function() calculate_single_dilution(10, "mM", 1, "mM", 1, "ml",
                                                                  solution_name = "stock"))
  expect_match(with_language("ru", localized(named))$instruction_text, "1 mM stock ", fixed = TRUE)
})

test_that("the language is saved and kept by the other settings", {
  dir <- withr::local_tempdir()
  server <- function(input, output, session) language_server(input, session, data_dir = dir)
  shiny::testServer(server, {
    expect_equal(tr("stock"), "stock")
    session$setInputs(app_language = "ru")
    expect_equal(isolate(session$userData$language()), "ru")
    expect_equal(tr("Up"), ru[["Up"]])
    session$setInputs(app_language = "xx")
    expect_equal(isolate(session$userData$language()), "en")
    session$setInputs(app_language = "ru")
  })
  expect_equal(load_app_settings(dir)$language, "ru")
  save_user_defaults(list(), dir)
  expect_equal(load_app_settings(dir)$language, "ru")
})

test_that("the page starts in the saved language and has the buttons in the navbar", {
  page <- add_language_switch(navbarPage("App", theme = bslib::bs_theme(version = 5), tabPanel("A")))
  html <- as.character(page)
  expect_match(html, 'data-language="ru"', fixed = TRUE)
  script <- as.character(language_script("ru"))
  expect_match(script, "language = 'ru';", fixed = TRUE)
  expect_false(grepl("__DICT__|__LANGUAGE__", script))
  expect_match(as.character(language_script("xx")), "language = 'en';", fixed = TRUE)
})
