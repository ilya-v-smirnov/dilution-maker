# Export folder: settings file, safe file names, saving exports to a folder

test_that("export folder is stored in the private settings file", {
  d <- local_data_dir()
  expect_null(get_export_dir(d))
  out <- withr::local_tempdir()
  set_export_dir(out, d)
  expect_true(file.exists(file.path(d, "private", "settings.json")))
  expect_equal(get_export_dir(d), out)
  set_export_dir(NULL, d)
  expect_null(get_export_dir(d))
  # a broken settings file is ignored
  writeLines("{not json", file.path(d, "private", "settings.json"))
  expect_null(get_export_dir(d))
})

test_that("export folder problems are reported", {
  expect_match(export_dir_problem(NULL), "No folder")
  expect_match(export_dir_problem(file.path(tempdir(), "no-such-folder-xyz")), "not found")
  expect_null(export_dir_problem(withr::local_tempdir()))
})

test_that("unique_file_path never overwrites an existing file", {
  out <- withr::local_tempdir()
  expect_equal(unique_file_path(out, "a.docx"), file.path(out, "a.docx"))
  file.create(file.path(out, "a.docx"))
  expect_equal(unique_file_path(out, "a.docx"), file.path(out, "a (2).docx"))
  file.create(file.path(out, "a (2).docx"))
  expect_equal(unique_file_path(out, "a.docx"), file.path(out, "a (3).docx"))
})

test_that("short_path keeps the drive and the last two folders", {
  expect_equal(short_path("C:\\a\\b"), "C:\\a\\b")
  long <- "C:\\Users\\someone\\Documents\\Laboratory\\Projects\\2026\\Recipes\\Exports"
  expect_equal(short_path(long), "C:\\\u2026\\Recipes\\Exports")
})

test_that("Saved Recipes saves exports to the chosen folder", {
  d <- local_data_dir()
  out <- withr::local_tempdir()
  set_export_dir(out, d)
  mem <- reactiveVal(save_to_memory(init_memory(),
    calculate_single_dilution(1.7, "mg/ml", 10, UGML, 10, "ml", solution_name = "antibody")))
  testServer(saved_recipes_server, args = list(memory = mem, data_dir = d), {
    session$setInputs(show_pipettes = FALSE, keep_warnings = TRUE, show_consumption = FALSE)
    session$setInputs(export_word_to_folder = 1)
    session$setInputs(export_single_xlsx_to_folder = 1)
    files <- list.files(out)
    expect_length(grep("^lab_instructions_.*\\.docx$", files), 1)
    expect_length(grep("^single_dilution_instructions_.*\\.xlsx$", files), 1)
    x <- readxl::read_excel(file.path(out, grep("xlsx$", files, value = TRUE)))
    expect_equal(x$Solution, "antibody")

    # back to browser downloads
    session$setInputs(reset_export_dir = 1)
    expect_null(get_export_dir(d))
  })
})

test_that("a remembered export folder that no longer exists is dropped", {
  d <- local_data_dir()
  set_export_dir(file.path(tempdir(), "removed-folder-xyz"), d)
  testServer(saved_recipes_server, args = list(memory = reactiveVal(init_memory()), data_dir = d), {
    expect_null(export_dir())
  })
})

test_that("Open folder uses a function that exists on Windows", {
  skip_on_os(c("mac", "linux", "solaris"))
  # regression: shell.exec is in base, utils::shell.exec does not exist
  expect_true(is.function(get0("shell.exec", envir = baseenv())))
  expect_false(any(grepl("utils::shell.exec", deparse(open_folder), fixed = TRUE)))
})
