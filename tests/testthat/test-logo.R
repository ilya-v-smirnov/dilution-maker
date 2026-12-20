# App logo: files in www/ and their links in the page head

test_that("logo and favicon files ship with the app", {
  www <- file.path(app_root, "www")
  for (f in c("logo.svg", "favicon-32.png", "apple-touch-icon.png")) {
    expect_true(file.exists(file.path(www, f)), info = f)
  }
  svg <- xml2::read_xml(file.path(www, "logo.svg"))
  expect_equal(xml2::xml_name(svg), "svg")
})
