make_bundle_file <- function(content) {
  path <- tempfile(fileext = ".yaml")
  writeLines(content, path)
  path
}

test_that("substitutes report_year and country_code placeholders", {
  path <- make_bundle_file(c(
    "country_code: {{country_code}}",
    "save_folder: data/scidata_{{report_year}}",
    "reports:",
    "  - user_report_id: 101",
    "    attrs:",
    "      year: {{report_year}}"
  ))

  bundle <- tuf_read_bundle(path, report_year = 2025, country_code = "fj")

  expect_equal(bundle$country_code, "FJ")
  expect_equal(bundle$save_folder, "data/scidata_2025")
  expect_equal(bundle$reports[[1]]$attrs$year, 2025)
})

test_that("errors if the file has no reports entry", {
  path <- make_bundle_file(c("country_code: {{country_code}}"))

  expect_error(
    tuf_read_bundle(path, report_year = 2025, country_code = "fj"),
    "no.*reports"
  )
})

test_that("errors if a report entry is missing user_report_id", {
  path <- make_bundle_file(c(
    "reports:",
    "  - attrs:",
    "      year: {{report_year}}"
  ))

  expect_error(
    tuf_read_bundle(path, report_year = 2025, country_code = "fj"),
    "user_report_id"
  )
})

test_that("a report with no attrs at all is valid", {
  path <- make_bundle_file(c(
    "reports:",
    "  - user_report_id: 105"
  ))

  bundle <- tuf_read_bundle(path, report_year = 2025, country_code = "fj")
  expect_equal(bundle$reports[[1]]$user_report_id, 105)
  expect_null(bundle$reports[[1]]$attrs)
})
