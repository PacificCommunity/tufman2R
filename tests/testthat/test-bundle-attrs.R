test_that("no warning when attrs is empty or NULL", {
  report_row <- data.frame(title = "Test report", report_attrs = "year,flag_code")

  expect_no_warning(tuf_check_bundle_attrs(report_row, NULL))
  expect_no_warning(tuf_check_bundle_attrs(report_row, list()))
})

test_that("no warning when every supplied attr is recognised", {
  report_row <- data.frame(title = "Test report", report_attrs = "year, flag_code")

  expect_no_warning(
    tuf_check_bundle_attrs(report_row, list(year = 2024, flag_code = "FJ"))
  )
})

test_that("warns when a supplied attr isn't in the declared list", {
  report_row <- data.frame(title = "Test report", report_attrs = "year, flag_code")

  expect_warning(
    tuf_check_bundle_attrs(report_row, list(year = 2024, min_year = 2000)),
    "min_year"
  )
})

test_that("no false-positive warning when report_attrs is blank", {
  # An empty declared-attrs field isn't reliable evidence a report takes
  # no parameters at all - so nothing supplied should be flagged as
  # "unrecognised" purely because the metadata is empty.
  report_row <- data.frame(title = "Test report", report_attrs = "")

  expect_no_warning(tuf_check_bundle_attrs(report_row, list(year = 2024)))
})
