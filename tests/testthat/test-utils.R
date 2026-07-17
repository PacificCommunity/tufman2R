test_that("%||% returns y when x is NULL", {
  expect_equal(NULL %||% "fallback", "fallback")
})

test_that("%||% returns x when x is not NULL", {
  expect_equal("value" %||% "fallback", "value")
  expect_equal(0 %||% "fallback", 0)
  expect_equal(FALSE %||% "fallback", FALSE)
})
