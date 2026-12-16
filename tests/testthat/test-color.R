test_that("a palette index gives its hex code, as the API v8 did", {
  expect_equal(toggl_color(0), "#0b83d9")
  expect_equal(toggl_color(2), "#d94182")
  expect_equal(toggl_color(2L), "#d94182")
  expect_equal(toggl_color("2"), "#d94182")
  expect_equal(toggl_color(14), "#991102")
})

test_that("a hex code is kept, in lower case", {
  expect_equal(toggl_color("#06aaf5"), "#06aaf5")
  expect_equal(toggl_color("#D94182"), "#d94182")
})

test_that("NULL stays NULL, so that no color is sent", {
  expect_null(toggl_color(NULL))
})

test_that("anything else is refused before any request", {
  expect_error(toggl_color(15), "palette index from 0 to 14")
  expect_error(toggl_color(-1), "palette index")
  expect_error(toggl_color(1.5), "palette index")
  expect_error(toggl_color("red"), "hex code")
  expect_error(toggl_color("#d9418"), "hex code")
  expect_error(toggl_color(NA), "single hex code")
  expect_error(toggl_color(c(1, 2)), "single hex code")
})

test_that("only character and numeric values are read as an index", {
  expect_error(toggl_color(factor("2")), "not a factor")
  expect_error(toggl_color(TRUE), "not a logical")
  expect_error(toggl_color(2+0i), "not a complex")
  expect_error(toggl_color(as.Date(3)), "not a Date")
  expect_error(toggl_color(list(2)), "not a list")
})
