test_that("show_work records steps", {
  clear_work()
  expect_output(show_work(), "No hound calculations")
  percent_change(120, 100)
  rate_per(data.frame(n = 1, p = 10), n, p)
  log <- show_work("data")
  expect_equal(nrow(log), 2)
  expect_equal(log$fn, c("percent_change", "rate_per"))
  expect_output(note <- show_work("markdown"), "How we did this")
  expect_match(note, "- Calculated the percent change", fixed = TRUE)
  clear_work()
  expect_equal(nrow(show_work("data")), 0)
})

test_that("theme_hound and chart_change build plots", {
  expect_s3_class(theme_hound(), "theme")
  d <- data.frame(g = c("a", "b"), old = c(1, 5), new = c(3, 4))
  p <- chart_change(d, g)
  expect_s3_class(p, "ggplot")
  expect_s3_class(chart_change(d, g, type = "bar"), "ggplot")
  d2 <- data.frame(g = c("a", "b"), y2010 = c(1, 5), y2020 = c(3, 4))
  expect_s3_class(chart_change(d2, g, old = y2010, new = y2020), "ggplot")
  expect_silent(ggplot2::ggplot_build(p))
})

test_that("hound_table builds a gt table", {
  skip_if_not_installed("gt")
  tbl <- hound_table(data.frame(a = "x", b = 1234.5), title = "T", source = "S")
  expect_s3_class(tbl, "gt_tbl")
})

test_that("to_datawrapper writes a clean CSV", {
  path <- tempfile(fileext = ".csv")
  d <- data.frame(name = c("a", "b"), big = c(1e7, NA), when = as.Date(c("2024-01-02", "2024-02-03")))
  expect_equal(to_datawrapper(d, path), path)
  lines <- readLines(path)
  expect_equal(lines[2], "\"a\",\"10000000\",\"2024-01-02\"")
  expect_equal(lines[3], "\"b\",,\"2024-02-03\"")
})
