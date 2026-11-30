test_that("percent_change gets the direction right", {
  expect_equal(percent_change(new = 120, old = 100), 20)
  expect_equal(percent_change(new = 80, old = 100), -20)
  expect_equal(percent_change(c(110, 90), c(100, 100)), c(10, -10))
  expect_equal(percent_change(-5, -10), 50)
  expect_equal(percent_change(1344, 1200, digits = 0), 12)
})

test_that("percent_change from zero is NA with a warning", {
  expect_warning(out <- percent_change(5, 0), "undefined")
  expect_true(is.na(out))
})

test_that("pct_point_change handles percents and proportions", {
  expect_equal(pct_point_change(6, 4, quiet = TRUE), 2)
  expect_equal(pct_point_change(0.06, 0.04, quiet = TRUE), 2)
  expect_message(pct_point_change(6, 4), "percentage points")
  expect_equal(pct_point_change(0.5, 0.25, scale = "percent", quiet = TRUE), 0.25)
})

test_that("annual_rate compounds", {
  expect_equal(annual_rate(121, 100, 2), 10)
  expect_error(annual_rate(121, 100, 0))
})

test_that("index_to_base indexes within groups", {
  d <- data.frame(g = rep(c("a", "b"), each = 2), t = rep(1:2, 2), v = c(10, 15, 4, 2))
  out <- index_to_base(d, v, t, base = 1, .by = g)
  expect_equal(out$index, c(100, 150, 100, 50))
  expect_warning(index_to_base(d, v, t, base = 9), "base period")
})

test_that("rolling_avg is trailing by default", {
  expect_equal(rolling_avg(1:5, n = 3), c(NA, NA, 2, 3, 4))
  expect_equal(rolling_avg(1:5, n = 3, align = "center"), c(NA, 2, 3, 4, NA))
})

test_that("ytd_compare compares the same stretch of each year", {
  d <- data.frame(date = as.Date(c("2024-01-05", "2024-03-01", "2024-08-01",
                                   "2025-01-10", "2025-02-20")))
  out <- ytd_compare(d, date)
  expect_equal(out$year, c(2024L, 2025L))
  expect_equal(out$total, c(1, 2))
  expect_equal(out$pct_change, c(NA, 100))
  expect_equal(out$through, as.Date(c("2024-02-20", "2025-02-20")))

  d$amount <- c(10, 20, 30, 1, 2)
  out2 <- ytd_compare(d, date, value = amount, as_of = as.Date("2025-12-31"))
  expect_equal(out2$total, c(60, 3))
})

test_that("change_table compares two periods for every group", {
  d <- data.frame(g = c("a", "a", "b", "b", "c"), yr = c(1, 2, 1, 2, 1), v = c(10, 15, 20, 10, 5))
  out <- change_table(d, g, yr, v, from = 1, to = 2)
  expect_equal(out$g, c("a", "b", "c"))
  expect_equal(out$change, c(5, -10, NA))
  expect_equal(out$pct_change, c(50, -50, NA))
})
