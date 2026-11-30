test_that("rate_per calculates per-capita rates", {
  d <- data.frame(g = c("a", "a", "b"), n = c(1, 3, 10), pop = c(1000, 3000, 100000))
  expect_equal(rate_per(d, n, pop, per = 1000)$rate, c(1, 1, 0.1))
  grouped <- rate_per(d, n, pop, per = 1000, .by = g)
  expect_equal(grouped$n, c(4, 10))
  expect_equal(grouped$rate, c(1, 0.1))
})

test_that("small_n_flag marks small counts", {
  d <- data.frame(n = c(5, 25, NA))
  expect_message(out <- small_n_flag(d, n), "1 of 3")
  expect_equal(out$small_n, c(TRUE, FALSE, NA))
})

test_that("rate_ratio returns ratio and interval", {
  out <- rate_ratio(30, 1000, 20, 1000)
  expect_equal(out$ratio, 1.5)
  expect_true(out$lower < 1.5 && out$upper > 1.5)
})

test_that("relative_risk no longer rounds to whole numbers", {
  expect_output(r <- relative_risk(30, 1000, 20, 1000), "1.5 times")
  expect_equal(r, 1.5)
  expect_silent(relative_risk(30, 1000, 20, 1000, quiet = TRUE))
})

test_that("share_of adds to 100", {
  d <- data.frame(g = c("a", "a", "b"), v = c(1, 3, 5))
  expect_equal(share_of(d, v)$share, c(1, 3, 5) / 9 * 100)
  expect_equal(share_of(d, v, .by = g)$share, c(25, 75, 100))
})

test_that("adjust_inflation uses CPI-U", {
  expect_equal(adjust_inflation(100, 2020, 2020), 100)
  expected <- 100 * cpi_u$cpi[cpi_u$year == 2024] / cpi_u$cpi[cpi_u$year == 2000]
  expect_equal(adjust_inflation(100, 2000, 2024), expected)
  expect_equal(round(adjust_inflation(1.60, 1968, 2024), 2), 14.43)
  expect_warning(out <- adjust_inflation(100, 1800, 2024), "No CPI")
  expect_true(is.na(out))
  custom <- data.frame(year = c(1, 2), cpi = c(100, 110))
  expect_equal(adjust_inflation(10, 1, 2, cpi = custom), 11)
})

test_that("bundled CPI table matches BLS annual averages", {
  expect_equal(cpi_u$cpi[cpi_u$year == 2020], 258.811)
  expect_equal(cpi_u$cpi[cpi_u$year == 2023], 304.702)
  expect_equal(max(cpi_u$year), 2025)
})

test_that("cpi_annual averages months", {
  raw <- data.frame(Date = c("2000-01-01", "2000-02-01", "2001-01-01"), Index = c(1, 3, 5))
  out <- hound:::cpi_annual(raw)
  expect_equal(out$cpi, c(2, 5))
  expect_equal(nrow(hound:::cpi_annual(raw, complete_only = TRUE)), 0)
})

test_that("acs_compare follows the Census method", {
  out <- acs_compare(15.0, 1.3, 14.2, 1.1)
  expect_false(out$significant)
  expect_equal(out$moe_difference, sqrt(1.3^2 + 1.1^2), tolerance = 1e-6)
  expect_true(acs_compare(20, 1, 10, 1)$significant)
})
