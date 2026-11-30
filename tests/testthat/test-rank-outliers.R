test_that("rank_with_ties labels ties", {
  x <- c(10, 30, 20, 20)
  expect_equal(rank_with_ties(x), c("4th", "1st", "tied for 2nd", "tied for 2nd"))
  expect_equal(rank_with_ties(x, label = FALSE), c(4L, 1L, 2L, 2L))
  expect_equal(rank_with_ties(c(1, 2), desc = FALSE), c("1st", "2nd"))
  expect_equal(hound:::ordinal_suffix(c(1, 2, 3, 11, 12, 13, 21, 112)),
               c("1st", "2nd", "3rd", "11th", "12th", "13th", "21st", "112th"))
})

test_that("top_n_share reports the share of the top groups", {
  d <- data.frame(g = c("a", "b", "c", "a"), v = c(5, 3, 1, 1))
  expect_message(out <- top_n_share(d, v, g, n = 1), "60%")
  expect_equal(out$g, "a")
  expect_equal(out$share, 60)
})

test_that("record_check finds highest since", {
  d <- data.frame(yr = 2000:2005, v = c(5, 9, 3, 4, 2, 8))
  out <- record_check(d, v, yr)
  expect_equal(out$highest_since, 2001L)
  expect_false(out$record_high)
  expect_equal(out$rank_high, 2L)
  out2 <- record_check(d, v, yr, at = 2001)
  expect_true(out2$record_high)
  expect_true(is.na(out2$highest_since))
})

test_that("vs_benchmark compares with a number or function", {
  d <- data.frame(v = c(10, 20, 30))
  out <- vs_benchmark(d, v)
  expect_equal(out$benchmark, rep(20, 3))
  expect_equal(out$ratio, c(0.5, 1, 1.5))
  expect_equal(vs_benchmark(d, v, benchmark = 10)$pct_diff, c(0, 100, 200))
})

test_that("find_outliers flags extreme values", {
  d <- data.frame(v = c(10, 11, 12, 10, 11, 50))
  for (m in c("iqr", "zscore", "mad")) {
    thr <- if (m == "zscore") 2 else NULL
    out <- suppressMessages(find_outliers(d, v, method = m, threshold = thr))
    expect_equal(out$is_outlier, c(rep(FALSE, 5), TRUE), info = m)
  }
})

test_that("spike_detect flags jumps above the baseline", {
  d <- data.frame(t = 6:1, v = rev(c(10, 10, 10, 30, 10, 12)))
  out <- spike_detect(d, v, t)
  expect_equal(out$t, 1:6)
  expect_equal(out$is_spike, c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE))
})

test_that("mean_or_median recommends the median for skewed data", {
  expect_message(out <- mean_or_median(c(1, 2, 3, 100)), "median")
  expect_equal(out$recommended, "median")
  expect_equal(suppressMessages(mean_or_median(c(1, 2, 3)))$recommended, "either")
})
