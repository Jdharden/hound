test_that("sniff counts by bare names and strings", {
  d <- data.frame(a = c("x", "y", "x"), b = 1:3)
  out <- sniff(d, a)
  expect_equal(out$a, c("x", "y"))
  expect_equal(out$n, c(2L, 1L))
  expect_equal(sniff(d, "a"), out)
})

test_that("dig sums by group (it used to error)", {
  d <- data.frame(v = c("a", "a", "b"), amt = c(1, 2, 10))
  out <- dig(d, v, amt)
  expect_equal(out$v, c("b", "a"))
  expect_equal(out$total, c(10, 3))
  expect_equal(dig(d, "v", "amt"), out)
})

test_that("scent profiles each column", {
  d <- data.frame(x = c(1, NA, 3), y = c("a", "bb", "a"))
  expect_message(out <- scent(d), "3 rows")
  expect_equal(out$column, c("x", "y"))
  expect_equal(out$n_missing, c(1L, 0L))
  expect_equal(out$n_unique, c(2L, 2L))
})

test_that("find_dupes finds whole-row and key duplicates", {
  d <- data.frame(id = c(1, 2, 2, 3, 3), amt = c(5, 6, 6, 7, 8))
  expect_message(whole <- find_dupes(d), "1 extra")
  expect_equal(nrow(whole), 2)
  expect_message(by_id <- find_dupes(d, id), "2 extra")
  expect_equal(nrow(by_id), 4)
})

test_that("check_join reports matches and duplicate keys", {
  x <- data.frame(k = c("a", "b", "c"))
  y <- data.frame(id = c("a", "a", "d"), v = 1:3)
  expect_output(out <- check_join(x, y, by = c("k" = "id")), "left join returns 4 rows")
  expect_equal(out$x_matched, 1)
  expect_equal(out$x_unmatched, 2)
  expect_equal(out$y_unmatched, 1)
  expect_equal(out$y_dupe_keys, 1)
  expect_equal(out$left_join_rows, 4)
})

test_that("check_totals compares sums with reported totals", {
  d <- data.frame(g = c("a", "a", "b"), v = c(1, 2, 3), tot = c(3, 3, 4))
  expect_message(out <- check_totals(d, v, tot, .by = g), "1 of 2")
  expect_equal(out$matches, c(TRUE, FALSE))
  expect_true(check_totals(d, v, 6)$matches)
})
