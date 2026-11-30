test_that("say_number follows AP style", {
  expect_equal(say_number(c(0, 4, 9, 10, 1500, 2345678, 3.4e9, 2.5)),
               c("zero", "four", "nine", "10", "1,500", "2.3 million", "3.4 billion", "2.5"))
  expect_equal(say_number(c(5, 1250, 1.2e6, 19.99), money = TRUE),
               c("$5", "$1,250", "$1.2 million", "$19.99"))
  expect_equal(say_number(-1500), "-1,500")
  expect_equal(say_number(1e6), "1 million")
  expect_equal(say_number(4, spell_small = FALSE), "4")
  expect_true(is.na(say_number(NA_real_)))
})

test_that("say_percent drops trailing zeros", {
  expect_equal(say_percent(c(12, 12.46, 0.6)), c("12%", "12.5%", "0.6%"))
})

test_that("say_change writes the sentence", {
  expect_equal(say_change(1344, 1200, 2023, 2019), "rose 12%, from 1,200 in 2019 to 1,344 in 2023")
  expect_equal(say_change(90, 100), "fell 10%, from 100 to 90")
  expect_equal(say_change(100, 100), "was unchanged at 100")
  expect_equal(say_change(5, 0), "rose from zero to five")
  expect_match(say_change(1000.4, 1000), "essentially unchanged")
  expect_equal(say_change(41.2e6, 45e6, money = TRUE, down = "shrank"),
               "shrank 8%, from $45 million to $41.2 million")
})

test_that("say_ratio puts ratios in words", {
  expect_equal(say_ratio(c(2.34, 2, 1.02, 0.5, 3)),
               c("2.3 times", "twice", "about the same as", "half", "three times"))
  expect_equal(say_ratio(c(0.25, 0.26, 0.48, 0.04, 0.97, 0.3), style = "fraction"),
               c("1 in 4", "just over 1 in 4", "nearly half", "1 in 25", "nearly all", "3 in 10"))
  expect_error(say_ratio(2, style = "fraction"))
})

test_that("say_rank uses AP ordinals", {
  expect_equal(say_rank(3, 50, "states"), "third-highest of 50 states")
  expect_equal(say_rank(c(1, 12), direction = "lowest"), c("lowest", "12th-lowest"))
  expect_equal(say_rank(2, tied = TRUE), "tied for second-highest")
  expect_equal(say_rank(5, noun = "counties"), "fifth-highest among counties")
})

test_that("ap_date abbreviates the right months", {
  d <- as.Date(c("2024-01-05", "2024-03-15", "2024-09-04", "2024-06-30"))
  expect_equal(ap_date(d, year = "always"),
               c("Jan. 5, 2024", "March 15, 2024", "Sept. 4, 2024", "June 30, 2024"))
  expect_equal(ap_date(d[1], year = "never"), "Jan. 5")
  expect_equal(ap_date(Sys.Date(), year = "auto"), ap_date(Sys.Date(), year = "never"))
})
