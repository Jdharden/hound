test_that("fix_fips pads codes", {
  expect_equal(fix_fips(c(1001, 6037)), c("01001", "06037"))
  expect_equal(fix_fips(c("1", "48"), type = "state"), c("01", "48"))
  expect_equal(fix_fips("1001.0"), "01001")
  expect_equal(fix_fips(1001020100), "01001020100")
  expect_true(is.na(fix_fips(NA)))
})

test_that("parse_money reads common formats", {
  expect_equal(parse_money(c("$1,234.50", "(500)", "1.2M", "$3 billion", "250-", "4k")),
               c(1234.5, -500, 1.2e6, 3e9, -250, 4000))
  expect_warning(out <- parse_money(c("abc", "")), "Could not read 1")
  expect_true(all(is.na(out)))
})

test_that("standardize_names builds matching keys", {
  expect_equal(standardize_names(c("Smith, John", "JOHN  SMITH ", "Smith Jr., John")),
               c("JOHN SMITH", "JOHN SMITH", "JOHN SMITH JR"))
  expect_equal(standardize_names(c("Acme Holdings, L.L.C.", "Acme Holdings Limited Liability Company")),
               c("ACME HOLDINGS LLC", "ACME HOLDINGS LLC"))
  expect_equal(standardize_names("Smith, John", flip_comma = FALSE), "SMITH JOHN")
})

test_that("state_convert converts any form", {
  expect_equal(state_convert(c("CA", "texas", "N.Y.", "6", "Calif.", "dc")),
               c("California", "Texas", "New York", "California", "California", "District of Columbia"))
  expect_equal(state_convert(c("California", "Texas"), to = "ap"), c("Calif.", "Texas"))
  expect_equal(state_convert("Alabama", to = "fips"), "01")
  expect_warning(out <- state_convert("Atlantis"), "Could not match")
  expect_true(is.na(out))
  expect_equal(nrow(state_info), 52)
})
