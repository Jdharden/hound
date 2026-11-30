# hound 0.2.0

## Bug fixes

* `percent_change()` reported the wrong direction: it computed
  `(old - new) / old`, so a rise from 100 to 120 printed as a decrease. It now
  computes `(new - old) / old`, is vectorized and returns the number instead of
  printing a sentence. Use `say_change()` for the sentence.
* `relative_risk()` rounded the ratio to a whole number, so 1.4 printed as
  "1 times". It now prints one decimal place and returns the ratio. New code
  should use `rate_ratio()`, which adds a confidence interval.
* `dig()` failed because the data frame was never passed to `group_by()`. It
  now works with bare names or strings.
* `sniff()` and `dig()` now return tibbles instead of only printing them, and
  include each value's share of the total.

## New functions

* Explore and check: `scent()`, `find_dupes()`, `check_join()`, `check_totals()`.
* Change over time: `pct_point_change()`, `annual_rate()`, `index_to_base()`,
  `rolling_avg()`, `ytd_compare()`, `change_table()`.
* Rates and adjustment: `rate_per()`, `small_n_flag()`, `rate_ratio()`,
  `share_of()`, `adjust_inflation()`, `fetch_cpi()`, `acs_compare()`.
* Ranking and context: `rank_with_ties()`, `top_n_share()`, `record_check()`,
  `vs_benchmark()`.
* Outliers: `find_outliers()`, `spike_detect()`, `mean_or_median()`.
* Cleaning: `fix_fips()`, `parse_money()`, `standardize_names()`,
  `state_convert()`.
* Plain language: `say_number()`, `say_percent()`, `say_change()`,
  `say_ratio()`, `say_rank()`, `ap_date()`.
* Presentation: `theme_hound()`, `chart_change()`, `hound_table()`,
  `to_datawrapper()`.
* Methods notes: `show_work()` and `clear_work()`.

## New data

* `cpi_u`: annual average CPI-U, 1913 to 2025.
* `state_info`: state names, postal codes, AP abbreviations and FIPS codes.

## Package changes

* Imports trimmed from the tidyverse meta-package to dplyr, ggplot2, rlang
  and tibble.
* Every function has its own documentation, examples and tests.
* Four vignettes and a full README.
