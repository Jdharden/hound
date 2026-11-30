# hound

hound helps journalists and other storytellers analyze data without making
the mistakes that lead to corrections, and show their work when they're done.

It does the calculations reporters use most (percent change, rates per
capita, inflation, year-to-date comparisons, rankings), checks data for the
problems that trip up stories (duplicates, bad joins, small counts, totals
that don't add up), and turns results into AP-style numbers and sentences,
charts and tables. Every calculation is recorded, so `show_work()` can print a
methods note for your editor or a "How we did this" box.

## Installation

```r
# install.packages("remotes")
remotes::install_github("Jdharden/hound", build_vignettes = TRUE)
```

## A quick example

```r
library(hound)

overdoses <- data.frame(
  county = c("Adams", "Baker", "Clark"),
  deaths = c(14, 120, 3),
  population = c(52000, 410000, 6100)
)

overdoses |>
  rate_per(deaths, population) |>
  small_n_flag(deaths)
#> 2 of 3 rows have fewer than 20 deaths. Rates for those rows may be unreliable.
#>   county deaths population     rate small_n
#> 1  Adams     14      52000 26.92308    TRUE
#> 2  Baker    120     410000 29.26829   FALSE
#> 3  Clark      3       6100 49.18033    TRUE

paste("Enrollment", say_change(new = 1344, old = 1200, new_label = 2023, old_label = 2019))
#> [1] "Enrollment rose 12%, from 1,200 in 2019 to 1,344 in 2023"

adjust_inflation(1.60, from_year = 1968, to_year = 2024)
#> [1] 14.42953

pct_point_change(new = 6, old = 4)
#> That is a change of 2.0 percentage points (a 50.0% increase in the rate
#> itself). Write "points", not "percent".
#> [1] 2

show_work()
#> How we did this
#>
#> 1. Calculated deaths per 100,000 population by dividing deaths by population. [rate_per()]
#> 2. Flagged 2 rows with fewer than 20 deaths as too small for a reliable rate. [small_n_flag()]
#> 3. Adjusted dollars from 1968 to 2024 dollars using the annual average CPI-U ... [adjust_inflation()]
#> 4. Calculated the change in percentage points by subtracting the old rate from the new rate (2.0 points). [pct_point_change()]
```

## What's in the package

| Theme | Functions |
|---|---|
| Explore and check | `sniff()` counts values, `dig()` sums by group, `scent()` profiles a dataset, `find_dupes()`, `check_join()`, `check_totals()` |
| Change over time | `percent_change()`, `pct_point_change()`, `annual_rate()`, `index_to_base()`, `rolling_avg()`, `ytd_compare()`, `change_table()` |
| Rates and adjustment | `rate_per()`, `small_n_flag()`, `rate_ratio()`, `share_of()`, `adjust_inflation()`, `fetch_cpi()`, `acs_compare()` |
| Ranking and context | `rank_with_ties()`, `top_n_share()`, `record_check()`, `vs_benchmark()` |
| Outliers | `find_outliers()`, `spike_detect()`, `mean_or_median()` |
| Cleaning | `fix_fips()`, `parse_money()`, `standardize_names()`, `state_convert()` |
| Plain language | `say_number()`, `say_percent()`, `say_change()`, `say_ratio()`, `say_rank()`, `ap_date()` |
| Charts and tables | `theme_hound()`, `chart_change()`, `hound_table()` (needs gt), `to_datawrapper()` |
| Methods notes | `show_work()`, `clear_work()` |

hound also ships two datasets: `cpi_u`, annual CPI-U averages from the Bureau
of Labor Statistics (1913 to 2025), and `state_info`, with state names, postal
codes, AP abbreviations and FIPS codes.

## Conventions

* Data frame first, so functions work in a pipeline, with bare column names:
  `rate_per(df, deaths, population)`.
* Functions that compare two values take the new value first, then the old
  one, as `percent_change(new, old)` always has.
* Calculations return numbers or tibbles. Sentences come from the `say_*()`
  family, so the math and the wording stay separate.
* Functions warn you about common traps: small counts, unmatched joins,
  percent versus percentage points, and averages pulled by outliers.

## Learn more

* `vignette("hound")`: from raw data to a sentence, chart and methods note
* `vignette("checking-data")`: duplicates, joins, totals and cleaning
* `vignette("rates-and-change")`: per-capita rates, inflation, year to date
  and Census margins of error
* `vignette("writing-with-numbers")`: AP style, rankings, outliers, charts
  and tables

## Upgrading from 0.1.0

`percent_change()` used to calculate `(old - new) / old`, which reported
increases as decreases. It now returns the correct value as a number instead
of printing a sentence. `relative_risk()` no longer rounds to a whole number,
and `dig()` works again. See `NEWS.md` for details.
