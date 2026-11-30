#' Percent change
#'
#' Calculates the percent change from `old` to `new`: `(new - old) / old * 100`.
#' The argument order matches earlier versions of hound (`new` first). Use
#' named arguments if you want to be sure. For a ready-to-publish sentence, see
#' [say_change()].
#'
#' A percent change from zero is undefined, so those values return `NA` with a
#' warning. When the baseline is negative, the change is measured against its
#' absolute value so that an improvement from -10 to -5 is a positive change.
#'
#' @param new The newer value or values.
#' @param old The older (baseline) value or values.
#' @param digits Number of decimal places to round to, or `NULL` (the default)
#'   to leave the result unrounded.
#'
#' @return A numeric vector of percent changes, where `12` means 12%.
#' @seealso [pct_point_change()] for changes in rates, [say_change()] for a
#'   sentence, [change_table()] for changes across many groups.
#' @export
#' @examples
#' # Enrollment grew from 1,200 to 1,344
#' percent_change(new = 1344, old = 1200)
#'
#' # Works on whole columns
#' percent_change(c(110, 90, 100), c(100, 100, 100))
percent_change <- function(new, old, digits = NULL) {
  check_number(new)
  check_number(old)
  zero <- !is.na(old) & old == 0
  if (any(zero)) {
    rlang::warn("Percent change from a baseline of zero is undefined; returning NA for those values.")
  }
  out <- (new - old) / abs(old) * 100
  out[zero] <- NA_real_
  if (!is.null(digits)) out <- round(out, digits)
  if (length(out) == 1) {
    log_work("percent_change", sprintf(
      "Calculated the percent change from %s to %s as (new - old) / old, which is %s%%.",
      fmt_num(old, 2), fmt_num(new, 2), fmt_num(out, 1)
    ))
  } else {
    log_work("percent_change", sprintf(
      "Calculated percent change as (new - old) / old for %d pairs of values.", length(out)
    ))
  }
  out
}

#' Percentage-point change
#'
#' The difference between two rates or percentages, in percentage points. When
#' unemployment rises from 4% to 6%, that is a 2 percentage point increase, but
#' a 50% increase. Mixing those up is one of the most common corrections in
#' data journalism, so for a single value this function reports both.
#'
#' @param new,old The newer and older rates.
#' @param scale How the rates are written. `"percent"` means 4% is written as
#'   `4`. `"proportion"` means it is written as `0.04`. `"auto"` (the default)
#'   assumes proportions when every value is between -1 and 1.
#' @param quiet Suppress the message comparing points and percent?
#'
#' @return A numeric vector of percentage-point changes.
#' @export
#' @examples
#' pct_point_change(new = 6, old = 4)
#' pct_point_change(new = 0.06, old = 0.04)
pct_point_change <- function(new, old, scale = c("auto", "percent", "proportion"),
                             quiet = FALSE) {
  check_number(new)
  check_number(old)
  scale <- rlang::arg_match(scale)
  if (scale == "auto") {
    vals <- c(new, old)
    vals <- vals[!is.na(vals)]
    scale <- if (length(vals) > 0 && all(abs(vals) <= 1)) "proportion" else "percent"
  }
  mult <- if (scale == "proportion") 100 else 1
  out <- (new - old) * mult
  if (length(out) == 1 && !quiet && !is.na(out)) {
    pct <- suppressWarnings((new - old) / abs(old) * 100)
    rlang::inform(sprintf(
      "That is a change of %s percentage points (a %s%% %s in the rate itself). Write \"points\", not \"percent\".",
      fmt_num(out, 1), fmt_num(abs(pct), 1), if (pct >= 0) "increase" else "decrease"
    ))
  }
  log_work("pct_point_change", sprintf(
    "Calculated the change in percentage points by subtracting the old rate from the new rate%s.",
    if (length(out) == 1) sprintf(" (%s points)", fmt_num(out, 1)) else ""
  ))
  out
}

#' Compound annual growth rate
#'
#' The steady yearly rate that would take `old` to `new` over `years` years.
#' Use it when you want to say "rents grew about 6% a year" instead of
#' dividing a total change by the number of years, which overstates growth.
#'
#' @param new,old Ending and starting values.
#' @param years Number of years between them.
#'
#' @return The annual growth rate as a percent.
#' @export
#' @examples
#' # Median rent went from $1,050 in 2014 to $1,880 in 2024
#' annual_rate(new = 1880, old = 1050, years = 10)
annual_rate <- function(new, old, years) {
  check_number(new)
  check_number(old)
  check_number(years)
  if (any(years <= 0, na.rm = TRUE)) rlang::abort("`years` must be greater than zero.")
  out <- ((new / old)^(1 / years) - 1) * 100
  log_work("annual_rate", sprintf(
    "Calculated the compound annual growth rate as (new / old)^(1 / years) - 1%s.",
    if (length(out) == 1) sprintf(", which is %s%% a year over %s years", fmt_num(out, 1), years) else ""
  ))
  out
}

#' Index a series to a base period
#'
#' Rescales a series so the base period equals 100. Indexing lets you put
#' things measured in different units on one chart, such as home prices and
#' wages, and read every point as "percent of the base year".
#'
#' @param data A data frame.
#' @param value Column to index.
#' @param time Column holding the time period.
#' @param base The value of `time` to use as the base.
#' @param .by Optional grouping columns, to index each group separately.
#' @param name Name of the new column.
#'
#' @return `data` with a new index column.
#' @export
#' @examples
#' prices <- data.frame(
#'   year = rep(2000:2003, 2),
#'   series = rep(c("home price", "wages"), each = 4),
#'   value = c(150, 165, 180, 210, 40, 41, 42.5, 43)
#' )
#' index_to_base(prices, value, year, base = 2000, .by = series)
index_to_base <- function(data, value, time, base, .by = NULL, name = "index") {
  value_q <- rlang::enquo(value)
  time_q <- rlang::enquo(time)
  by_q <- rlang::enquo(.by)
  out <- dplyr::mutate(
    data,
    !!name := {
      v <- !!value_q
      b <- v[!!time_q == base]
      if (length(b) != 1 || is.na(b)) NA_real_ else v / b * 100
    },
    .by = !!by_q
  )
  if (all(is.na(out[[name]]))) {
    rlang::warn(sprintf("No single value of `%s` found for base period %s.", col_label(value_q), base))
  }
  log_work("index_to_base", sprintf(
    "Indexed %s so that %s = 100%s.", col_label(value_q), base,
    if (rlang::quo_is_null(by_q)) "" else paste0(", separately for each ", by_label(data, by_q))
  ))
  out
}

#' Rolling average
#'
#' A moving average, such as the 7-day average of new cases or shootings.
#' Rolling averages smooth out day-of-week patterns and reporting delays.
#' Sort your data by date before using it.
#'
#' @param x A numeric vector, in time order.
#' @param n Window size. The default, 7, gives a 7-day average for daily data.
#' @param align `"right"` (the default) averages each value with the `n - 1`
#'   before it, the usual choice for "the past 7 days". `"center"` centers the
#'   window on each value.
#'
#' @return A numeric vector the same length as `x`. Positions without a full
#'   window are `NA`.
#' @export
#' @examples
#' daily <- c(5, 7, 3, 9, 12, 4, 6, 8, 10)
#' rolling_avg(daily, n = 7)
#'
#' # In a pipeline
#' # shootings |> dplyr::arrange(date) |> dplyr::mutate(avg_7 = rolling_avg(count))
rolling_avg <- function(x, n = 7, align = c("right", "center")) {
  check_number(x)
  align <- rlang::arg_match(align)
  if (n < 1 || n != round(n)) rlang::abort("`n` must be a whole number of at least 1.")
  out <- as.numeric(stats::filter(x, rep(1 / n, n), sides = if (align == "right") 1 else 2))
  log_work("rolling_avg", sprintf("Calculated a %s %d-period rolling average.",
                                  if (align == "right") "trailing" else "centered", n))
  out
}

#' Year-to-date comparison
#'
#' Compares totals from Jan. 1 through a given date with the same stretch of
#' each earlier year. This is the comparison behind stories such as "homicides
#' are down 18% so far this year", and it avoids the mistake of comparing a
#' partial year with a full one.
#'
#' @param data A data frame with one row per event, or one row per period with
#'   a `value` column.
#' @param date A `Date` (or date-time) column.
#' @param value Optional column to sum. If omitted, rows are counted.
#' @param as_of The cutoff date. Defaults to the latest date in the data. Each
#'   year is cut off on the same month and day.
#' @param years Optional vector of years to keep.
#'
#' @return A tibble with one row per year: `year`, `through` (the cutoff date),
#'   `total`, `change` from the previous year, and `pct_change`.
#' @export
#' @examples
#' set.seed(1)
#' homicides <- data.frame(
#'   date = as.Date("2023-01-01") + sort(sample(0:1050, 400))
#' )
#' ytd_compare(homicides, date)
ytd_compare <- function(data, date, value = NULL, as_of = NULL, years = NULL) {
  date_q <- rlang::enquo(date)
  value_q <- rlang::enquo(value)
  dates <- as.Date(rlang::eval_tidy(date_q, data))
  if (all(is.na(dates))) rlang::abort("`date` has no valid dates.")
  as_of <- as.Date(as_of %||% max(dates, na.rm = TRUE))
  vals <- if (rlang::quo_is_null(value_q)) rep(1, length(dates)) else rlang::eval_tidy(value_q, data)
  md <- as.integer(format(dates, "%m%d"))
  cutoff <- as.integer(format(as_of, "%m%d"))
  yr <- as.integer(format(dates, "%Y"))
  keep <- !is.na(dates) & md <= cutoff & dates <= as_of
  if (!is.null(years)) keep <- keep & yr %in% years
  tab <- tibble::tibble(year = yr[keep], v = vals[keep])
  out <- dplyr::summarise(tab, total = sum(.data$v, na.rm = TRUE), .by = "year")
  out <- dplyr::arrange(out, .data$year)
  out <- dplyr::mutate(
    out,
    through = as.Date(sprintf("%d-%s", .data$year, format(as_of, "%m-%d")), optional = TRUE),
    change = .data$total - dplyr::lag(.data$total),
    pct_change = (.data$total - dplyr::lag(.data$total)) / abs(dplyr::lag(.data$total)) * 100
  )
  out <- dplyr::relocate(out, "through", .after = "year")
  # Feb. 29 cutoff in a non-leap year: use Feb. 28
  bad <- is.na(out$through)
  if (any(bad)) out$through[bad] <- as.Date(sprintf("%d-02-28", out$year[bad]))
  log_work("ytd_compare", sprintf(
    "Compared %s from Jan. 1 through %s with the same period in each earlier year.",
    if (rlang::quo_is_null(value_q)) "the number of records" else paste("the total of", col_label(value_q)),
    ap_date(as_of, year = "never")
  ))
  out
}

#' Change between two periods for every group
#'
#' Builds the table behind stories such as "which counties lost the most
#' people": one row per group with the old value, new value, change and
#' percent change, sorted by the size of the change.
#'
#' @param data A data frame in long format, with one row per group and period.
#' @param group Column identifying the groups.
#' @param time Column holding the period.
#' @param value Column with the values to compare.
#' @param from,to The two periods to compare.
#' @param sort `"change"` sorts by the change, largest first. `"pct_change"`
#'   sorts by the percent change. `"none"` keeps the original order.
#'
#' @return A tibble with the group column, `old`, `new`, `change` and
#'   `pct_change`. Groups missing either period get `NA`.
#' @export
#' @examples
#' pop <- data.frame(
#'   county = rep(c("Adams", "Baker", "Clark"), each = 2),
#'   year = rep(c(2010, 2020), 3),
#'   population = c(12000, 11100, 45000, 51000, 8000, 7900)
#' )
#' change_table(pop, county, year, population, from = 2010, to = 2020)
change_table <- function(data, group, time, value, from, to,
                         sort = c("change", "pct_change", "none")) {
  sort <- rlang::arg_match(sort)
  time_q <- rlang::enquo(time)
  value_q <- rlang::enquo(value)
  group_q <- rlang::enquo(group)
  pick_sum <- function(v, t, period) {
    hit <- !is.na(t) & t == period
    if (!any(hit)) NA_real_ else sum(v[hit], na.rm = TRUE)
  }
  out <- dplyr::summarise(
    data,
    old = pick_sum(!!value_q, !!time_q, from),
    new = pick_sum(!!value_q, !!time_q, to),
    .by = !!group_q
  )
  out <- dplyr::mutate(out,
    change = .data$new - .data$old,
    pct_change = ifelse(.data$old == 0, NA_real_, .data$change / abs(.data$old) * 100)
  )
  if (sort == "change") out <- dplyr::arrange(out, dplyr::desc(.data$change))
  if (sort == "pct_change") out <- dplyr::arrange(out, dplyr::desc(.data$pct_change))
  log_work("change_table", sprintf(
    "Compared %s in %s with %s for each %s, calculating the change and percent change.",
    col_label(value_q), from, to, by_label(data, group_q)
  ))
  out
}
