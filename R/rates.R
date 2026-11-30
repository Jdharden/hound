#' Rate per capita
#'
#' Turns counts into rates, such as overdose deaths per 100,000 residents, so
#' places of different sizes can be compared fairly.
#'
#' Without `.by`, a rate is calculated for every row. With `.by`, counts and
#' populations are summed within each group first, which is the right way to
#' combine places. Averaging rates would treat a town of 500 like a city of
#' 500,000.
#'
#' @param data A data frame.
#' @param count Column with the number of events.
#' @param population Column with the population (the denominator).
#' @param per Rate base. The default, 100,000, is standard for crime and
#'   health data. Use 1,000 for births or school data.
#' @param .by Optional grouping columns. Rows are summed within groups.
#' @param name Name of the new rate column.
#'
#' @return With `.by`, one row per group with summed `count` and `population`
#'   columns plus the rate. Otherwise `data` with a rate column added.
#' @seealso [small_n_flag()] to mark rates built on too few events.
#' @export
#' @examples
#' overdoses <- data.frame(
#'   county = c("Adams", "Baker", "Clark"),
#'   deaths = c(14, 120, 3),
#'   population = c(52000, 410000, 6100)
#' )
#' rate_per(overdoses, deaths, population)
rate_per <- function(data, count, population, per = 100000, .by = NULL, name = "rate") {
  count_q <- rlang::enquo(count)
  pop_q <- rlang::enquo(population)
  by_q <- rlang::enquo(.by)
  if (rlang::quo_is_null(by_q)) {
    out <- dplyr::mutate(data, !!name := (!!count_q) / (!!pop_q) * per)
  } else {
    out <- dplyr::summarise(
      data,
      !!col_label(count_q) := sum(!!count_q, na.rm = TRUE),
      !!col_label(pop_q) := sum(!!pop_q, na.rm = TRUE),
      .by = !!by_q
    )
    out <- dplyr::mutate(out, !!name := .data[[col_label(count_q)]] / .data[[col_label(pop_q)]] * per)
  }
  if (any(out[[name]] == Inf, na.rm = TRUE)) {
    rlang::warn("Some populations are zero, which produced infinite rates.")
  }
  log_work("rate_per", sprintf(
    "Calculated %s per %s %s by dividing %s by %s%s.",
    col_label(count_q), fmt_num(per, 0), col_label(pop_q), col_label(count_q), col_label(pop_q),
    if (rlang::quo_is_null(by_q)) "" else paste0(", after summing both within each ", by_label(data, by_q))
  ))
  out
}

#' Flag rates built on small numbers
#'
#' A county with 3 deaths and 6,000 residents has a higher rate than a county
#' with 120 deaths and 410,000 residents, but that rate could swing wildly with
#' one more or one fewer death. The National Center for Health Statistics
#' treats rates based on fewer than 20 events as unreliable. This function
#' marks those rows so you can footnote, combine or drop them.
#'
#' @param data A data frame.
#' @param count Column with the number of events behind each rate.
#' @param min_n Smallest count considered reliable. Defaults to 20.
#' @param name Name of the new logical column.
#'
#' @return `data` with a logical column that is `TRUE` for small counts.
#' @export
#' @examples
#' overdoses <- data.frame(
#'   county = c("Adams", "Baker", "Clark"),
#'   deaths = c(14, 120, 3),
#'   population = c(52000, 410000, 6100)
#' )
#' overdoses |>
#'   rate_per(deaths, population) |>
#'   small_n_flag(deaths)
small_n_flag <- function(data, count, min_n = 20, name = "small_n") {
  count_q <- rlang::enquo(count)
  out <- dplyr::mutate(data, !!name := (!!count_q) < min_n)
  n_small <- sum(out[[name]], na.rm = TRUE)
  if (n_small > 0) {
    rlang::inform(sprintf(
      "%d of %d rows have fewer than %d %s. Rates for those rows may be unreliable.",
      n_small, nrow(out), min_n, col_label(count_q)
    ))
  }
  log_work("small_n_flag", sprintf(
    "Flagged %d rows with fewer than %d %s as too small for a reliable rate.",
    n_small, min_n, col_label(count_q)
  ))
  out
}

#' Rate ratio
#'
#' How many times higher one group's rate is than another's, with a
#' confidence interval. This is the calculation behind "Black drivers were
#' searched at 2.3 times the rate of white drivers".
#'
#' The confidence interval uses the standard log method for a ratio of two
#' proportions. If the interval includes 1, the difference may be due to
#' chance.
#'
#' @param x_count,x_pop Events and population for the group of interest.
#' @param y_count,y_pop Events and population for the comparison group.
#' @param conf_level Confidence level for the interval.
#'
#' @return A tibble with `x_rate`, `y_rate`, `ratio`, `lower` and `upper`.
#' @seealso [say_ratio()] to put the ratio in words.
#' @export
#' @examples
#' # 1,200 searches of 40,000 stops vs. 900 searches of 70,000 stops
#' rate_ratio(1200, 40000, 900, 70000)
rate_ratio <- function(x_count, x_pop, y_count, y_pop, conf_level = 0.95) {
  for (v in list(x_count, x_pop, y_count, y_pop)) check_number(v)
  x_rate <- x_count / x_pop
  y_rate <- y_count / y_pop
  ratio <- x_rate / y_rate
  se <- sqrt(1 / x_count - 1 / x_pop + 1 / y_count - 1 / y_pop)
  z <- stats::qnorm(1 - (1 - conf_level) / 2)
  out <- tibble::tibble(
    x_rate = x_rate,
    y_rate = y_rate,
    ratio = ratio,
    lower = exp(log(ratio) - z * se),
    upper = exp(log(ratio) + z * se)
  )
  log_work("rate_ratio", sprintf(
    "Divided one group's rate by the other's to get a rate ratio%s, with a %s%% confidence interval.",
    if (length(ratio) == 1) sprintf(" of %s", fmt_num(ratio, 2)) else "", conf_level * 100
  ))
  out
}

#' Relative risk (outcome-based comparison)
#'
#' Kept for compatibility with earlier versions of hound. It compares the rate
#' of an outcome in group A with group B, prints a sentence and returns the
#' ratio. New code should use [rate_ratio()], which also returns a confidence
#' interval.
#'
#' @param x_impacted,x_pop Outcomes and population for group A.
#' @param y_impacted,y_pop Outcomes and population for group B.
#' @param quiet Suppress the printed sentence?
#'
#' @return The ratio of the two rates, invisibly.
#' @export
#' @examples
#' relative_risk(30, 1000, 20, 1000)
relative_risk <- function(x_impacted, x_pop, y_impacted, y_pop, quiet = FALSE) {
  risk <- (x_impacted / x_pop) / (y_impacted / y_pop)
  log_work("relative_risk", sprintf(
    "Divided group A's rate by group B's rate, giving a ratio of %s.", fmt_num(risk, 2)
  ))
  if (!quiet && length(risk) == 1 && !is.na(risk)) {
    cat(sprintf("The outcome based analysis shows that group A's rate is %s group B's rate.\n",
                say_ratio(risk)))
  }
  invisible(risk)
}

#' Share of a total
#'
#' Each row's percent of the total, overall or within groups, such as each
#' department's share of the city budget.
#'
#' @param data A data frame.
#' @param value Column to take shares of.
#' @param .by Optional grouping columns. Shares then add to 100 within each
#'   group.
#' @param name Name of the new column.
#'
#' @return `data` with a share column, in percent.
#' @export
#' @examples
#' budget <- data.frame(
#'   dept = c("Police", "Fire", "Parks", "Libraries"),
#'   dollars = c(310, 140, 45, 25)
#' )
#' share_of(budget, dollars)
share_of <- function(data, value, .by = NULL, name = "share") {
  value_q <- rlang::enquo(value)
  by_q <- rlang::enquo(.by)
  out <- dplyr::mutate(
    data,
    !!name := (!!value_q) / sum(!!value_q, na.rm = TRUE) * 100,
    .by = !!by_q
  )
  log_work("share_of", sprintf(
    "Calculated each row's share of the total %s%s.", col_label(value_q),
    if (rlang::quo_is_null(by_q)) "" else paste0(" within each ", by_label(data, by_q))
  ))
  out
}
