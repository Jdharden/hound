ordinal_suffix <- function(n) {
  suffix <- ifelse(n %% 100 %in% 11:13, "th",
            ifelse(n %% 10 == 1, "st",
            ifelse(n %% 10 == 2, "nd",
            ifelse(n %% 10 == 3, "rd", "th"))))
  paste0(n, suffix)
}

#' Rank with ties shown
#'
#' Ranks values the way you'd write them in a story: ties share the higher
#' rank ("tied for 3rd") and the next rank is skipped, as in sports standings.
#'
#' @param x A numeric vector.
#' @param desc Rank the largest value first? Defaults to `TRUE`.
#' @param label Return text labels such as `"tied for 3rd"`? If `FALSE`,
#'   returns integer ranks.
#'
#' @return A character vector of labels, or an integer vector of ranks.
#' @seealso [say_rank()] for AP-style phrases such as "third-highest".
#' @export
#' @examples
#' pay <- c(TX = 61000, CA = 95000, NY = 92000, FL = 61000, MS = 53000)
#' rank_with_ties(pay)
#' rank_with_ties(pay, label = FALSE)
rank_with_ties <- function(x, desc = TRUE, label = TRUE) {
  check_number(x)
  r <- rank(if (desc) -x else x, ties.method = "min", na.last = "keep")
  r <- as.integer(r)
  if (!label) return(stats::setNames(r, names(x)))
  tied <- r %in% r[duplicated(r) & !is.na(r)]
  out <- ifelse(is.na(r), NA_character_,
                paste0(ifelse(tied, "tied for ", ""), ordinal_suffix(r)))
  stats::setNames(out, names(x))
}

#' How much of the total do the top N account for?
#'
#' Totals `value` by `group`, keeps the top `n` groups and reports their share
#' of the grand total, as in "10 landlords filed 40% of all evictions".
#'
#' @param data A data frame.
#' @param value Column to total.
#' @param group Column identifying who or what is being ranked.
#' @param n How many top groups to keep.
#'
#' @return A tibble of the top `n` groups with `total`, `share` and
#'   `cumulative_share` (percent of the grand total). A sentence summarizing
#'   the top `n` is printed as a message.
#' @export
#' @examples
#' evictions <- data.frame(
#'   landlord = c("A", "B", "C", "D", "E", "F", "G", "H"),
#'   filings = c(410, 220, 90, 40, 30, 20, 10, 5)
#' )
#' top_n_share(evictions, filings, landlord, n = 2)
top_n_share <- function(data, value, group, n = 10) {
  value_q <- rlang::enquo(value)
  group_q <- rlang::enquo(group)
  totals <- dplyr::summarise(dplyr::ungroup(data), total = sum(!!value_q, na.rm = TRUE), .by = !!group_q)
  totals <- dplyr::arrange(totals, dplyr::desc(.data$total))
  grand <- sum(totals$total)
  totals <- dplyr::mutate(totals,
    share = .data$total / grand * 100,
    cumulative_share = cumsum(.data$share)
  )
  out <- utils::head(totals, n)
  top_share <- if (nrow(out)) max(out$cumulative_share) else 0
  rlang::inform(sprintf("The top %d of %s accounted for %s of all %s.",
                        nrow(out), fmt_num(nrow(totals), 0), say_percent(top_share), col_label(value_q)))
  log_work("top_n_share", sprintf("Totaled %s by %s and found the top %d accounted for %s%% of the total.",
                                  col_label(value_q), col_label(group_q), nrow(out), fmt_num(top_share, 1)))
  out
}

#' Is this a record? Highest or lowest since when?
#'
#' Checks a value against the history of a series to support phrases such as
#' "the most rain since 1998" or "a record low". By default it checks the
#' latest period.
#'
#' @param data A data frame.
#' @param value Column with the values.
#' @param time Column with the period.
#' @param at The period to check. Defaults to the latest.
#'
#' @return A one-row tibble with `time`, `value`, `rank_high` (1 = highest on
#'   record), `record_high`, `record_low`, `highest_since` (the most recent
#'   earlier period with a value at least as high, or `NA` if none) and
#'   `lowest_since`.
#' @export
#' @examples
#' rain <- data.frame(year = 1995:2024,
#'                    inches = c(38, 41, 36, 52, 40, 39, 37, 44, 35, 42,
#'                               39, 38, 41, 40, 36, 43, 37, 38, 45, 40,
#'                               39, 42, 38, 41, 37, 40, 39, 43, 38, 50))
#' record_check(rain, inches, year)
record_check <- function(data, value, time, at = NULL) {
  value_q <- rlang::enquo(value)
  time_q <- rlang::enquo(time)
  v <- rlang::eval_tidy(value_q, data)
  t <- rlang::eval_tidy(time_q, data)
  ord <- order(t)
  v <- v[ord]
  t <- t[ord]
  at <- at %||% max(t, na.rm = TRUE)
  i <- which(t == at)
  if (length(i) != 1) rlang::abort("`at` must match exactly one period in `time`.")
  current <- v[i]
  before_v <- v[seq_len(i - 1)]
  before_t <- t[seq_len(i - 1)]
  hi <- which(before_v >= current)
  lo <- which(before_v <= current)
  out <- tibble::tibble(
    time = at,
    value = current,
    rank_high = as.integer(sum(v > current, na.rm = TRUE) + 1),
    record_high = all(v[-i] < current, na.rm = TRUE),
    record_low = all(v[-i] > current, na.rm = TRUE),
    highest_since = if (length(hi)) before_t[max(hi)] else before_t[NA_integer_],
    lowest_since = if (length(lo)) before_t[max(lo)] else before_t[NA_integer_]
  )
  log_work("record_check", sprintf(
    "Compared %s in %s with every other period in the data (%s to %s).",
    col_label(value_q), at, min(t, na.rm = TRUE), max(t, na.rm = TRUE)
  ))
  out
}

#' Compare each row with a benchmark
#'
#' Compares every value with a benchmark such as the state average, and adds
#' the difference, the ratio ("1.5 times the state average") and the percent
#' difference.
#'
#' @param data A data frame.
#' @param value Column to compare.
#' @param benchmark A number, or a function applied to `value` such as `mean`
#'   or `median`. Defaults to `mean`. Missing values are dropped before the
#'   function is applied.
#' @param .by Optional grouping columns, to use a benchmark within each group.
#'
#' @return `data` with `benchmark`, `diff`, `ratio` and `pct_diff` columns.
#' @export
#' @examples
#' spending <- data.frame(district = c("North", "South", "East", "West"),
#'                        per_pupil = c(14200, 9800, 11000, 10400))
#' vs_benchmark(spending, per_pupil, benchmark = median)
vs_benchmark <- function(data, value, benchmark = mean, .by = NULL) {
  value_q <- rlang::enquo(value)
  by_q <- rlang::enquo(.by)
  bench_fun <- if (is.function(benchmark)) {
    function(v) benchmark(v[!is.na(v)])
  } else {
    check_number(benchmark)
    function(v) benchmark
  }
  out <- dplyr::mutate(
    data,
    benchmark = bench_fun(!!value_q),
    diff = (!!value_q) - .data$benchmark,
    ratio = (!!value_q) / .data$benchmark,
    pct_diff = .data$diff / abs(.data$benchmark) * 100,
    .by = !!by_q
  )
  log_work("vs_benchmark", sprintf("Compared each value of %s with %s.", col_label(value_q),
                                   if (is.function(benchmark)) "a benchmark calculated from the data" else
                                     paste("a benchmark of", fmt_num(benchmark, 2))))
  out
}
