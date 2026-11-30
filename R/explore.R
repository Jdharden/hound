#' Count how often each value appears
#'
#' A quick frequency table: how many rows have each value of one or more
#' columns, with each value's share of all rows, sorted from most to least
#' common. Use it to spot typos, unexpected categories and missing values.
#'
#' @param data A data frame.
#' @param ... Columns to count by, as bare names (`sniff(df, agency)`) or
#'   strings (`sniff(df, "agency")`).
#'
#' @return A tibble with the counted columns, `n` and `pct`.
#' @export
#' @examples
#' complaints <- data.frame(agency = c("Police", "police", "Fire", "Police", NA))
#' sniff(complaints, agency)
sniff <- function(data, ...) {
  out <- dplyr::count(dplyr::ungroup(data), dplyr::pick(...), sort = TRUE)
  out <- dplyr::mutate(out, pct = .data$n / sum(.data$n) * 100)
  log_work("sniff", sprintf("Counted rows by %s.", paste(setdiff(names(out), c("n", "pct")), collapse = ", ")))
  out
}

#' Sum a column by group
#'
#' Totals a numeric column for each group, sorted from largest to smallest,
#' with each group's share of the overall total.
#'
#' @param data A data frame.
#' @param group Column or columns to group by, as bare names or strings.
#' @param value Column to sum, as a bare name or string.
#'
#' @return A tibble with the group columns, `total` and `pct`.
#' @export
#' @examples
#' contracts <- data.frame(
#'   vendor = c("Acme", "Acme", "Brightline", "Crestview"),
#'   amount = c(120000, 80000, 450000, 30000)
#' )
#' dig(contracts, vendor, amount)
#' dig(contracts, "vendor", "amount")
dig <- function(data, group, value) {
  value_col <- names(tidyselect_cols(data, rlang::enquo(value)))
  if (length(value_col) != 1) rlang::abort("`value` must select exactly one column.")
  out <- dplyr::summarise(
    dplyr::ungroup(data),
    total = sum(.data[[value_col]], na.rm = TRUE),
    .by = {{ group }}
  )
  out <- dplyr::arrange(out, dplyr::desc(.data$total))
  out <- dplyr::mutate(out, pct = .data$total / sum(.data$total) * 100)
  log_work("dig", sprintf("Summed %s by %s.", value_col,
                          paste(setdiff(names(out), c("total", "pct")), collapse = ", ")))
  out
}

#' Profile a dataset
#'
#' A first look at a new dataset: for every column, its type, how many values
#' are missing, how many distinct values it has, its range and its most common
#' values. Run it before you start reporting on a spreadsheet you just got
#' from an agency.
#'
#' @param data A data frame.
#'
#' @return A tibble with one row per column: `column`, `type`, `n_missing`,
#'   `pct_missing`, `n_unique`, `min`, `max` and `top_values`. The number of
#'   rows and columns is printed as a message.
#' @export
#' @examples
#' scent(ggplot2::mpg)
scent <- function(data) {
  data <- dplyr::ungroup(data)
  n <- nrow(data)
  profile_col <- function(x) {
    nonmiss <- x[!is.na(x)]
    rng <- if (length(nonmiss) && (is.numeric(x) || inherits(x, c("Date", "POSIXt")))) {
      as.character(range(nonmiss))
    } else if (length(nonmiss) && is.character(x)) {
      range(nchar(nonmiss))
    } else {
      c(NA, NA)
    }
    top <- if (length(nonmiss)) {
      tab <- sort(table(as.character(nonmiss)), decreasing = TRUE)
      shown <- utils::head(tab, 3)
      paste(sprintf("%s (%d)", names(shown), as.integer(shown)), collapse = ", ")
    } else {
      NA_character_
    }
    tibble::tibble(
      type = class(x)[1],
      n_missing = sum(is.na(x)),
      pct_missing = if (n) sum(is.na(x)) / n * 100 else NA_real_,
      n_unique = length(unique(nonmiss)),
      min = as.character(rng[1]),
      max = as.character(rng[2]),
      top_values = top
    )
  }
  out <- dplyr::bind_rows(lapply(data, profile_col), .id = "column")
  rlang::inform(sprintf("%s rows and %d columns. For text columns, min and max are character lengths.",
                        fmt_num(n, 0), ncol(data)))
  log_work("scent", sprintf("Profiled %s rows and %d columns for missing values, types and ranges.",
                            fmt_num(n, 0), ncol(data)))
  out
}

#' Find duplicate rows
#'
#' Returns the rows that appear more than once, either as exact copies or by a
#' set of key columns such as a contribution ID, along with how many times each
#' appears. Duplicate records double-count money, crimes and people.
#'
#' @param data A data frame.
#' @param ... Optional key columns. If none are given, whole rows are compared.
#'
#' @return The duplicated rows with a `dupe_count` column, sorted so copies
#'   sit together. A message reports how many rows are involved.
#' @export
#' @examples
#' gifts <- data.frame(
#'   id = c(101, 102, 102, 103, 104, 104, 104),
#'   donor = c("Lee", "Diaz", "Diaz", "Park", "Cho", "Cho", "Cho"),
#'   amount = c(250, 1000, 1000, 50, 500, 500, 750)
#' )
#' find_dupes(gifts)
#' find_dupes(gifts, id)
find_dupes <- function(data, ...) {
  data <- dplyr::ungroup(data)
  keys <- if (...length() == 0) names(data) else names(dplyr::select(data, ...))
  out <- dplyr::mutate(data, dupe_count = dplyr::n(), .by = dplyr::all_of(keys))
  out <- dplyr::filter(out, .data$dupe_count > 1)
  out <- dplyr::arrange(out, dplyr::desc(.data$dupe_count), dplyr::across(dplyr::all_of(keys)))
  what <- if (...length() == 0) "whole rows" else paste(keys, collapse = ", ")
  extra <- nrow(out) - nrow(dplyr::distinct(out, dplyr::across(dplyr::all_of(keys))))
  rlang::inform(sprintf("%d rows share duplicate %s (%d extra copies).", nrow(out), what, extra))
  log_work("find_dupes", sprintf("Checked for duplicates by %s and found %d extra copies.", what, extra))
  out
}

#' Check a join before you trust it
#'
#' Joins are where rows silently disappear or multiply. `check_join()` reports
#' how many rows of `x` find a match in `y`, how many don't, which keys in `y`
#' are duplicated (which makes a left join add rows) and how many rows a left
#' join would return.
#'
#' @param x,y Data frames to be joined.
#' @param by A character vector of key columns, as in [dplyr::left_join()].
#'   Use a named vector such as `c("district_id" = "id")` when the names
#'   differ.
#'
#' @return A one-row tibble, invisibly, with `x_rows`, `y_rows`,
#'   `x_matched`, `x_unmatched`, `y_unmatched`, `y_dupe_keys` and
#'   `left_join_rows`. A summary is printed.
#' @export
#' @examples
#' scores <- data.frame(district = c("A", "B", "C", "D"), score = c(81, 77, 90, 68))
#' info <- data.frame(district = c("A", "B", "B", "E"), poverty = c(12, 30, 30, 18))
#' check_join(scores, info, by = "district")
check_join <- function(x, y, by) {
  if (!is.character(by)) rlang::abort("`by` must be a character vector of column names.")
  x_by <- if (is.null(names(by))) by else ifelse(names(by) == "", by, names(by))
  y_by <- unname(by)
  by_spec <- stats::setNames(y_by, x_by)
  x <- dplyr::ungroup(x)
  y <- dplyr::ungroup(y)
  matched <- nrow(dplyr::semi_join(x, y, by = by_spec))
  y_unmatched <- nrow(dplyr::anti_join(y, x, by = stats::setNames(x_by, y_by)))
  y_dupes <- dplyr::filter(dplyr::count(y, dplyr::across(dplyr::all_of(y_by))), .data$n > 1)
  joined <- nrow(dplyr::left_join(x, y, by = by_spec, relationship = "many-to-many"))
  out <- tibble::tibble(
    x_rows = nrow(x), y_rows = nrow(y),
    x_matched = matched, x_unmatched = nrow(x) - matched,
    y_unmatched = y_unmatched, y_dupe_keys = nrow(y_dupes),
    left_join_rows = joined
  )
  lines <- c(
    sprintf("x has %s rows; %s (%s%%) match y and %s do not.",
            fmt_num(nrow(x), 0), fmt_num(matched, 0),
            fmt_num(if (nrow(x)) matched / nrow(x) * 100 else 0, 1), fmt_num(nrow(x) - matched, 0)),
    sprintf("y has %s rows; %s have no match in x.", fmt_num(nrow(y), 0), fmt_num(y_unmatched, 0)),
    if (nrow(y_dupes) > 0) {
      sprintf("Warning: %d key values appear more than once in y, so a left join returns %s rows instead of %s.",
              nrow(y_dupes), fmt_num(joined, 0), fmt_num(nrow(x), 0))
    } else {
      "Keys in y are unique, so a left join keeps the same number of rows as x."
    }
  )
  cat(paste(lines, collapse = "\n"), "\n", sep = "")
  log_work("check_join", sprintf(
    "Checked the join on %s: %s of %s rows matched and %d keys were duplicated in the second table.",
    paste(x_by, collapse = ", "), fmt_num(matched, 0), fmt_num(nrow(x), 0), nrow(y_dupes)
  ))
  invisible(out)
}

#' Check that the parts add up to the total
#'
#' Compares the sum of a column with a reported total, such as precinct votes
#' against a county's certified total or line items against a budget's bottom
#' line.
#'
#' @param data A data frame.
#' @param value Column with the parts.
#' @param total Either a single number or a column holding the reported total
#'   (the first value in each group is used).
#' @param .by Optional grouping columns, to check each group's total.
#' @param tolerance Largest difference to accept as a match, for rounding.
#'
#' @return A tibble with `sum_of_parts`, `reported_total`, `difference` and
#'   `matches`.
#' @export
#' @examples
#' precincts <- data.frame(
#'   county = c("Adams", "Adams", "Baker", "Baker"),
#'   votes = c(1200, 860, 4300, 3900),
#'   county_total = c(2060, 2060, 8250, 8250)
#' )
#' check_totals(precincts, votes, county_total, .by = county)
check_totals <- function(data, value, total, .by = NULL, tolerance = 0) {
  value_q <- rlang::enquo(value)
  total_q <- rlang::enquo(total)
  by_q <- rlang::enquo(.by)
  out <- dplyr::summarise(
    dplyr::ungroup(data),
    sum_of_parts = sum(!!value_q, na.rm = TRUE),
    reported_total = dplyr::first(!!total_q),
    .by = !!by_q
  )
  out <- dplyr::mutate(out,
    difference = .data$sum_of_parts - .data$reported_total,
    matches = abs(.data$difference) <= tolerance
  )
  bad <- sum(!out$matches, na.rm = TRUE)
  if (bad > 0) rlang::inform(sprintf("%d of %d totals do not match.", bad, nrow(out)))
  log_work("check_totals", sprintf("Checked that %s adds up to the reported total; %d of %d totals did not match.",
                                   col_label(value_q), bad, nrow(out)))
  out
}
