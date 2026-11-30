#' Consumer Price Index (CPI-U), annual averages
#'
#' Annual averages of the Consumer Price Index for All Urban Consumers, U.S.
#' city average, all items, not seasonally adjusted (BLS series CUUR0000SA0),
#' with 1982-84 = 100. This is the index most newsrooms use to adjust dollars
#' for inflation.
#'
#' Values are averages of the monthly index, rounded to three decimals.
#' BLS did not collect October 2025 data because of the federal government
#' shutdown, so the 2025 value averages the 11 published months. Use
#' [fetch_cpi()] for a newer table.
#'
#' @format A tibble with columns:
#' \describe{
#'   \item{year}{Calendar year.}
#'   \item{cpi}{Annual average CPI-U.}
#'   \item{months}{Number of monthly values in the average.}
#' }
#' @source U.S. Bureau of Labor Statistics, via the
#'   <https://github.com/datasets/cpi-us> mirror of series CUUR0000SA0.
"cpi_u"

#' Adjust dollars for inflation
#'
#' Converts dollar amounts from one year into another year's dollars using the
#' CPI-U, so you can say "the 1968 minimum wage of $1.60 is worth about $14
#' today". Uses the bundled [cpi_u] table unless you supply your own.
#'
#' @param amount Dollar amounts.
#' @param from_year Year (or years) the amounts are in.
#' @param to_year Year to convert to. Defaults to the latest full year in
#'   `cpi` (2025 in the bundled table, which counts as full even though it
#'   has only 11 months because of the 2025 shutdown).
#' @param cpi A data frame with `year` and `cpi` columns, such as [cpi_u] or the
#'   output of [fetch_cpi()].
#'
#' @return Numeric vector of adjusted amounts.
#' @export
#' @examples
#' # Federal minimum wage in 1968, in 2024 dollars
#' adjust_inflation(1.60, from_year = 1968, to_year = 2024)
#'
#' # A column of salaries from different years
#' adjust_inflation(c(40000, 52000), from_year = c(2005, 2015), to_year = 2024)
adjust_inflation <- function(amount, from_year, to_year = NULL, cpi = hound::cpi_u) {
  check_number(amount)
  if (!all(c("year", "cpi") %in% names(cpi))) {
    rlang::abort("`cpi` must have `year` and `cpi` columns.")
  }
  if (is.null(to_year)) {
    full <- if ("months" %in% names(cpi)) cpi$year[cpi$months >= 11] else cpi$year
    to_year <- max(full)
  }
  from_cpi <- cpi$cpi[match(from_year, cpi$year)]
  to_cpi <- cpi$cpi[match(to_year, cpi$year)]
  missing <- unique(c(from_year[is.na(from_cpi)], to_year[is.na(to_cpi)]))
  if (length(missing) > 0) {
    rlang::warn(sprintf("No CPI value for %s; returning NA.", paste(missing, collapse = ", ")))
  }
  out <- amount * to_cpi / from_cpi
  log_work("adjust_inflation", sprintf(
    "Adjusted dollars from %s to %s dollars using the annual average CPI-U (all items, U.S. city average) from the Bureau of Labor Statistics.",
    paste(unique(from_year), collapse = ", "), paste(unique(to_year), collapse = ", ")
  ))
  out
}

#' Download a fresh CPI-U table
#'
#' Downloads monthly CPI-U values and returns annual averages in the format
#' [adjust_inflation()] expects. Use it when the bundled [cpi_u] table is out
#' of date.
#'
#' @param url Location of a CSV with `Date` and `Index` columns of monthly
#'   CPI-U values. The default is the datasets/cpi-us mirror of BLS series
#'   CUUR0000SA0.
#' @param complete_only Keep only years with all 12 months?
#'
#' @return A tibble with `year`, `cpi` and `months`.
#' @export
#' @examples
#' \dontrun{
#' cpi <- fetch_cpi()
#' adjust_inflation(100, 2000, 2025, cpi = cpi)
#' }
fetch_cpi <- function(url = "https://raw.githubusercontent.com/datasets/cpi-us/main/data/cpiai.csv",
                      complete_only = FALSE) {
  raw <- utils::read.csv(url, stringsAsFactors = FALSE)
  cpi_annual(raw, complete_only = complete_only)
}

cpi_annual <- function(raw, complete_only = FALSE) {
  if (!all(c("Date", "Index") %in% names(raw))) {
    rlang::abort("The CPI file must have `Date` and `Index` columns.")
  }
  raw$year <- as.integer(substr(raw$Date, 1, 4))
  out <- dplyr::summarise(
    tibble::as_tibble(raw),
    cpi = round(mean(.data$Index, na.rm = TRUE), 3),
    months = sum(!is.na(.data$Index)),
    .by = "year"
  )
  if (complete_only) out <- out[out$months == 12, ]
  dplyr::arrange(out, .data$year)
}
