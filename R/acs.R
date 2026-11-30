#' Is the difference between two ACS estimates real?
#'
#' American Community Survey numbers are estimates with margins of error.
#' Before writing that poverty rose, or that one county's income is higher
#' than another's, check that the difference is statistically significant.
#' This follows the Census Bureau's method: convert each margin of error to a
#' standard error, then test the difference.
#'
#' @param est1,moe1 First estimate and its margin of error.
#' @param est2,moe2 Second estimate and its margin of error.
#' @param conf_level Confidence level of the test. ACS margins of error are
#'   published at 90%, which is also the Census Bureau's standard for
#'   comparisons.
#' @param moe_level Confidence level the margins of error were published at.
#'
#' @return A tibble with `difference`, `moe_difference` (at `conf_level`),
#'   `z` and logical `significant`.
#' @seealso `tidycensus::moe_sum()` and `tidycensus::moe_prop()` for
#'   combining margins of error.
#' @export
#' @examples
#' # Poverty rate: 14.2% +/- 1.1 in 2019 vs. 15.0% +/- 1.3 in 2023
#' acs_compare(15.0, 1.3, 14.2, 1.1)
acs_compare <- function(est1, moe1, est2, moe2, conf_level = 0.90, moe_level = 0.90) {
  for (v in list(est1, moe1, est2, moe2)) check_number(v)
  z_moe <- stats::qnorm(1 - (1 - moe_level) / 2)
  z_test <- stats::qnorm(1 - (1 - conf_level) / 2)
  se_diff <- sqrt((moe1 / z_moe)^2 + (moe2 / z_moe)^2)
  diff <- est1 - est2
  z <- diff / se_diff
  out <- tibble::tibble(
    difference = diff,
    moe_difference = se_diff * z_test,
    z = z,
    significant = abs(z) > z_test
  )
  log_work("acs_compare", sprintf(
    "Tested whether the difference between ACS estimates is statistically significant at the %s%% confidence level, using the Census Bureau's method.",
    conf_level * 100
  ))
  out
}
