#' Flag outliers
#'
#' Marks values that are unusually high or low, the starting point for stories
#' about a hospital that bills far more than its peers or an officer with far
#' more complaints. An outlier is a question to report out, not a finding.
#'
#' Methods:
#' * `"iqr"`: outside 1.5 times the interquartile range beyond the first or
#'   third quartile (Tukey's fences). `threshold` sets the multiplier.
#' * `"zscore"`: more than `threshold` standard deviations from the mean
#'   (default 3). Sensitive to the outliers themselves.
#' * `"mad"`: more than `threshold` median absolute deviations from the median
#'   (default 3.5). A robust choice for skewed data.
#'
#' @param data A data frame.
#' @param value Column to check.
#' @param method `"iqr"`, `"zscore"` or `"mad"`.
#' @param threshold Cutoff for the chosen method. Defaults to 1.5, 3 and 3.5.
#' @param .by Optional grouping columns, to judge each value against its own
#'   group.
#'
#' @return `data` with `outlier_score` and a logical `is_outlier` column.
#' @export
#' @examples
#' charges <- data.frame(
#'   hospital = LETTERS[1:10],
#'   avg_charge = c(21, 23, 19, 25, 22, 24, 20, 61, 23, 22) * 1000
#' )
#' find_outliers(charges, avg_charge)
find_outliers <- function(data, value, method = c("iqr", "zscore", "mad"),
                          threshold = NULL, .by = NULL) {
  method <- rlang::arg_match(method)
  threshold <- threshold %||% switch(method, iqr = 1.5, zscore = 3, mad = 3.5)
  value_q <- rlang::enquo(value)
  by_q <- rlang::enquo(.by)
  score_fun <- switch(method,
    iqr = function(v) {
      q <- stats::quantile(v, c(0.25, 0.75), na.rm = TRUE, names = FALSE)
      iqr <- q[2] - q[1]
      ifelse(v < q[1], (q[1] - v) / iqr, ifelse(v > q[2], (v - q[2]) / iqr, 0))
    },
    zscore = function(v) abs(v - mean(v, na.rm = TRUE)) / stats::sd(v, na.rm = TRUE),
    mad = function(v) abs(v - stats::median(v, na.rm = TRUE)) / stats::mad(v, na.rm = TRUE)
  )
  out <- dplyr::mutate(data, outlier_score = score_fun(!!value_q), .by = !!by_q)
  out <- dplyr::mutate(out, is_outlier = .data$outlier_score > threshold)
  n_out <- sum(out$is_outlier, na.rm = TRUE)
  rlang::inform(sprintf("%d of %d values of %s flagged as outliers (%s method).",
                        n_out, nrow(out), col_label(value_q), method))
  log_work("find_outliers", sprintf("Flagged %d unusual values of %s using the %s method with a cutoff of %s.",
                                    n_out, col_label(value_q), switch(method,
                                      iqr = "interquartile range", zscore = "z-score",
                                      mad = "median absolute deviation"), threshold))
  out
}

#' Detect sudden spikes in a series
#'
#' Flags periods where a value jumps well above its recent baseline, such as
#' one month when an officer's overtime tripled. The baseline is the median of
#' the previous `window` periods.
#'
#' @param data A data frame.
#' @param value Column with the values.
#' @param time Column with the period, used for sorting.
#' @param threshold How many times the baseline counts as a spike. Defaults to
#'   2, meaning double.
#' @param window How many earlier periods form the baseline.
#' @param .by Optional grouping columns, such as an employee ID.
#'
#' @return `data`, sorted by `time` within groups, with `baseline`,
#'   `spike_ratio` and logical `is_spike` columns.
#' @export
#' @examples
#' overtime <- data.frame(
#'   month = 1:12,
#'   hours = c(20, 22, 19, 21, 24, 66, 23, 20, 22, 21, 25, 22)
#' )
#' spike_detect(overtime, hours, month)
spike_detect <- function(data, value, time, threshold = 2, window = 3, .by = NULL) {
  value_q <- rlang::enquo(value)
  time_q <- rlang::enquo(time)
  by_q <- rlang::enquo(.by)
  prior_median <- function(v) {
    vapply(seq_along(v), function(i) {
      if (i <= window) return(NA_real_)
      stats::median(v[(i - window):(i - 1)], na.rm = TRUE)
    }, numeric(1))
  }
  out <- dplyr::arrange(data, !!time_q)
  out <- dplyr::mutate(out, baseline = prior_median(!!value_q), .by = !!by_q)
  out <- dplyr::mutate(out,
    spike_ratio = (!!value_q) / .data$baseline,
    is_spike = !is.na(.data$spike_ratio) & .data$spike_ratio >= threshold
  )
  log_work("spike_detect", sprintf(
    "Flagged %d periods where %s was at least %s times the median of the previous %d periods.",
    sum(out$is_spike), col_label(value_q), threshold, window
  ))
  out
}

#' Mean or median?
#'
#' Compares the mean and median and recommends which to report. When a few
#' very large values pull the mean up, such as a handful of mansions in a list
#' of home sales, the median better describes a typical value.
#'
#' @param x A numeric vector.
#' @param tolerance How far apart, as a share of the median, the two can be
#'   before the median is recommended. Defaults to 0.1 (10%).
#'
#' @return A one-row tibble with `mean`, `median`, `pct_gap` and
#'   `recommended`. The recommendation is printed as a message.
#' @export
#' @examples
#' sales <- c(210, 225, 240, 260, 255, 230, 2900, 245) * 1000
#' mean_or_median(sales)
mean_or_median <- function(x, tolerance = 0.1) {
  check_number(x)
  m <- mean(x, na.rm = TRUE)
  md <- stats::median(x, na.rm = TRUE)
  gap <- (m - md) / abs(md)
  rec <- if (is.na(gap) || abs(gap) <= tolerance) "either" else "median"
  msg <- if (rec == "median") {
    sprintf("The mean (%s) is %s%% %s than the median (%s), so a few extreme values are pulling it. Report the median.",
            fmt_num(m, 2), fmt_num(abs(gap) * 100, 0), if (gap > 0) "higher" else "lower", fmt_num(md, 2))
  } else {
    sprintf("The mean (%s) and median (%s) are close, so either describes a typical value.",
            fmt_num(m, 2), fmt_num(md, 2))
  }
  rlang::inform(msg)
  log_work("mean_or_median", sprintf("Compared the mean (%s) and median (%s) and recommended %s.",
                                     fmt_num(m, 2), fmt_num(md, 2),
                                     if (rec == "median") "the median" else "either"))
  tibble::tibble(mean = m, median = md, pct_gap = gap * 100, recommended = rec)
}
