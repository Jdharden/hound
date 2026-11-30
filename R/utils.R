# Internal helpers ---------------------------------------------------------

check_number <- function(x, arg = rlang::caller_arg(x)) {
  if (!is.numeric(x)) {
    rlang::abort(sprintf("`%s` must be numeric, not %s.", arg, class(x)[1]))
  }
  invisible(x)
}

col_label <- function(quo) {
  rlang::as_label(quo)
}

# Human-readable list of selected columns, for messages and show_work().
by_label <- function(data, by_quo) {
  if (rlang::quo_is_null(by_quo)) {
    return(NULL)
  }
  cols <- names(tidyselect_cols(data, by_quo))
  paste(cols, collapse = ", ")
}

tidyselect_cols <- function(data, quo) {
  dplyr::select(dplyr::ungroup(data), !!quo)
}

fmt_num <- function(x, digits = 1) {
  formatC(x, format = "f", digits = digits, big.mark = ",")
}
