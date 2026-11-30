#' A clean newsroom theme for ggplot2
#'
#' A minimal theme built for publication: left-aligned bold title and
#' subtitle, horizontal gridlines only, no axis ticks, and a muted caption for
#' the source line.
#'
#' @param base_size Base font size.
#' @param base_family Base font family.
#'
#' @return A ggplot2 theme.
#' @export
#' @examples
#' library(ggplot2)
#' ggplot(mpg, aes(displ, hwy)) +
#'   geom_point() +
#'   labs(title = "Bigger engines, fewer miles per gallon",
#'        caption = "Source: EPA") +
#'   theme_hound()
theme_hound <- function(base_size = 12, base_family = "") {
  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.title.position = "plot",
      plot.caption.position = "plot",
      plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.3), hjust = 0,
                                         margin = ggplot2::margin(b = 4)),
      plot.subtitle = ggplot2::element_text(colour = "#444444", hjust = 0,
                                            margin = ggplot2::margin(b = 10)),
      plot.caption = ggplot2::element_text(colour = "#777777", size = ggplot2::rel(0.8), hjust = 0,
                                           margin = ggplot2::margin(t = 10)),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "#e5e5e5"),
      axis.ticks = ggplot2::element_blank(),
      axis.title = ggplot2::element_text(colour = "#444444", size = ggplot2::rel(0.9)),
      legend.position = "top",
      legend.justification = "left",
      legend.title = ggplot2::element_blank(),
      plot.margin = ggplot2::margin(12, 12, 12, 12)
    )
}

#' Chart a before-and-after change
#'
#' Draws either a slope chart (each group's old and new values joined by a
#' line) or a bar chart of the change, sorted. It is designed to take the
#' output of [change_table()] directly.
#'
#' @param data A data frame with one row per group.
#' @param group Column with group labels.
#' @param old,new Columns with the two values. Default to `old` and `new`, the
#'   names [change_table()] uses.
#' @param type `"slope"` or `"bar"`.
#' @param labels Labels for the two periods in a slope chart.
#' @param title,subtitle,caption Passed to [ggplot2::labs()].
#'
#' @return A ggplot object styled with [theme_hound()].
#' @export
#' @examples
#' pop <- data.frame(
#'   county = rep(c("Adams", "Baker", "Clark"), each = 2),
#'   year = rep(c(2010, 2020), 3),
#'   population = c(12000, 11100, 45000, 51000, 8000, 7900)
#' )
#' changes <- change_table(pop, county, year, population, from = 2010, to = 2020)
#' chart_change(changes, county, labels = c("2010", "2020"),
#'              title = "Baker County grew while its neighbors shrank")
#' chart_change(changes, county, type = "bar")
chart_change <- function(data, group, old = old, new = new, type = c("slope", "bar"),
                         labels = c("Before", "After"), title = NULL, subtitle = NULL,
                         caption = NULL) {
  type <- rlang::arg_match(type)
  group_q <- rlang::enquo(group)
  df <- tibble::tibble(
    group = as.character(rlang::eval_tidy(group_q, data)),
    old = rlang::eval_tidy(rlang::enquo(old), data),
    new = rlang::eval_tidy(rlang::enquo(new), data)
  )
  df$direction <- ifelse(df$new >= df$old, "Increase", "Decrease")
  colours <- c(Increase = "#1f6f8b", Decrease = "#c8553d")
  if (type == "slope") {
    long <- tibble::tibble(
      group = rep(df$group, 2),
      period = factor(rep(labels, each = nrow(df)), levels = labels),
      value = c(df$old, df$new),
      direction = rep(df$direction, 2)
    )
    p <- ggplot2::ggplot(long, ggplot2::aes(.data$period, .data$value, group = .data$group,
                                            colour = .data$direction)) +
      ggplot2::geom_line(linewidth = 1) +
      ggplot2::geom_point(size = 2.5) +
      ggplot2::geom_text(
        data = long[long$period == labels[2], ],
        ggplot2::aes(label = .data$group), hjust = -0.15, size = 3.5, show.legend = FALSE
      ) +
      ggplot2::scale_x_discrete(expand = ggplot2::expansion(add = c(0.2, 0.8))) +
      ggplot2::labs(x = NULL, y = NULL)
  } else {
    df$change <- df$new - df$old
    df$group <- stats::reorder(df$group, df$change)
    p <- ggplot2::ggplot(df, ggplot2::aes(.data$change, .data$group, fill = .data$direction)) +
      ggplot2::geom_col(width = 0.7) +
      ggplot2::geom_vline(xintercept = 0, colour = "#333333") +
      ggplot2::scale_fill_manual(values = colours) +
      ggplot2::labs(x = "Change", y = NULL)
  }
  p +
    ggplot2::scale_colour_manual(values = colours) +
    ggplot2::labs(title = title, subtitle = subtitle, caption = caption) +
    theme_hound() +
    if (type == "bar") {
      ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                     panel.grid.major.x = ggplot2::element_line(colour = "#e5e5e5"))
    }
}

#' A publication-ready table
#'
#' Turns a data frame into a formatted gt table with comma-separated
#' numbers, a title, a source line and notes. Requires the gt package.
#'
#' @param data A data frame.
#' @param title,subtitle Table headings.
#' @param source Source line, such as `"U.S. Census Bureau"`. "Source: " is
#'   added for you.
#' @param notes Optional character vector of footnotes.
#' @param decimals Decimal places for numeric columns.
#' @param percent_cols Columns (as strings) holding percentages, to be shown
#'   with a % sign.
#'
#' @return A `gt_tbl` object.
#' @export
#' @examples
#' if (requireNamespace("gt", quietly = TRUE)) {
#'   overdoses <- data.frame(county = c("Adams", "Baker"),
#'                           deaths = c(14, 120), rate = c(26.9, 29.3))
#'   hound_table(overdoses, title = "Overdose deaths by county",
#'               source = "State health department", decimals = 1)
#' }
hound_table <- function(data, title = NULL, subtitle = NULL, source = NULL, notes = NULL,
                        decimals = 0, percent_cols = NULL) {
  rlang::check_installed("gt", reason = "to build tables with hound_table().")
  num_cols <- names(data)[vapply(data, is.numeric, logical(1))]
  num_cols <- setdiff(num_cols, percent_cols)
  tbl <- gt::gt(data)
  if (!is.null(title)) tbl <- gt::tab_header(tbl, title = title, subtitle = subtitle)
  if (length(num_cols)) tbl <- gt::fmt_number(tbl, columns = dplyr::all_of(num_cols), decimals = decimals)
  if (length(percent_cols)) {
    tbl <- gt::fmt_percent(tbl, columns = dplyr::all_of(percent_cols), decimals = decimals,
                           scale_values = FALSE)
  }
  if (!is.null(source)) tbl <- gt::tab_source_note(tbl, paste("Source:", source))
  for (n in notes) tbl <- gt::tab_source_note(tbl, n)
  gt::tab_options(
    tbl,
    heading.align = "left",
    table.border.top.color = "transparent",
    column_labels.font.weight = "bold",
    source_notes.font.size = gt::px(12)
  )
}

#' Write a CSV ready for Datawrapper
#'
#' Writes a CSV that Datawrapper and most graphics tools read cleanly: UTF-8,
#' no row names, ISO dates, empty cells for missing values and no scientific
#' notation.
#'
#' @param data A data frame.
#' @param path File path to write.
#' @param digits Optional number of decimal places to round numeric columns to.
#'
#' @return `path`, invisibly.
#' @export
#' @examples
#' path <- tempfile(fileext = ".csv")
#' to_datawrapper(data.frame(county = c("Adams", "Baker"), rate = c(26.912, 29.27)),
#'                path, digits = 1)
#' readLines(path)
to_datawrapper <- function(data, path, digits = NULL) {
  df <- as.data.frame(dplyr::ungroup(data))
  for (nm in names(df)) {
    col <- df[[nm]]
    if (is.numeric(col)) {
      if (!is.null(digits)) col <- round(col, digits)
      df[[nm]] <- ifelse(is.na(col), NA, format(col, scientific = FALSE, trim = TRUE, drop0trailing = TRUE))
    } else if (inherits(col, c("Date", "POSIXt"))) {
      df[[nm]] <- format(col, "%Y-%m-%d")
    }
  }
  utils::write.csv(df, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  invisible(path)
}
