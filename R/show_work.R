work_log <- new.env(parent = emptyenv())
work_log$steps <- list()

# Record one calculation step. Called by hound's calculation functions.
log_work <- function(fn, text) {
  work_log$steps[[length(work_log$steps) + 1]] <- list(
    time = Sys.time(),
    fn = fn,
    text = text
  )
  invisible(NULL)
}

#' Show the work behind your numbers
#'
#' Every hound calculation records a plain-language description of what it
#' did. `show_work()` prints those steps as a methods note you can paste into
#' a "How we did this" box, share with an editor during fact-checking, or keep
#' with your analysis. `clear_work()` starts a fresh log, which is useful at
#' the top of a script.
#'
#' @param format `"text"` for a numbered list, `"markdown"` for a Markdown
#'   bullet list, or `"data"` for a tibble of every step.
#' @param print Print the note? The note is always returned invisibly.
#'
#' @return For `"text"` and `"markdown"`, a character string, invisibly. For
#'   `"data"`, a tibble with columns `step`, `time`, `fn` and `description`.
#' @export
#' @examples
#' clear_work()
#' county <- data.frame(name = c("A", "B"), deaths = c(12, 40),
#'                      pop = c(48000, 210000))
#' county <- rate_per(county, deaths, pop)
#' adjust_inflation(7.25, from_year = 2009, to_year = 2024)
#' show_work()
show_work <- function(format = c("text", "markdown", "data"), print = TRUE) {
  format <- rlang::arg_match(format)
  steps <- work_log$steps
  if (format == "data") {
    if (length(steps) == 0) {
      return(tibble::tibble(step = integer(), time = as.POSIXct(character()),
                            fn = character(), description = character()))
    }
    return(tibble::tibble(
      step = seq_along(steps),
      time = do.call(c, lapply(steps, `[[`, "time")),
      fn = vapply(steps, `[[`, character(1), "fn"),
      description = vapply(steps, `[[`, character(1), "text")
    ))
  }
  if (length(steps) == 0) {
    note <- "No hound calculations have been recorded yet."
  } else {
    texts <- vapply(steps, `[[`, character(1), "text")
    fns <- vapply(steps, `[[`, character(1), "fn")
    lines <- if (format == "markdown") {
      sprintf("- %s (`%s()`)", texts, fns)
    } else {
      sprintf("%d. %s [%s()]", seq_along(texts), texts, fns)
    }
    header <- if (format == "markdown") "**How we did this**\n" else "How we did this\n"
    note <- paste(c(header, lines), collapse = "\n")
  }
  if (print) cat(note, "\n", sep = "")
  invisible(note)
}

#' @rdname show_work
#' @export
clear_work <- function() {
  work_log$steps <- list()
  invisible(NULL)
}
