small_words <- c("zero", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine")
ordinal_words <- c("first", "second", "third", "fourth", "fifth", "sixth", "seventh", "eighth", "ninth")

drop_zero <- function(s) sub("\\.0+$", "", sub("(\\.[0-9]*[1-9])0+$", "\\1", s))

#' Write numbers in AP style
#'
#' Formats numbers the way the AP Stylebook does: whole numbers zero through
#' nine are spelled out, larger numbers use figures with commas, and numbers in
#' the millions and above are written as "1.2 million". Dollar amounts always
#' use figures: "$5", "$1,250", "$3.4 billion".
#'
#' @param x Numbers.
#' @param digits Decimal places for millions, billions and trillions, and for
#'   other non-whole numbers.
#' @param money Format as dollars?
#' @param spell_small Spell out whole numbers below 10? AP spells them out in
#'   text but not in tables, ages, dimensions or percentages.
#'
#' @return A character vector.
#' @export
#' @examples
#' say_number(c(4, 12, 1500, 2345678, 3.4e9))
#' say_number(c(5, 1250, 1.2e6, 3.45e9), money = TRUE)
say_number <- function(x, digits = 1, money = FALSE, spell_small = !money) {
  check_number(x)
  one <- function(v) {
    if (is.na(v)) return(NA_character_)
    sign <- if (v < 0) "-" else ""
    a <- abs(v)
    prefix <- if (money) "$" else ""
    big <- c(trillion = 1e12, billion = 1e9, million = 1e6)
    for (nm in names(big)) {
      if (round(a, -2) >= big[[nm]]) {
        return(paste0(sign, prefix, drop_zero(formatC(a / big[[nm]], format = "f", digits = digits)), " ", nm))
      }
    }
    whole <- isTRUE(all.equal(a, round(a)))
    if (whole && spell_small && a < 10 && sign == "") {
      return(small_words[round(a) + 1])
    }
    d <- if (whole) 0 else if (money) 2 else digits
    paste0(sign, prefix, formatC(a, format = "f", digits = d, big.mark = ","))
  }
  vapply(x, one, character(1), USE.NAMES = FALSE)
}

#' Write percentages in AP style
#'
#' AP style uses figures and the % sign: "5%", "12.5%", "0.6%".
#'
#' @param x Percentages, where `12` means 12%.
#' @param digits Decimal places. Trailing zeros are dropped.
#'
#' @return A character vector.
#' @export
#' @examples
#' say_percent(c(12, 12.46, 0.6, 100))
say_percent <- function(x, digits = 1) {
  check_number(x)
  out <- paste0(drop_zero(formatC(x, format = "f", digits = digits, big.mark = ",")), "%")
  out[is.na(x)] <- NA_character_
  out
}

#' Describe a change in a sentence
#'
#' Writes the phrase every data story needs: "rose 12%, from 1,200 in 2019 to
#' 1,344 in 2023". Numbers follow AP style via [say_number()].
#'
#' @param new,old The newer and older values. Argument order matches
#'   [percent_change()].
#' @param new_label,old_label Optional labels for the periods, such as years.
#' @param money Format the values as dollars?
#' @param digits Decimal places for the percent change.
#' @param up,down Verbs for increases and decreases.
#'
#' @return A character vector of phrases.
#' @export
#' @examples
#' say_change(new = 1344, old = 1200, new_label = 2023, old_label = 2019)
#' say_change(new = 41.2e6, old = 45e6, money = TRUE, up = "grew", down = "shrank")
#' paste("Enrollment", say_change(1344, 1200, 2023, 2019))
say_change <- function(new, old, new_label = NULL, old_label = NULL, money = FALSE,
                       digits = 0, up = "rose", down = "fell") {
  check_number(new)
  check_number(old)
  pct <- suppressWarnings((new - old) / abs(old) * 100)
  n_txt <- say_number(new, money = money)
  o_txt <- say_number(old, money = money)
  o_lab <- if (is.null(old_label)) "" else paste0(" in ", old_label)
  n_lab <- if (is.null(new_label)) "" else paste0(" in ", new_label)
  out <- ifelse(
    is.na(new) | is.na(old), NA_character_,
    ifelse(
      new == old,
      paste0("was unchanged at ", n_txt, n_lab),
      ifelse(
        old == 0,
        paste0(ifelse(new > old, up, down), " from ", o_txt, o_lab, " to ", n_txt, n_lab),
        ifelse(
          round(pct, digits) == 0,
          paste0("was essentially unchanged, at ", n_txt, n_lab, " compared with ", o_txt, o_lab),
          paste0(ifelse(new > old, up, down), " ", say_percent(abs(pct), digits),
                 ", from ", o_txt, o_lab, " to ", n_txt, n_lab)
        )
      )
    )
  )
  out
}

#' Put a ratio in words
#'
#' Turns ratios into phrases readers understand.
#'
#' * `style = "times"` is for comparing two rates: 2.34 becomes
#'   "2.3 times", 2 becomes "twice", 1.02 becomes "about the same as" and 0.5
#'   becomes "half".
#' * `style = "fraction"` is for a share between 0 and 1: 0.26 becomes
#'   "about 1 in 4", 0.48 becomes "nearly half" and 0.04 becomes "about 1 in 25".
#'
#' @param x Ratios or proportions.
#' @param style `"times"` or `"fraction"`.
#' @param digits Decimal places for `"times"`.
#'
#' @return A character vector.
#' @export
#' @examples
#' say_ratio(c(2.34, 2, 1.02, 0.5))
#' say_ratio(c(0.26, 0.48, 0.04, 0.67), style = "fraction")
#' paste("Black drivers were searched at", say_ratio(2.34), "the rate of white drivers.")
say_ratio <- function(x, style = c("times", "fraction"), digits = 1) {
  check_number(x)
  style <- rlang::arg_match(style)
  fractions <- c(half = 1 / 2, "a third" = 1 / 3, "a quarter" = 1 / 4, "two-thirds" = 2 / 3,
                 "three-quarters" = 3 / 4)
  times_one <- function(v) {
    if (is.na(v)) return(NA_character_)
    if (abs(v - 1) < 0.05) return("about the same as")
    if (v < 1) {
      hit <- which(abs(v - fractions) < 0.02)
      if (length(hit)) return(paste(if (abs(v - fractions[hit[1]]) < 0.005) "" else "about",
                                    names(fractions)[hit[1]]) |> trimws())
    }
    r <- round(v, digits)
    if (r == 2) return(if (abs(v - 2) < 0.005) "twice" else "about twice")
    if (r == 3) return(if (abs(v - 3) < 0.005) "three times" else "about three times")
    paste(drop_zero(formatC(r, format = "f", digits = digits)), "times")
  }
  fraction_one <- function(v) {
    if (is.na(v)) return(NA_character_)
    if (v < 0 || v > 1) rlang::abort("`x` must be between 0 and 1 when style = \"fraction\".")
    if (v == 0) return("none")
    if (v == 1) return("all")
    if (v >= 0.95) return("nearly all")
    if (v < 0.1) {
      n <- round(1 / v)
      qual <- if (abs(1 / n - v) < 0.001) "" else "about "
      return(paste0(qual, "1 in ", n))
    }
    cand <- expand.grid(k = 1:9, n = 2:10)
    cand <- cand[cand$k < cand$n, ]
    gcd <- function(a, b) if (b == 0) a else gcd(b, a %% b)
    cand <- cand[mapply(gcd, cand$k, cand$n) == 1, ]
    cand$val <- cand$k / cand$n
    best <- cand[order(abs(cand$val - v), cand$n)[1], ]
    words <- if (best$k == 1 && best$n == 2) "half" else paste(best$k, "in", best$n)
    gap <- v - best$val
    qual <- if (abs(gap) < 0.005) "" else if (gap < 0) "nearly " else "just over "
    if (qual == "just over " && abs(gap) > 0.025) qual <- "about "
    if (qual == "nearly " && abs(gap) > 0.025) qual <- "about "
    paste0(qual, words)
  }
  fun <- if (style == "times") times_one else fraction_one
  vapply(x, fun, character(1), USE.NAMES = FALSE)
}

#' Describe a rank in words
#'
#' AP-style rank phrases: "highest", "third-highest", "12th-lowest". Ordinals
#' first through ninth are spelled out.
#'
#' @param rank Integer ranks, where 1 is the top.
#' @param total Optional number of items ranked, to add "of 50 states".
#' @param noun Optional noun for the items, such as `"states"`.
#' @param direction `"highest"`, `"lowest"`, `"largest"`, `"smallest"` or any
#'   other superlative.
#' @param tied Logical, add "tied for"? Can be a vector.
#'
#' @return A character vector.
#' @export
#' @examples
#' say_rank(3, total = 50, noun = "states")
#' say_rank(c(1, 12), direction = "lowest")
#' say_rank(4, tied = TRUE)
say_rank <- function(rank, total = NULL, noun = NULL, direction = "highest", tied = FALSE) {
  check_number(rank)
  ord <- ifelse(rank <= 9, ordinal_words[pmax(rank, 1)], ordinal_suffix(rank))
  out <- ifelse(rank == 1, direction, paste0(ord, "-", direction))
  out <- paste0(ifelse(tied, "tied for ", ""), out)
  if (!is.null(total)) {
    out <- paste0(out, " of ", say_number(total, spell_small = FALSE),
                  if (!is.null(noun)) paste0(" ", noun) else "")
  } else if (!is.null(noun)) {
    out <- paste0(out, " among ", noun)
  }
  out[is.na(rank)] <- NA_character_
  out
}

#' Write dates in AP style
#'
#' AP style abbreviates Jan., Feb., Aug., Sept., Oct., Nov. and Dec. when used
#' with a specific date, spells out March through July, and drops leading
#' zeros: "Sept. 4, 2024".
#'
#' @param x Dates, or anything [as.Date()] understands.
#' @param year `"auto"` shows the year only when it isn't the current year.
#'   `"always"` and `"never"` do what they say.
#'
#' @return A character vector.
#' @export
#' @examples
#' ap_date(as.Date(c("2024-09-04", "2024-03-15", "2024-12-25")), year = "always")
ap_date <- function(x, year = c("auto", "always", "never")) {
  year <- rlang::arg_match(year)
  d <- as.Date(x)
  months <- c("Jan.", "Feb.", "March", "April", "May", "June", "July",
              "Aug.", "Sept.", "Oct.", "Nov.", "Dec.")
  m <- as.integer(format(d, "%m"))
  day <- as.integer(format(d, "%d"))
  yr <- format(d, "%Y")
  show_year <- switch(year,
    always = rep(TRUE, length(d)),
    never = rep(FALSE, length(d)),
    auto = yr != format(Sys.Date(), "%Y")
  )
  out <- paste0(months[m], " ", day, ifelse(show_year, paste0(", ", yr), ""))
  out[is.na(d)] <- NA_character_
  out
}
