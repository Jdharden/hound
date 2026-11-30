#' Restore leading zeros to FIPS codes
#'
#' Spreadsheets love to turn county code 01001 into 1001, which breaks joins
#' with Census data. `fix_fips()` turns codes back into zero-padded text.
#'
#' @param x A vector of codes, numeric or character.
#' @param type `"state"` (2 digits), `"county"` (5), `"tract"` (11) or
#'   `"block_group"` (12). `"auto"` (the default) guesses from each code's
#'   length: up to 2 digits is a state, 3 to 5 a county, 9 to 11 a tract and
#'   12 a block group.
#'
#' @return A character vector of padded codes.
#' @export
#' @examples
#' fix_fips(c(1001, 6037, 48201))
#' fix_fips(c(1, 6, 48), type = "state")
#' fix_fips("1001020100", type = "tract")
fix_fips <- function(x, type = c("auto", "state", "county", "tract", "block_group")) {
  type <- rlang::arg_match(type)
  chr <- if (is.numeric(x)) format(x, scientific = FALSE, trim = TRUE) else as.character(x)
  chr <- trimws(chr)
  chr <- sub("\\.0+$", "", chr)
  chr[chr %in% c("", "NA")] <- NA
  if (any(grepl("[^0-9]", chr[!is.na(chr)]))) {
    rlang::warn("Some codes contain characters other than digits.")
  }
  len <- nchar(chr)
  width <- if (type == "auto") {
    ifelse(len <= 2, 2L, ifelse(len <= 5, 5L, ifelse(len <= 11, 11L, 12L)))
  } else {
    switch(type, state = 2L, county = 5L, tract = 11L, block_group = 12L)
  }
  pad <- pmax(width - len, 0L)
  out <- ifelse(is.na(chr), NA_character_, paste0(strrep("0", pad), chr))
  log_work("fix_fips", "Restored leading zeros to FIPS codes.")
  out
}

#' Turn money text into numbers
#'
#' Converts the dollar amounts you find in PDFs and agency spreadsheets, such
#' as `"$1,234.50"`, `"(500)"` for a negative number, `"1.2M"` or
#' `"$3 billion"`, into numbers you can add up.
#'
#' @param x A character vector.
#'
#' @return A numeric vector. Values that can't be read become `NA` with a
#'   warning.
#' @export
#' @examples
#' parse_money(c("$1,234.50", "(500)", "1.2M", "$3 billion", "250-", "n/a"))
parse_money <- function(x) {
  s <- toupper(trimws(as.character(x)))
  neg <- grepl("^\\(.*\\)$", s) | grepl("-$", s) | grepl("^-", s)
  s <- gsub("[()$,[:space:]]|-$|^-", "", s)
  mult <- rep(1, length(s))
  units <- c(K = 1e3, THOUSAND = 1e3, M = 1e6, MM = 1e6, MILLION = 1e6,
             B = 1e9, BN = 1e9, BILLION = 1e9, T = 1e12, TRILLION = 1e12)
  for (u in names(units)) {
    hit <- grepl(paste0("^[0-9.]+", u, "$"), s)
    mult[hit] <- units[[u]]
    s[hit] <- sub(paste0(u, "$"), "", s[hit])
  }
  num <- suppressWarnings(as.numeric(s))
  bad <- is.na(num) & !is.na(x) & nzchar(trimws(as.character(x)))
  if (any(bad)) {
    rlang::warn(sprintf("Could not read %d value(s) as money, such as \"%s\"; returning NA.",
                        sum(bad), x[bad][1]))
  }
  out <- ifelse(neg, -1, 1) * num * mult
  log_work("parse_money", "Converted dollar amounts written as text into numbers.")
  out
}

#' Standardize names for matching
#'
#' Builds a matching key for people and company names so that
#' `"Smith, John"`, `"JOHN SMITH"` and `"John  Smith "` all become
#' `"JOHN SMITH"`, and `"Acme Holdings, L.L.C."` matches
#' `"ACME HOLDINGS LLC"`. Use the result to group or join records, not for
#' display.
#'
#' @param x A character vector of names.
#' @param flip_comma Turn `"Last, First"` into `"First Last"`? Skipped for
#'   names that look like businesses.
#'
#' @return A character vector of uppercase matching keys.
#' @export
#' @examples
#' standardize_names(c("Smith, John", "JOHN SMITH", "Acme Holdings, L.L.C.",
#'                     "Acme Holdings Limited Liability Company", "Smith Jr., John"))
standardize_names <- function(x, flip_comma = TRUE) {
  s <- toupper(as.character(x))
  s <- gsub("&", " AND ", s, fixed = TRUE)
  s <- gsub("\\.", "", s)
  s <- gsub("[^A-Z0-9, ]", " ", s)
  s <- gsub("\\s+", " ", trimws(s))
  s <- gsub("\\bL ?L ?C\\b", "LLC", s)
  s <- gsub("\\bLIMITED LIABILITY (COMPANY|CO)\\b", "LLC", s)
  s <- gsub("\\bINCORPORATED\\b", "INC", s)
  s <- gsub("\\bCORPORATION\\b", "CORP", s)
  s <- gsub("\\bCOMPANY\\b", "CO", s)
  s <- gsub("\\bLIMITED\\b", "LTD", s)
  business <- grepl("\\b(LLC|INC|CORP|CO|LTD|LP|LLP|PLLC|PC|PAC|FUND|COMMITTEE|ASSOCIATION|ASSN|GROUP|TRUST|BANK|UNION)\\b", s)
  if (flip_comma) {
    one_comma <- lengths(regmatches(s, gregexpr(",", s))) == 1
    flip <- one_comma & !business & !is.na(s)
    parts <- strsplit(s[flip], "\\s*,\\s*")
    s[flip] <- vapply(parts, function(p) {
      last <- p[1]
      first <- if (length(p) > 1) p[2] else ""
      # Keep generational suffixes at the end: "SMITH JR, JOHN" -> "JOHN SMITH JR"
      paste(first, last)
    }, character(1))
  }
  s <- gsub(",", " ", s)
  s <- gsub("\\s+", " ", trimws(s))
  log_work("standardize_names", "Standardized names (case, punctuation, \"Last, First\" order and business suffixes) to match records.")
  s
}

#' State names, abbreviations and FIPS codes
#'
#' One row for each state, the District of Columbia and Puerto Rico, with the
#' full name, postal code, AP style abbreviation and two-digit FIPS code. AP
#' style spells out Alaska, Hawaii, Idaho, Iowa, Maine, Ohio, Texas and Utah.
#'
#' @format A tibble with columns `name`, `postal`, `ap` and `fips`.
#' @source U.S. Census Bureau FIPS codes; The Associated Press Stylebook.
"state_info"

#' Convert between state names, abbreviations and FIPS codes
#'
#' Accepts any mix of full names, postal codes, AP abbreviations and FIPS
#' codes, in any case, and converts them all to one form.
#'
#' @param x A vector of state identifiers.
#' @param to `"name"`, `"postal"`, `"ap"` or `"fips"`.
#'
#' @return A character vector. Values that can't be matched become `NA` with
#'   a warning.
#' @export
#' @examples
#' state_convert(c("CA", "texas", "N.Y.", "6", "Calif."), to = "name")
#' state_convert(c("California", "Texas"), to = "ap")
state_convert <- function(x, to = c("name", "postal", "ap", "fips")) {
  to <- rlang::arg_match(to)
  info <- hound::state_info
  norm <- function(v) gsub("[. ]", "", toupper(trimws(as.character(v))))
  key <- norm(x)
  is_num <- grepl("^[0-9]+$", key)
  key[is_num] <- formatC(as.integer(key[is_num]), width = 2, flag = "0")
  lookup <- c(
    stats::setNames(info[[to]], norm(info$name)),
    stats::setNames(info[[to]], norm(info$postal)),
    stats::setNames(info[[to]], norm(info$ap)),
    stats::setNames(info[[to]], info$fips)
  )
  lookup <- lookup[!duplicated(names(lookup))]
  out <- unname(lookup[key])
  bad <- is.na(out) & !is.na(x)
  if (any(bad)) {
    rlang::warn(sprintf("Could not match %d value(s), such as \"%s\".", sum(bad), x[bad][1]))
  }
  out
}
