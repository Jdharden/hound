#' hound: reproducible calculations for data journalism
#'
#' hound collects the calculations journalists use most, checks that catch
#' common data mistakes, and helpers that turn results into AP-style numbers,
#' sentences, charts and tables. Every calculation is recorded so
#' [show_work()] can print a plain-language methods note.
#'
#' @section Function families:
#' * Explore and check: [sniff()], [dig()], [scent()], [find_dupes()],
#'   [check_join()], [check_totals()]
#' * Change over time: [percent_change()], [pct_point_change()],
#'   [annual_rate()], [index_to_base()], [rolling_avg()], [ytd_compare()],
#'   [change_table()]
#' * Rates and adjustment: [rate_per()], [small_n_flag()], [rate_ratio()],
#'   [share_of()], [adjust_inflation()], [acs_compare()]
#' * Ranking and context: [rank_with_ties()], [top_n_share()],
#'   [record_check()], [vs_benchmark()]
#' * Outliers: [find_outliers()], [spike_detect()], [mean_or_median()]
#' * Cleaning: [fix_fips()], [parse_money()], [standardize_names()],
#'   [state_convert()]
#' * Plain language: [say_number()], [say_percent()], [say_change()],
#'   [say_ratio()], [say_rank()], [ap_date()]
#' * Presentation: [theme_hound()], [chart_change()], [hound_table()],
#'   [to_datawrapper()]
#' * Methods notes: [show_work()], [clear_work()]
#'
#' @keywords internal
#' @importFrom rlang .data := %||%
"_PACKAGE"
