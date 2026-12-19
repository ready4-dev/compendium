#' Remove rows excluded by per-comparison EE-type exclusivity
#' @param tb Classified cohort tibble.
#' @param ... Arguments forwarded to `add_ee_type_cols()`.
#' @return Tibble containing only retained rows (with `.keep_ee_lgl` dropped).
#' @keywords internal
remove_excluded_ee_rows <- function(tb, ...) {
  make_ee_type_filter_ls(tb, ...)[["kept_tb"]]
}
