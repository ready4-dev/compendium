#' Assert required packages and Pandoc availability for standalone HTML rendering
#' @return Invisibly returns `TRUE`.
#' @export
assert_html_review_deps <- function() {
  req_pkgs_chr <- c("rmarkdown", "knitr", "htmltools", "jsonlite", "DT", "dplyr", "tidyr", "stringr")
  miss_chr <- req_pkgs_chr[!vapply(req_pkgs_chr, requireNamespace, logical(1L), quietly = TRUE)]
  if (length(miss_chr) > 0L) {
    stop(
      "Install missing package(s) first: install.packages(c(",
      paste(sprintf('"%s"', miss_chr), collapse = ", "), "))",
      call. = FALSE
    )
  }
  if (!rmarkdown::pandoc_available()) {
    stop("Pandoc is required to build self-contained HTML reports (usually bundled with RStudio).", call. = FALSE)
  }
  invisible(TRUE)
}

#' Assert output directory exists and (optionally) sits outside a protected directory
#' @param out_dir_1L_chr Target output directory path.
#' @param forbid_dir_1L_chr Optional directory path that must not contain `out_dir_1L_chr`
#'   (defaults to `getwd()` to avoid writing HTML artefacts into a git repository; pass `NULL` to disable).
#' @return Invisibly returns normalised output directory path.
#' @export
assert_external_output_dir <- function(out_dir_1L_chr,
                                       forbid_dir_1L_chr = getwd()) {
  out_abs_1L <- normalizePath(out_dir_1L_chr, winslash = "/", mustWork = FALSE)
  if (!is.null(forbid_dir_1L_chr) && nzchar(forbid_dir_1L_chr)) {
    forbid_abs_1L <- normalizePath(forbid_dir_1L_chr, winslash = "/", mustWork = FALSE)
    if (startsWith(tolower(out_abs_1L), tolower(forbid_abs_1L))) {
      stop(
        "Refusing to write output inside the protected directory. Set `out_dir_1L_chr` to an external folder or pass `forbid_dir_1L_chr = NULL`.",
        call. = FALSE
      )
    }
  }
  dir.create(out_dir_1L_chr, recursive = TRUE, showWarnings = FALSE)
  invisible(out_abs_1L)
}
