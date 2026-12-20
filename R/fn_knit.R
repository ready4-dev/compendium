#' Knit a cohort report bundle to a self-contained HTML file
#' @param report_ls Output list returned by `make_cohort_report_ls()`.
#' @param out_html_1L_chr Destination `.html` file path.
#' @return Invisibly returns the normalised output file path.
#' @export
knit_cohort_review_html <- function(report_ls, out_html_1L_chr) {
  assert_html_review_deps()
  if (!grepl("\\.html?\\z", out_html_1L_chr, ignore.case = TRUE, perl = TRUE)) {
    stop("`out_html_1L_chr` must end with `.html`.", call. = FALSE)
  }

  has_manuscript_1L_lgl <- is.list(report_ls[["manuscript_ls"]]) &&
    isTRUE(report_ls[["manuscript_ls"]][["has_manuscript_1L_lgl"]])
  enclosing_env <- environment(knit_cohort_review_html)
  if (has_manuscript_1L_lgl && !exists("make_manuscript_table_html", envir = enclosing_env, mode = "function")) {
    stop(
      "Tab 9 requires `make_manuscript_table_html()` to be defined in the same environment/namespace as `knit_cohort_review_html()`.",
      call. = FALSE
    )
  }

  out_dir_1L <- dirname(out_html_1L_chr)
  dir.create(out_dir_1L, recursive = TRUE, showWarnings = FALSE)
  out_abs_1L <- normalizePath(out_html_1L_chr, winslash = "/", mustWork = FALSE)

  rmd_path <- tempfile(pattern = "val_review_", fileext = ".Rmd")
  on.exit(unlink(rmd_path), add = TRUE)

  rmd_lines <- make_reviewer_rmd_chr(report_ls)
  con <- file(rmd_path, open = "wb")
  tryCatch(
    writeLines(enc2utf8(rmd_lines), con = con, sep = "\n", useBytes = TRUE),
    finally = close(con)
  )

  render_env <- new.env(parent = enclosing_env)
  render_env[["report_ls"]] <- report_ls

  rmarkdown::render(
    input             = rmd_path,
    output_file       = basename(out_abs_1L),
    output_dir        = dirname(out_abs_1L),
    intermediates_dir = tempdir(),
    envir             = render_env,
    quiet             = TRUE
  )
  invisible(out_abs_1L)
}
