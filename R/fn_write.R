#' Write a 9-Column Classified Value Catalogue Interactive HTML Report
#'
#' Builds the 9-column colour-coded `DT::datatable` report from `classified_tb`
#' and writes a self-contained HTML file to `out_dir_1L_chr`.
#'
#' @param classified_tb Classified catalogue tibble.
#' @param out_dir_1L_chr Output directory path.
#' @param file_name_1L_chr Output HTML filename.
#'
#' @return Invisibly returns the output HTML file path.
#' @export
write_ce_9col_html_report <- function(
    classified_tb,
    out_dir_1L_chr,
    file_name_1L_chr = "value_catalogue_v0_5_9col_classified.html"
) {
  report_tb <- make_styled_9col_tb(classified_tb)
  dt_widget <- write_styled_catalogue_dt(
    report_tb       = report_tb,
    hidden_cols_chr = c(".cost_shade", ".out_shade", ".ce_shade", ".ce_class_label")
  )
  out_file_1L_chr <- file.path(out_dir_1L_chr, file_name_1L_chr)
  write_selfcontained_html(dt_widget = dt_widget, file_path_1L = out_file_1L_chr)
}

#' Write Classified Value Catalogue CSV, RDS, and Summary CSV Files
#'
#' @param classified_tb Classified catalogue tibble.
#' @param summary_tb Summary counts tibble.
#' @param out_dir_1L_chr Output directory path.
#' @param prefix_1L_chr Filename prefix.
#'
#' @return Invisibly returns `out_dir_1L_chr`.
#' @export
write_ce_classified_out <- function(
    classified_tb,
    summary_tb,
    out_dir_1L_chr,
    prefix_1L_chr = "value_catalogue_v0_5_classified"
) {
  dir.create(out_dir_1L_chr, showWarnings = FALSE, recursive = TRUE)
  readr::write_csv(classified_tb, file.path(out_dir_1L_chr, paste0(prefix_1L_chr, ".csv")))
  write_rds_bundle(classified_tb, file.path(out_dir_1L_chr, paste0(prefix_1L_chr, ".rds")))
  readr::write_csv(summary_tb, file.path(out_dir_1L_chr, paste0(prefix_1L_chr, "_summary.csv")))
  invisible(out_dir_1L_chr)
}

#' Render EAG Intervention Menu Reports in PDF, Word, and HTML Formats
#'
#' Renders the EAG intervention menu R Markdown template into each requested
#' format and strips automatic heading numbering from Word outputs via
#' [transform_word_toc()].
#'
#' @param paths_ls Named list of file and directory paths (`pooled_out_dir_1L`,
#'   `rds_04_menu_1L`, and optional `rmd_template_1L` and `functions_path_1L`).
#' @param menu_bundle_ls Named list containing `report_date_1L` and `ref_docx_1L`.
#' @param formats_chr Character vector of output formats (`"pdf"`, `"docx"`, `"html"`).
#'
#' @return Invisibly returns `paths_ls[["pooled_out_dir_1L"]]`.
#' @export
write_eag_intervention_menu <- function(
    paths_ls,
    menu_bundle_ls,
    formats_chr = c("pdf", "docx", "html")
) {
  if (!requireNamespace("rmarkdown", quietly = TRUE)) {
    stop("Package 'rmarkdown' is required by write_eag_intervention_menu().", call. = FALSE)
  }

  font_1L        <- if (.Platform[["OS.type"]] == "windows") "Arial" else "Helvetica"
  out_dir_1L     <- paths_ls[["pooled_out_dir_1L"]]
  dir.create(out_dir_1L, recursive = TRUE, showWarnings = FALSE)
  report_date_1L <- menu_bundle_ls[["report_date_1L"]]

  rmd_raw_1L    <- paths_ls[["rmd_template_1L"]] %||%
    system.file("rmd/eag_intervention_menu.Rmd", package = "compendium")
  rmd_src_1L    <- normalizePath(rmd_raw_1L, winslash = "/", mustWork = TRUE)
  bundle_rds_1L <- normalizePath(paths_ls[["rds_04_menu_1L"]], winslash = "/", mustWork = TRUE)
  fn_path_1L    <- if (!is.null(paths_ls[["functions_path_1L"]]) && nzchar(paths_ls[["functions_path_1L"]])) {
    normalizePath(paths_ls[["functions_path_1L"]], winslash = "/", mustWork = TRUE)
  } else {
    NULL
  }

  fmt_map_chr <- c(pdf = "pdf_document", docx = "word_document", html = "html_document")
  for (ext_1L in formats_chr) {
    fmt_1L   <- fmt_map_chr[[ext_1L]]
    out_file <- file.path(out_dir_1L, sprintf("eag_intervention_menu.%s", ext_1L))
    out_opts <- if (ext_1L == "docx") {
      ref_docx_raw <- menu_bundle_ls[["ref_docx_1L"]] %||%
        system.file("rmd/reference.docx", package = "compendium")
      if (!nzchar(ref_docx_raw)) {
        ref_docx_raw <- make_landscape_ref_docx(tempfile(fileext = ".docx"))
      }
      list(reference_docx = normalizePath(ref_docx_raw, winslash = "/", mustWork = TRUE))
    } else {
      list()
    }

    rmarkdown::render(
      input          = rmd_src_1L,
      output_format  = fmt_1L,
      output_file    = out_file,
      output_options = out_opts,
      params         = list(
        report_date_1L    = report_date_1L,
        bundle_rds_1L     = bundle_rds_1L,
        functions_path_1L = fn_path_1L,
        font_1L           = font_1L
      ),
      quiet          = TRUE
    )
    if (identical(ext_1L, "docx")) {
      transform_word_toc(out_file, report_date_1L, font_1L = font_1L)
    }
  }
  invisible(out_dir_1L)
}

#' Write embeddable Word document shifted to match a parent report
#'
#' Reuses a saved `04_eag_menu_bundle_ls.rds` without rebuilding data, applies
#' Pandoc heading shifting, clones styles from `target_docx_1L`, and omits cover
#' metadata and TOC so the file drops directly into an existing Word report.
#'
#' @export
write_eag_menu_embed_docx <- function(
    bundle_rds_1L,
    rmd_template_1L,
    target_docx_1L,
    out_dir_1L,
    out_file_1L                 = "eag_intervention_menu_embed.docx",
    heading_shift_1L_int        = 2L,
    include_heading_nums_1L_lgl = TRUE,
    section_prefix_1L_chr       = "1.4",
    number_intv_headings_1L_lgl = TRUE,
    caption_style_1L_chr        = "Caption",
    table_pre_label_1L_chr      = "Table ",
    table_chapter_tnd_1L_int    = 1L,
    table_chapter_tns_1L_chr    = "-",
    table_font_1L_chr           = "Arial Narrow",
    table_font_size_dbl         = 8,
    table_header_bg_1L_chr      = "#00384E",
    landscape_1L_lgl            = TRUE
) {
  stopifnot(file.exists(bundle_rds_1L), file.exists(rmd_template_1L), file.exists(target_docx_1L))
  dir.create(out_dir_1L, recursive = TRUE, showWarnings = FALSE)

  ref_docx_1L <- file.path(out_dir_1L, "eag_embed_ref.docx")
  make_embed_ref_docx(
    target_docx_1L   = target_docx_1L,
    ref_out_1L       = ref_docx_1L,
    landscape_1L_lgl = landscape_1L_lgl
  )

  # Strip title/subtitle/author/date from a temporary copy inside inst/rmd/
  remove_yaml_title_keys_chr <- function(lns_chr) {
    fence_idx <- which(trimws(lns_chr) == "---")
    if (length(fence_idx) < 2L) return(lns_chr)
    hdr_chr <- lns_chr[seq.int(fence_idx[1L] + 1L, fence_idx[2L] - 1L)]
    keep_lgl <- rep(TRUE, length(hdr_chr))
    skip_cont_lgl <- FALSE
    for (i in seq_along(hdr_chr)) {
      if (grepl("^(title|subtitle|author|date)\\s*:", hdr_chr[i])) {
        keep_lgl[i]   <- FALSE
        skip_cont_lgl <- TRUE
      } else if (skip_cont_lgl && grepl("^\\s+", hdr_chr[i])) {
        keep_lgl[i] <- FALSE
      } else {
        skip_cont_lgl <- FALSE
      }
    }
    c(lns_chr[seq_len(fence_idx[1L])], hdr_chr[keep_lgl], lns_chr[seq.int(fence_idx[2L], length(lns_chr))])
  }

  tmp_rmd_1L <- tempfile(pattern = ".tmp_embed_", tmpdir = dirname(rmd_template_1L), fileext = ".Rmd")
  on.exit(unlink(tmp_rmd_1L), add = TRUE)
  writeLines(remove_yaml_title_keys_chr(readLines(rmd_template_1L, warn = FALSE)), tmp_rmd_1L)

  out_path_1L <- rmarkdown::render(
    input         = tmp_rmd_1L,
    output_format = rmarkdown::word_document(
      reference_docx = ref_docx_1L,
      toc            = FALSE,
      pandoc_args    = paste0("--shift-heading-level-by=", as.integer(heading_shift_1L_int))
    ),
    output_file   = out_file_1L,
    output_dir    = out_dir_1L,
    params        = list(
      bundle_rds_1L                 = normalizePath(bundle_rds_1L, winslash = "/", mustWork = TRUE),
      functions_path_1L             = "",
      font_1L                       = if (nzchar(table_font_1L_chr)) table_font_1L_chr else "Arial",
      embed_mode_1L_lgl             = TRUE,
      include_heading_nums_1L_lgl   = include_heading_nums_1L_lgl,
      section_prefix_1L_chr         = section_prefix_1L_chr,
      number_intv_headings_1L_lgl   = number_intv_headings_1L_lgl,
      include_table_captions_1L_lgl = TRUE,
      caption_style_1L_chr          = caption_style_1L_chr,
      table_pre_label_1L_chr        = table_pre_label_1L_chr,
      table_chapter_tnd_1L_int      = table_chapter_tnd_1L_int,
      table_chapter_tns_1L_chr      = table_chapter_tns_1L_chr,
      table_font_1L_chr             = table_font_1L_chr,
      table_font_size_dbl           = table_font_size_dbl,
      table_header_bg_1L_chr        = table_header_bg_1L_chr
    ),
    quiet         = FALSE
  )

  update_docx_page_orientation(
    docx_path_1L     = out_path_1L,
    landscape_1L_lgl = landscape_1L_lgl
  )

  print(officer::docx_dim(officer::read_docx(out_path_1L)))
  invisible(out_path_1L)
}

#' Render the Effectiveness Evidence Embed `.docx`
#'
#' @export
write_eff_evidence_embed_docx <- function(
    eff_xlsx_1L,
    codebook_tb                 = NULL,
    rmd_template_1L             = "inst/rmd/pf_effectiveness_evidence.Rmd",
    target_docx_1L,
    out_dir_1L,
    out_file_1L                 = "pf_effectiveness_evidence_embed.docx",
    heading_shift_1L_int        = 2L,
    include_heading_nums_1L_lgl = FALSE,
    caption_style_1L_chr        = "Caption",
    table_pre_label_1L_chr      = "Table 2-",
    table_post_label_1L_chr     = ": ",
    restart_seq_1L_lgl          = TRUE,
    table_font_1L_chr           = "Arial Narrow",
    table_font_size_dbl         = 6,
    table_header_bg_1L_chr      = "#00384E",
    mar_lr_in_dbl               = 0.47,
    mar_tb_in_dbl               = 0.60,
    include_code_legend_1L_lgl  = TRUE,
    landscape_1L_lgl            = TRUE
) {
  stopifnot(file.exists(eff_xlsx_1L), file.exists(rmd_template_1L), file.exists(target_docx_1L))
  dir.create(out_dir_1L, recursive = TRUE, showWarnings = FALSE)

  eff_ls <- read_effectiveness_detail_ls(eff_xlsx_1L = eff_xlsx_1L)
  eff_ls[["codebook_tb"]] <- codebook_tb
  bundle_out_1L <- file.path(out_dir_1L, "05_eff_evidence_bundle_ls.rds")
  saveRDS(eff_ls, bundle_out_1L)

  ref_docx_1L <- file.path(out_dir_1L, "eff_embed_ref.docx")
  make_embed_ref_docx(
    target_docx_1L   = target_docx_1L,
    ref_out_1L       = ref_docx_1L,
    landscape_1L_lgl = landscape_1L_lgl
  )

  # Keep table width matched to A4 landscape minus left/right margins
  page_w_dbl  <- if (isTRUE(landscape_1L_lgl)) 11.693 else 8.268
  table_w_dbl <- round(page_w_dbl - 2 * mar_lr_in_dbl - 0.03, 2)

  out_path_1L <- rmarkdown::render(
    input         = rmd_template_1L,
    output_format = rmarkdown::word_document(
      reference_docx = ref_docx_1L,
      toc            = FALSE,
      pandoc_args    = paste0("--shift-heading-level-by=", as.integer(heading_shift_1L_int))
    ),
    output_file   = out_file_1L,
    output_dir    = out_dir_1L,
    params        = list(
      bundle_rds_1L                 = normalizePath(bundle_out_1L, winslash = "/", mustWork = TRUE),
      include_heading_nums_1L_lgl   = include_heading_nums_1L_lgl,
      include_table_captions_1L_lgl = TRUE,
      caption_style_1L_chr          = caption_style_1L_chr,
      table_pre_label_1L_chr        = table_pre_label_1L_chr,
      table_post_label_1L_chr       = table_post_label_1L_chr,
      restart_seq_1L_lgl            = restart_seq_1L_lgl,
      table_font_1L_chr             = table_font_1L_chr,
      table_font_size_dbl           = table_font_size_dbl,
      table_header_bg_1L_chr        = table_header_bg_1L_chr,
      table_width_in_dbl            = table_w_dbl,
      include_code_legend_1L_lgl    = include_code_legend_1L_lgl
    ),
    quiet         = FALSE
  )

  update_docx_page_orientation(
    docx_path_1L     = out_path_1L,
    landscape_1L_lgl = landscape_1L_lgl,
    mar_lr_in_dbl    = mar_lr_in_dbl,
    mar_tb_in_dbl    = mar_tb_in_dbl
  )

  print(officer::docx_dim(officer::read_docx(out_path_1L)))
  invisible(out_path_1L)
}

#' Write High-Quality Intervention Divergence HTML Report
#'
#' Renders a self-contained HTML report containing interactive [DT::datatable()]
#' tables comparing high-quality pooled intervention results across Australia
#' and international cohorts by PF category, domain-expanded PF, and
#' intervention description code.
#'
#' @param div_tables_ls Named list of data frames or tibbles containing
#'   `by_pf_cat_x_intervention_code`, `by_pf_domain_x_intervention_code`, and
#'   `by_intervention_code`.
#' @param html_out_1L Output HTML file path.
#'
#' @return Invisibly returns `html_out_1L`.
#' @export
write_hq_inter_divergence_html <- function(div_tables_ls, html_out_1L) {
  for (pkg_1L in c("rmarkdown", "DT")) {
    if (!requireNamespace(pkg_1L, quietly = TRUE)) {
      stop(
        sprintf("Package '%s' is required by write_hq_inter_divergence_html().", pkg_1L),
        call. = FALSE
      )
    }
  }

  req_names_chr <- c(
    "by_pf_cat_x_intervention_code",
    "by_pf_domain_x_intervention_code",
    "by_intervention_code"
  )
  if (!is.list(div_tables_ls) || !all(req_names_chr %in% names(div_tables_ls))) {
    stop(
      sprintf(
        "`div_tables_ls` must be a named list containing: %s.",
        paste(req_names_chr, collapse = ", ")
      ),
      call. = FALSE
    )
  }

  out_dir_1L <- dirname(html_out_1L)
  dir.create(out_dir_1L, recursive = TRUE, showWarnings = FALSE)
  out_abs_1L <- file.path(
    normalizePath(out_dir_1L, winslash = "/", mustWork = TRUE),
    basename(html_out_1L)
  )

  rmd_tmp_1L <- tempfile(fileext = ".Rmd")
  rds_tmp_1L <- tempfile(fileext = ".rds")
  on.exit(unlink(c(rmd_tmp_1L, rds_tmp_1L)), add = TRUE)

  saveRDS(div_tables_ls, rds_tmp_1L)
  rds_norm_1L <- normalizePath(rds_tmp_1L, winslash = "/", mustWork = TRUE)

  writeLines(c(
    "---",
    "title: 'High-Quality Pooled Comparisons: PF Category x Intervention Description Code'",
    "output:",
    "  html_document:",
    "    self_contained: true",
    "---",
    "```{r setup, include=FALSE}",
    "knitr::opts_chunk[['set']](echo = FALSE, message = FALSE, warning = FALSE)",
    sprintf("res_ls <- readRDS(%s)", encodeString(rds_norm_1L, quote = '"')),
    "make_dt <- function(tb) {",
    "  DT::datatable(",
    "    tb,",
    "    filter = 'top',",
    "    extensions = 'Buttons',",
    "    rownames = FALSE,",
    "    options = list(",
    "      pageLength = 25,",
    "      scrollX = TRUE,",
    "      dom = 'Bfrtip',",
    "      buttons = c('copy', 'csv', 'excel', 'colvis')",
    "    )",
    "  )",
    "}",
    "```",
    "## 1. Exact PF Category x Intervention Description Code (Australia vs. International)",
    "```{r}",
    "make_dt(res_ls[['by_pf_cat_x_intervention_code']])",
    "```",
    "## 2. Domain-Expanded PF x Intervention Description Code (Unpacks Multi-Category Arms)",
    "```{r}",
    "make_dt(res_ls[['by_pf_domain_x_intervention_code']])",
    "```",
    "## 3. By Intervention Description Code Only",
    "```{r}",
    "make_dt(res_ls[['by_intervention_code']])",
    "```"
  ), rmd_tmp_1L)

  rmarkdown::render(
    input             = rmd_tmp_1L,
    output_file       = out_abs_1L,
    intermediates_dir = tempdir(),
    quiet             = TRUE
  )
  invisible(html_out_1L)
}

#' Write a Named List of Data Frames to Individual CSV Files
#'
#' @param tables_ls Named list of data frames or tibbles.
#' @param out_dir_1L Output directory path.
#' @param prefix_1L Optional filename prefix.
#'
#' @return Invisibly returns a named character vector of written CSV file paths.
#' @export
write_named_csv_ls <- function(tables_ls, out_dir_1L, prefix_1L = "") {
  dir.create(out_dir_1L, recursive = TRUE, showWarnings = FALSE)
  paths_chr <- vapply(names(tables_ls), function(nm) {
    fname_1L <- if (nzchar(prefix_1L)) sprintf("%s_%s.csv", prefix_1L, nm) else sprintf("%s.csv", nm)
    fpath_1L <- file.path(out_dir_1L, fname_1L)
    readr::write_csv(tables_ls[[nm]], fpath_1L)
    fpath_1L
  }, character(1L))
  invisible(paths_chr)
}

#' Export Planning Framework Summary CSVs, RDS, and Tabbed Interactive HTML
#'
#' @param classified_tb Classified catalogue tibble.
#' @param config_ls Pipeline configuration list from [make_vc_pipeline_config_ls()].
#'
#' @return Invisibly returns a list with `summaries_ls` and `html_path`.
#' @export
write_pf_summaries_outputs <- function(classified_tb, config_ls) {
  if (!requireNamespace("rmarkdown", quietly = TRUE)) {
    stop("Package 'rmarkdown' is required by write_pf_summaries_outputs().", call. = FALSE)
  }

  dir.create(config_ls$output_dir_1L_chr, showWarnings = FALSE, recursive = TRUE)
  summaries_ls <- make_all_pf_summaries_ls(classified_tb)

  base_prefix_1L_chr <- file.path(
    config_ls$output_dir_1L_chr,
    paste0(config_ls$batch_id_1L_chr, "_pf_summaries")
  )

  write_named_csv_ls(
    tables_ls  = summaries_ls[c("by_pf_cat", "by_pf_subcat", "by_pf_subcat_intervention")],
    out_dir_1L = config_ls$output_dir_1L_chr,
    prefix_1L  = paste0(config_ls$batch_id_1L_chr, "_pf_summaries")
  )
  write_rds_bundle(summaries_ls, paste0(base_prefix_1L_chr, ".rds"))

  tmp_dir_1L_chr <- tempfile(pattern = "vc_rmd_")
  dir.create(tmp_dir_1L_chr, recursive = TRUE)
  on.exit(unlink(tmp_dir_1L_chr, recursive = TRUE, force = TRUE), add = TRUE)

  tmp_data_rds_1L_chr <- file.path(tmp_dir_1L_chr, "summaries.rds")
  tmp_rmd_1L_chr      <- file.path(tmp_dir_1L_chr, "report.Rmd")
  tmp_html_1L_chr     <- file.path(tmp_dir_1L_chr, "report.html")
  saveRDS(summaries_ls, tmp_data_rds_1L_chr)

  rmd_lines_chr <- c(
    "---",
    sprintf("title: Value Catalogue Summaries - %s", config_ls$batch_id_1L_chr),
    "params:",
    sprintf("  data_rds: %s", normalizePath(tmp_data_rds_1L_chr, winslash = "/", mustWork = FALSE)),
    "output:",
    "  html_document:",
    "    self_contained: true",
    "    smart: false",
    "    md_extensions: -smart",
    "    theme: null",
    "    highlight: null",
    "---",
    "",
    "```{r setup, include=FALSE}",
    "knitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE)",
    "sum_ls <- readRDS(params$data_rds)",
    "make_dt <- function(tb) {",
    "  num_cols_chr <- names(tb)[vapply(tb, is.numeric, logical(1L))]",
    "  unc_cols_chr <- num_cols_chr[grepl('(uncertain|indeterminate|equivocal|inconclusive|neutral)', num_cols_chr, ignore.case = TRUE)]",
    "  neg_pat_1L_chr <- '(higher.*cost|cost.*higher|cost.*increas|worse|worsen|declin|negative|neg_|_neg|harm|dominated|(non|not|in)[ _.-]*cost[ _.-]*effective|cost[ _.-]*ineffective|non[ _.-]*ce|not[ _.-]*ce|unfavo)'",
    "  pos_pat_1L_chr <- '(lower.*cost|cost.*lower|cost.*sav|cost.*decreas|cost.*reduc|better|improv|positive|pos_|_pos|benefit|gain|dominant|cost[ _.-]*effective|favo)'",
    "  neg_cols_chr <- setdiff(num_cols_chr[grepl(neg_pat_1L_chr, num_cols_chr, ignore.case = TRUE)], unc_cols_chr)",
    "  pos_cols_chr <- setdiff(num_cols_chr[grepl(pos_pat_1L_chr, num_cols_chr, ignore.case = TRUE)], union(neg_cols_chr, unc_cols_chr))",
    "  dt_obj <- DT::datatable(",
    "    tb,",
    "    filter = 'top',",
    "    extensions = 'Buttons',",
    "    options = list(",
    "      pageLength = 25,",
    "      deferRender = TRUE,",
    "      dom = 'Bfrtip',",
    "      buttons = list('copy', 'csv', 'excel', 'colvis'),",
    "      scrollX = TRUE",
    "    ),",
    "    rownames = FALSE",
    "  )",
    "  if (length(pos_cols_chr) > 0L) {",
    "    dt_obj <- DT::formatStyle(",
    "      dt_obj,",
    "      columns = pos_cols_chr,",
    "      backgroundColor = DT::styleInterval(0, c('transparent', '#dcfce7')),",
    "      color = DT::styleInterval(0, c('#9ca3af', '#166534')),",
    "      fontWeight = DT::styleInterval(0, c('normal', '600'))",
    "    )",
    "  }",
    "  if (length(neg_cols_chr) > 0L) {",
    "    dt_obj <- DT::formatStyle(",
    "      dt_obj,",
    "      columns = neg_cols_chr,",
    "      backgroundColor = DT::styleInterval(0, c('transparent', '#fee2e2')),",
    "      color = DT::styleInterval(0, c('#9ca3af', '#991b1b')),",
    "      fontWeight = DT::styleInterval(0, c('normal', '600'))",
    "    )",
    "  }",
    "  dt_obj",
    "}",
    "```",
    "",
    "<style>",
    "body { font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', Roboto, sans-serif; margin: 24px; color: #111827; }",
    ".subtitle { color: #4b5563; margin-bottom: 16px; }",
    ".tab-bar { display: flex; gap: 8px; margin-bottom: 16px; border-bottom: 1px solid #e5e7eb; padding-bottom: 8px; }",
    ".tab-btn { padding: 8px 14px; border: 1px solid #d1d5db; background: #f9fafb; border-radius: 6px; cursor: pointer; font-weight: 600; }",
    ".tab-btn.active { background: #111827; color: #ffffff; border-color: #111827; }",
    ".tab-panel { visibility: hidden; height: 0; overflow: hidden; }",
    ".tab-panel.active { visibility: visible; height: auto; overflow: visible; }",
    "</style>",
    "<p class=\"subtitle\">Costs &amp; outcomes count statistically significant changes (CI strictly outside 0) vs. uncertain; CE counts reflect CE_Classification.</p>",
    "<div class=\"tab-bar\">",
    "  <button type=\"button\" class=\"tab-btn active\" onclick=\"showTab('pf_cat', this)\">1. By PF Category</button>",
    "  <button type=\"button\" class=\"tab-btn\" onclick=\"showTab('pf_subcat', this)\">2. By PF Cat &amp; Sub-cat</button>",
    "  <button type=\"button\" class=\"tab-btn\" onclick=\"showTab('pf_interven', this)\">3. By PF Cat, Sub-cat &amp; Intervention</button>",
    "</div>",
    "",
    "<div id=\"pf_cat\" class=\"tab-panel active\">",
    "<h3>Summary by PF Category</h3>",
    "",
    "```{r dt_cat}",
    "make_dt(sum_ls$by_pf_cat)",
    "```",
    "",
    "</div>",
    "<div id=\"pf_subcat\" class=\"tab-panel\">",
    "<h3>Summary by PF Category &amp; Sub-category</h3>",
    "",
    "```{r dt_subcat}",
    "make_dt(sum_ls$by_pf_subcat)",
    "```",
    "",
    "</div>",
    "<div id=\"pf_interven\" class=\"tab-panel\">",
    "<h3>Summary by PF Category, Sub-category &amp; Intervention</h3>",
    "",
    "```{r dt_interven}",
    "make_dt(sum_ls$by_pf_subcat_intervention)",
    "```",
    "",
    "</div>",
    "<script>",
    "function showTab(tabId, btnEl) {",
    "  document.querySelectorAll('.tab-panel').forEach(function(el) { el.classList.remove('active'); });",
    "  document.querySelectorAll('.tab-btn').forEach(function(el) { el.classList.remove('active'); });",
    "  var activePanel = document.getElementById(tabId);",
    "  activePanel.classList.add('active');",
    "  btnEl.classList.add('active');",
    "  window.dispatchEvent(new Event('resize'));",
    "  if (window.jQuery && jQuery.fn.dataTable) {",
    "    jQuery.fn.dataTable.tables({ visible: true, api: true }).columns.adjust().draw(false);",
    "  }",
    "}",
    "</script>"
  )

  writeLines(rmd_lines_chr, tmp_rmd_1L_chr)

  rmarkdown::render(
    input             = tmp_rmd_1L_chr,
    output_file       = basename(tmp_html_1L_chr),
    output_dir        = tmp_dir_1L_chr,
    intermediates_dir = tmp_dir_1L_chr,
    knit_root_dir     = tmp_dir_1L_chr,
    quiet             = TRUE,
    envir             = new.env(parent = globalenv())
  )

  html_target_1L_chr <- file.path(
    config_ls$output_dir_1L_chr,
    paste0(config_ls$batch_id_1L_chr, "_pf_summaries_interactive.html")
  )

  copied_lgl <- file.copy(from = tmp_html_1L_chr, to = html_target_1L_chr, overwrite = TRUE)
  if (!isTRUE(copied_lgl) || !file.exists(html_target_1L_chr)) {
    stop("Failed to copy interactive summary HTML to: ", html_target_1L_chr, call. = FALSE)
  }

  invisible(list(
    summaries_ls = summaries_ls,
    html_path    = html_target_1L_chr
  ))
}

#' Save an R Object Bundle to RDS Creating Parent Directories Automatically
#'
#' @param obj_ls Any R object or list to serialize.
#' @param rds_path_1L Target `.rds` file path.
#'
#' @return Invisibly returns `rds_path_1L`.
#' @export
write_rds_bundle <- function(obj_ls, rds_path_1L) {
  dir.create(dirname(rds_path_1L), recursive = TRUE, showWarnings = FALSE)
  saveRDS(obj_ls, rds_path_1L)
  invisible(rds_path_1L)
}

#' Write footnote listing included services and supports beneath a subsection table
#'
#' @param sub_tb Subset of `menu_tb` for a single Intervention Type.
#' @param fn_labels_chr Character vector of row footnote labels.
#' @return Invisibly returns `NULL`.
#' @export
write_row_interventions_note <- function(sub_tb, fn_labels_chr) {
  valid_idx <- which(!is.na(fn_labels_chr) & nzchar(trimws(fn_labels_chr)))
  if (length(valid_idx) == 0L) return(invisible(NULL))

  entries_chr <- vapply(valid_idx, function(i) {
    raw_lbl_1L <- trimws(as.character(fn_labels_chr[i]))
    tag_1L     <- if (grepl("^\\(.*\\)$", raw_lbl_1L)) raw_lbl_1L else paste0("(", raw_lbl_1L, ")")
    desc_1L    <- as.character(sub_tb[["Specific_Interventions"]][i])
    parts_chr  <- trimws(unlist(strsplit(desc_1L, "||", fixed = TRUE)))
    parts_chr  <- gsub("[\r\n]+", " ", parts_chr)
    parts_chr  <- unique(parts_chr[nzchar(parts_chr) & !parts_chr %in% c("\u2014", "-", "NA")])
    if (length(parts_chr) == 0L) return(NA_character_)
    sprintf("%s %s", tag_1L, paste(parts_chr, collapse = "; "))
  }, character(1L))

  entries_chr <- entries_chr[!is.na(entries_chr)]
  if (length(entries_chr) == 0L) return(invisible(NULL))

  cat(sprintf(
    "\n\n*Note \u2014 Included services and supports:* %s\n\n",
    paste(entries_chr, collapse = " | ")
  ))
  invisible(NULL)
}



#' Save a Self-Contained HTML Widget Safely Across Nested Paths
#'
#' Writes via a temporary `.html` file before copying to `file_path_1L` so
#' Pandoc self-contained bundling succeeds without changing the working directory.
#'
#' @param dt_widget An `htmlwidget` object (e.g., from [DT::datatable()]).
#' @param file_path_1L Destination `.html` file path.
#' @param title_1L Optional HTML `<title>` passed to [htmlwidgets::saveWidget()].
#'
#' @return Invisibly returns normalized `file_path_1L`.
#' @keywords internal
write_selfcontained_html <- function(dt_widget, file_path_1L, title_1L = "htmlwidget") {
  out_dir <- dirname(file_path_1L)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  tmp_html_1L <- tempfile(pattern = "compendium_widget_", fileext = ".html")
  on.exit(unlink(tmp_html_1L, force = TRUE), add = TRUE)

  htmlwidgets::saveWidget(
    widget        = dt_widget,
    file          = tmp_html_1L,
    selfcontained = TRUE,
    title         = title_1L
  )

  copied_lgl <- file.copy(from = tmp_html_1L, to = file_path_1L, overwrite = TRUE)
  if (!isTRUE(copied_lgl) || !file.exists(file_path_1L)) {
    stop("Failed to write self-contained HTML widget to: ", file_path_1L, call. = FALSE)
  }

  invisible(normalizePath(file_path_1L, mustWork = FALSE))
}

#' Build a Colour-Coded DT Datatable for Classified Value Catalogue Tables
#'
#' @param report_tb Styled tibble from [make_styled_9col_tb()] or [make_styled_html_tb()].
#' @param hidden_cols_chr Character vector of helper shading column names to hide.
#'
#' @return A configured `DT::datatable` widget.
#' @keywords internal
write_styled_catalogue_dt <- function(
    report_tb,
    hidden_cols_chr = c(".cost_shade", ".out_shade", ".ce_shade")
) {
  hidden_idx_vec <- which(names(report_tb) %in% hidden_cols_chr) - 1L
  col_defs_ls <- if (length(hidden_idx_vec) > 0L) {
    list(list(visible = FALSE, targets = hidden_idx_vec))
  } else {
    list()
  }

  DT::datatable(
    report_tb,
    filter     = "top",
    extensions = "Buttons",
    options    = list(
      pageLength = 25,
      dom        = "Bfrtip",
      buttons    = list("copy", "csv", "excel", "colvis"),
      scrollX    = TRUE,
      columnDefs = col_defs_ls
    ),
    rownames   = FALSE
  ) %>%
    DT::formatStyle(
      "Cost",
      valueColumns    = ".cost_shade",
      backgroundColor = DT::styleEqual(c("green_high", "red_high", "none"), c("#bbf7d0", "#fecaca", NA)),
      color           = DT::styleEqual(c("green_high", "red_high", "none"), c("#14532d", "#7f1d1d", NA)),
      fontWeight      = DT::styleEqual(c("green_high", "red_high", "none"), c("600", "600", "400"))
    ) %>%
    DT::formatStyle(
      "Outcome",
      valueColumns    = ".out_shade",
      backgroundColor = DT::styleEqual(c("green_high", "red_high", "none"), c("#bbf7d0", "#fecaca", NA)),
      color           = DT::styleEqual(c("green_high", "red_high", "none"), c("#14532d", "#7f1d1d", NA)),
      fontWeight      = DT::styleEqual(c("green_high", "red_high", "none"), c("600", "600", "400"))
    ) %>%
    DT::formatStyle(
      "Cost_Effectiveness_Result",
      valueColumns    = ".ce_shade",
      backgroundColor = DT::styleEqual(
        c("green_high", "green_mod", "red_high", "red_mod", "none"),
        c("#bbf7d0", "#dcfce7", "#fecaca", "#fee2e2", NA)
      ),
      color           = DT::styleEqual(
        c("green_high", "green_mod", "red_high", "red_mod", "none"),
        c("#14532d", "#166534", "#7f1d1d", "#991b1b", NA)
      ),
      fontWeight      = DT::styleEqual(
        c("green_high", "green_mod", "red_high", "red_mod", "none"),
        c("700", "600", "700", "500", "400")
      )
    )
}

#' Build and export one standalone HTML validation report (library-ready entry point)
#' @param cohort_ls Locked cohort results list (`classified_tb` + optional `pipe_ls`) or bare tibble.
#' @param out_html_1L_chr Destination `.html` file path.
#' @param cohort_label_1L_chr Display cohort title (e.g., `"International"`).
#' @param cohort_tag_1L_chr Short export tag for CSV/Excel buttons (e.g., `"INTL"`).
#' @param manual_notes_tb Optional project-specific review notes tibble for Tab 2.
#' @param prio_subset_ls Optional priority-perspective subset object.
#' @param prio_subset_lbl_1L_chr Optional column label for `prio_subset_ls`.
#' @param prev_obj Optional prior baseline object for Tab 6 diffing.
#' @param extra_changes_tb Optional manual change-history rows for Tab 6.
#' @param default_tier_1L_chr Opening record-set tier (`"interv"`, `"primary"`, `"priority"`, `"all"`).
#' @param persp_priority_chr Permutation of `c("Societal", "Healthcare", "Payer")`.
#' @param exclude_arm_fn Predicate function for out-of-scope arms (`NULL` to disable).
#' @param exclude_reason_1L_chr Audit label shown on Tab 5B for excluded rows.
#' @param exclude_issue_type_1L_chr Issue type shown on Tab 2 for excluded rows.
#' @param exclude_lbl_1L_chr Short noun phrase used in overview text and tooltips.
#' @param gt_high_not_ce_1L_lgl Logical; score point estimates above `t_high_1L` as `Not CE`.
#' @param t_low_1L Lower WTP threshold (default `64000`).
#' @param t_high_1L Upper WTP threshold (default `96000`).
#' @param prob_cut_1L Minimum CE probability cut-off (default `0.60`).
#' @param currency_sym_1L_chr Currency display symbol (default `"A$"`).
#' @param target_curr_1L_chr Target currency code (default `"AUD"`).
#' @param target_yr_1L_chr Target price year (default `"2024"`).
#' @param roi_judgement_lbl_1L_chr Verdict label for ROI/BCR > 1 without CI/probability.
#' @param verdict_short_map_chr Optional short verdict regex-to-label map.
#' @param raw_sum_col_1L_chr Raw summary extract column name in `visual_compare_tb`.
#' @param flag_citation_diffs_1L_lgl Logical; auto-flag metadata vs. source citation mismatches.
#' @param extra_tips_ls Optional tooltip overrides/additions.
#' @param forbid_dir_1L_chr Optional protected directory path passed to `assert_external_output_dir()`
#'   (defaults to `getwd()`; pass `NULL` to allow writing anywhere).
#' @param manuscript_summary_tb Optional explicit reviewer `summary` tibble for Tab 9 (auto-detected
#'   from `cohort_ls[["pipe_ls"]][["updated_inputs_ls"]][["summary"]]` when `NULL`).
#' @param manuscript_non_clinical_lbl_1L_chr Display label for non-clinical settings on Tab 9
#'   (e.g., `"Community"` for AUS or `"Non-clinical"` for INTL).
#' @param manuscript_interv_rename_chr Optional named character vector of intervention display renames.
#' @param manuscript_interv_order_chr Optional character vector specifying intervention row order.
#' @param manuscript_include_grand_total_1L_lgl Logical; append a grand-total row to the mirrored table.
#' @param manuscript_snapshot_tb Optional frozen reviewer Word-table snapshot tibble for Tab 9B drift checks.
#' @param manuscript_snapshot_lbl_1L_chr Display label for `manuscript_snapshot_tb` on Tab 9B.
#' @param manuscript_reconcile_tiers_chr Pipeline tiers reconciled against the summary mirror on Tab 9C
#'   (subset of `c("interv", "primary", "priority", "all")`).
#' @param manuscript_triage_tb Optional snapshot triage annotation tibble for Tab 9C
#'   (requires both `summary_row_idx` and `Study_ID`).
#' @param manuscript_footnotes_chr Optional character vector of footnotes rendered under Tab 9A.
#' @param manuscript_notes_cols_chr Optional explicit summary-sheet columns to scan on Tab 9D.
#' @return Named list with `path` and `report_ls`.
#' @export
write_validation_report_html <- function(cohort_ls,
                                         out_html_1L_chr,
                                         cohort_label_1L_chr,
                                         cohort_tag_1L_chr                     = toupper(substr(cohort_label_1L_chr, 1L, 4L)),
                                         manual_notes_tb                       = NULL,
                                         prio_subset_ls                        = NULL,
                                         prio_subset_lbl_1L_chr                = NULL,
                                         prev_obj                              = NULL,
                                         extra_changes_tb                      = NULL,
                                         default_tier_1L_chr                   = "interv",
                                         persp_priority_chr                    = c("Societal", "Healthcare", "Payer"),
                                         exclude_arm_fn                        = calculate_med_only_arm_lgl,
                                         exclude_reason_1L_chr                 = "Excluded: medication-only intervention (out of scope)",
                                         exclude_issue_type_1L_chr             = "Medication-only intervention (excluded)",
                                         exclude_lbl_1L_chr                    = "medication-only interventions",
                                         gt_high_not_ce_1L_lgl                 = FALSE,
                                         t_low_1L                              = 64000,
                                         t_high_1L                             = 96000,
                                         prob_cut_1L                           = 0.60,
                                         currency_sym_1L_chr                   = paste0("A", intToUtf8(36L)),
                                         target_curr_1L_chr                    = "AUD",
                                         target_yr_1L_chr                      = "2024",
                                         roi_judgement_lbl_1L_chr              = "ROI > 1 (Judgement call)",
                                         verdict_short_map_chr                 = c(
                                           "read paper and make judgement call" = "ROI > 1 (Judgement call)"
                                         ),
                                         raw_sum_col_1L_chr                    = "Raw_Sum_CE_2024",
                                         flag_citation_diffs_1L_lgl            = TRUE,
                                         extra_tips_ls                         = NULL,
                                         forbid_dir_1L_chr                     = getwd(),
                                         manuscript_summary_tb                 = NULL,
                                         manuscript_non_clinical_lbl_1L_chr    = "Non-clinical",
                                         manuscript_interv_rename_chr          = NULL,
                                         manuscript_interv_order_chr           = NULL,
                                         manuscript_include_grand_total_1L_lgl = TRUE,
                                         manuscript_snapshot_tb                = NULL,
                                         manuscript_snapshot_lbl_1L_chr        = "Reviewer Word manuscript table",
                                         manuscript_reconcile_tiers_chr        = c("interv", "primary"),
                                         manuscript_triage_tb                  = NULL,
                                         manuscript_footnotes_chr              = NULL,
                                         manuscript_notes_cols_chr             = NULL) {
  assert_html_review_deps()
  out_dir_abs <- assert_external_output_dir(dirname(out_html_1L_chr), forbid_dir_1L_chr = forbid_dir_1L_chr)
  out_file_1L <- file.path(out_dir_abs, basename(out_html_1L_chr))

  report_ls <- make_cohort_report_ls(
    cohort_label_1L_chr                   = cohort_label_1L_chr,
    cohort_ls                             = cohort_ls,
    cohort_tag_1L_chr                     = cohort_tag_1L_chr,
    manual_notes_tb                       = manual_notes_tb,
    prio_subset_ls                        = prio_subset_ls,
    prio_subset_lbl_1L_chr                = prio_subset_lbl_1L_chr,
    prev_obj                              = prev_obj,
    extra_changes_tb                      = extra_changes_tb,
    default_tier_1L_chr                   = default_tier_1L_chr,
    persp_priority_chr                    = persp_priority_chr,
    exclude_arm_fn                        = exclude_arm_fn,
    exclude_reason_1L_chr                 = exclude_reason_1L_chr,
    exclude_issue_type_1L_chr             = exclude_issue_type_1L_chr,
    exclude_lbl_1L_chr                    = exclude_lbl_1L_chr,
    gt_high_not_ce_1L_lgl                 = gt_high_not_ce_1L_lgl,
    t_low_1L                              = t_low_1L,
    t_high_1L                             = t_high_1L,
    prob_cut_1L                           = prob_cut_1L,
    currency_sym_1L_chr                   = currency_sym_1L_chr,
    target_curr_1L_chr                    = target_curr_1L_chr,
    target_yr_1L_chr                      = target_yr_1L_chr,
    roi_judgement_lbl_1L_chr              = roi_judgement_lbl_1L_chr,
    verdict_short_map_chr                 = verdict_short_map_chr,
    raw_sum_col_1L_chr                    = raw_sum_col_1L_chr,
    flag_citation_diffs_1L_lgl            = flag_citation_diffs_1L_lgl,
    extra_tips_ls                         = extra_tips_ls,
    manuscript_summary_tb                 = manuscript_summary_tb,
    manuscript_non_clinical_lbl_1L_chr    = manuscript_non_clinical_lbl_1L_chr,
    manuscript_interv_rename_chr          = manuscript_interv_rename_chr,
    manuscript_interv_order_chr           = manuscript_interv_order_chr,
    manuscript_include_grand_total_1L_lgl = manuscript_include_grand_total_1L_lgl,
    manuscript_snapshot_tb                = manuscript_snapshot_tb,
    manuscript_snapshot_lbl_1L_chr        = manuscript_snapshot_lbl_1L_chr,
    manuscript_reconcile_tiers_chr        = manuscript_reconcile_tiers_chr,
    manuscript_triage_tb                  = manuscript_triage_tb,
    manuscript_footnotes_chr              = manuscript_footnotes_chr,
    manuscript_notes_cols_chr             = manuscript_notes_cols_chr
  )

  out_path <- knit_cohort_review_html(report_ls, out_file_1L)
  list(path = out_path, report_ls = report_ls)
}

#' Export Reports 1-3 as a reviewer-ready Excel action log
#'
#' @param out_xlsx_1L_chr Destination .xlsx path.
#' @param lineage_tb Output of make_input_lineage_diff_tb() (optional).
#' @param attrition_tb Combined make_stage_attrition_tb() output.
#' @param qa_flags_tb Combined make_data_qa_flags_tb() output.
#' @param contradictions_tb Combined make_algo_reviewer_diff_tb() output.
#' @param policy_grid_ls Output of make_policy_grid_ls().
#' @return Invisibly returns out_xlsx_1L_chr.
#' @export
write_validation_workbook <- function(out_xlsx_1L_chr,
                                       lineage_tb = NULL,
                                       attrition_tb = NULL,
                                       qa_flags_tb = NULL,
                                       contradictions_tb = NULL,
                                       policy_grid_ls = NULL) {
  add_log_cols <- function(df) {
    if (is.null(df)) return(NULL)
    df |> dplyr::mutate(Author_Response = "", Action_Taken = "", Status = "Open")
  }

  sheets_ls <- Filter(Negate(is.null), list(
    R1_Lineage_Diff    = add_log_cols(lineage_tb),
    R1_Stage_Attrition = add_log_cols(attrition_tb),
    R2_Data_QA_Flags   = add_log_cols(qa_flags_tb),
    R2_Contradictions  = add_log_cols(contradictions_tb),
    R3_Policy_Envelope = if (!is.null(policy_grid_ls)) policy_grid_ls$summary_tb else NULL,
    R3_WTP_Sweep       = if (!is.null(policy_grid_ls)) policy_grid_ls$wtp_sweep_tb else NULL,
    R3_WTA_Excluded = if (!is.null(policy_grid_ls)) policy_grid_ls$wta_rows_tb else NULL
  ))

  out_dir <- dirname(out_xlsx_1L_chr)
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  }


  if (requireNamespace("openxlsx", quietly = TRUE)) {
    openxlsx::write.xlsx(sheets_ls, file = out_xlsx_1L_chr, overwrite = TRUE)
  } else if (requireNamespace("writexl", quietly = TRUE)) {
    writexl::write_xlsx(sheets_ls, path = out_xlsx_1L_chr)
  } else {
    stop("Install 'openxlsx' or 'writexl' to export the validation workbook.", call. = FALSE)
  }
  if (!file.exists(out_xlsx_1L_chr)) {
    stop("Failed to write validation workbook: ", out_xlsx_1L_chr, call. = FALSE)
  }
  invisible(out_xlsx_1L_chr)
}

#' Render the Value Catalogue `.docx` Report
#' @export
write_value_catalogue_docx <- function(
    aus_hq_tb,
    itl_hq_tb,
    eff_long_tb,
    codebook_tb                   = NULL,
    nc_xlsx_1L                    = NULL,
    name_map_csv_1L               = NULL,
    conflict_policy_1L_chr        = "drop",
    algo_verdict_col_1L_chr       = "CE_Algo_Fixed",
    marginal_ce_policy_1L_chr     = "strict",
    conflict_scope_1L_chr         = "comparison",
    apply_conflict_to_intl_1L_lgl = TRUE,
    rmd_template_1L               = "inst/rmd/value_catalogue.Rmd",
    target_docx_1L,
    out_dir_1L,
    out_file_1L                   = "value_catalogue.docx",
    heading_shift_1L_int          = 0L,
    caption_style_1L_chr          = "Caption",
    table_pre_label_1L_chr        = "Table ",
    table_post_label_1L_chr       = ": ",
    table_font_1L_chr             = "Arial Narrow",
    table_header_bg_1L_chr        = "#00384E",
    mar_lr_in_dbl                 = 0.60,
    mar_tb_in_dbl                 = 0.55,
    landscape_1L_lgl              = FALSE,
    drop_excluded_1L_lgl          = TRUE,
    repeat_multi_pf_pages_1L_lgl  = FALSE
) {
  stopifnot(file.exists(rmd_template_1L), file.exists(target_docx_1L))
  dir.create(out_dir_1L, recursive = TRUE, showWarnings = FALSE)

  if (!is.null(name_map_csv_1L) && !file.exists(name_map_csv_1L)) {
    utils::write.csv(make_vc_name_map_tb(), name_map_csv_1L, row.names = FALSE, na = "")
  }
  name_map_tb <- make_vc_name_map_tb(override_csv_1L = name_map_csv_1L)

  vc_ls <- make_value_catalogue_bundle_ls(
    aus_hq_tb                     = aus_hq_tb,
    itl_hq_tb                     = itl_hq_tb,
    eff_long_tb                   = eff_long_tb,
    codebook_tb                   = codebook_tb,
    nc_xlsx_1L                    = nc_xlsx_1L,
    name_map_tb                   = name_map_tb,
    conflict_policy_1L_chr        = conflict_policy_1L_chr,
    algo_verdict_col_1L_chr       = algo_verdict_col_1L_chr,
    marginal_ce_policy_1L_chr     = marginal_ce_policy_1L_chr,
    conflict_scope_1L_chr         = conflict_scope_1L_chr,
    apply_conflict_to_intl_1L_lgl = apply_conflict_to_intl_1L_lgl,
    drop_excluded_1L_lgl          = drop_excluded_1L_lgl,
    repeat_multi_pf_pages_1L_lgl  = repeat_multi_pf_pages_1L_lgl
  )

  bundle_out_1L <- file.path(out_dir_1L, "06_value_catalogue_bundle_ls.rds")
  saveRDS(vc_ls, bundle_out_1L)

  conflicts_tb <- vc_ls[["conflicts_dropped_tb"]]
  if (is.data.frame(conflicts_tb) && nrow(conflicts_tb) > 0L) {
    utils::write.csv(
      conflicts_tb,
      file.path(out_dir_1L, "vc_conflicts_dropped.csv"),
      row.names = FALSE, na = ""
    )
  }

  cat("=== Value Catalogue Audit ===\n")
  print(vc_ls[["audit_ls"]])

  ref_docx_1L <- file.path(out_dir_1L, "vc_ref.docx")
  make_embed_ref_docx(
    target_docx_1L   = target_docx_1L,
    ref_out_1L       = ref_docx_1L,
    landscape_1L_lgl = landscape_1L_lgl
  )

  page_w_dbl  <- if (isTRUE(landscape_1L_lgl)) 11.693 else 8.268
  table_w_dbl <- round(page_w_dbl - 2 * mar_lr_in_dbl - 0.03, 2)

  p_args <- if (as.integer(heading_shift_1L_int) != 0L) {
    paste0("--shift-heading-level-by=", as.integer(heading_shift_1L_int))
  } else {
    character(0)
  }

  out_path_1L <- rmarkdown::render(
    input         = rmd_template_1L,
    output_format = rmarkdown::word_document(
      reference_docx = ref_docx_1L,
      toc            = FALSE,
      pandoc_args    = p_args
    ),
    output_file   = out_file_1L,
    output_dir    = out_dir_1L,
    params        = list(
      bundle_rds_1L                 = normalizePath(bundle_out_1L, winslash = "/", mustWork = TRUE),
      include_table_captions_1L_lgl = TRUE,
      caption_style_1L_chr          = caption_style_1L_chr,
      table_pre_label_1L_chr        = table_pre_label_1L_chr,
      table_post_label_1L_chr       = table_post_label_1L_chr,
      table_font_1L_chr             = table_font_1L_chr,
      table_header_bg_1L_chr        = table_header_bg_1L_chr,
      table_width_in_dbl            = table_w_dbl,
      nya_label_1L_chr              = "Not yet assessed (NYA)"
    ),
    quiet         = FALSE
  )

  update_docx_page_orientation(
    docx_path_1L     = out_path_1L,
    landscape_1L_lgl = landscape_1L_lgl,
    mar_lr_in_dbl    = mar_lr_in_dbl,
    mar_tb_in_dbl    = mar_tb_in_dbl
  )

  n_pr <- update_vc_pageref_and_fields(out_path_1L)
  cat(sprintf("Wired %d live Word PAGEREF fields and enabled w:updateFields.\n", n_pr))
  print(officer::docx_dim(officer::read_docx(out_path_1L)))
  invisible(out_path_1L)
}

#' Export Full Value Catalogue Pipeline CSV, RDS, HTML, and PF Summary Deliverables
#'
#' @param classified_tb Classified catalogue tibble.
#' @param summary_tb Summary counts tibble.
#' @param config_ls Pipeline configuration list from [make_vc_pipeline_config_ls()].
#'
#' @return Invisibly returns the main catalogue HTML path with attributes
#'   `pf_summaries_html_path` and `pf_summaries_ls`.
#' @export
write_vc_pipeline_outputs <- function(classified_tb, summary_tb, config_ls) {
  export_tb <- make_export_catalogue_tb(classified_tb)

  write_ce_classified_out(
    classified_tb  = export_tb,
    summary_tb     = summary_tb,
    out_dir_1L_chr = config_ls$output_dir_1L_chr,
    prefix_1L_chr  = paste0(config_ls$export_prefix_1L_chr, "_", config_ls$batch_id_1L_chr)
  )

  report_tb <- make_styled_html_tb(classified_tb)
  dt_widget <- write_styled_catalogue_dt(
    report_tb       = report_tb,
    hidden_cols_chr = c(".cost_shade", ".out_shade", ".ce_shade")
  )

  html_path_1L_chr <- file.path(
    config_ls$output_dir_1L_chr,
    paste0(config_ls$batch_id_1L_chr, "_", config_ls$html_file_name_1L_chr)
  )
  write_selfcontained_html(dt_widget = dt_widget, file_path_1L = html_path_1L_chr)

  pf_summaries_out_ls <- write_pf_summaries_outputs(
    classified_tb = classified_tb,
    config_ls     = config_ls
  )

  invisible(structure(
    html_path_1L_chr,
    pf_summaries_html_path = pf_summaries_out_ls$html_path,
    pf_summaries_ls        = pf_summaries_out_ls$summaries_ls
  ))
}

#' Write Standalone Interactive Visual QA Comparison HTML Report
#'
#' @param visual_compare_tb Visual comparison tibble from [make_visual_compare_tb()].
#' @param file_path_chr Destination `.html` file path.
#' @param target_currency_chr Target currency code shown in the banner and title.
#' @param target_price_year_int Target price year shown in the banner and title.
#' @param open_browser_lgl Logical scalar; if `TRUE`, opens the saved HTML file in a browser.
#'
#' @return Invisibly returns the normalized output file path.
#' @export
write_visual_compare_html <- function(
    visual_compare_tb,
    file_path_chr         = "visual_compare_interactive.html",
    target_currency_chr   = "AUD",
    target_price_year_int = 2024L,
    open_browser_lgl      = TRUE
) {
  vc_dt <- make_visual_compare_dt(
    visual_compare_tb     = visual_compare_tb,
    include_guide_lgl     = TRUE,
    target_currency_chr   = target_currency_chr,
    target_price_year_int = target_price_year_int
  )

  full_path <- write_selfcontained_html(
    dt_widget    = vc_dt,
    file_path_1L = file_path_chr,
    title_1L     = sprintf("HE Extraction & Harmonisation Visual QA (%d %s)", target_price_year_int, target_currency_chr)
  )

  message("Saved standalone interactive QA report to: ", full_path)
  if (isTRUE(open_browser_lgl)) utils::browseURL(full_path)
  invisible(full_path)
}
