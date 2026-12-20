#' Make a search report locating scripts and data files for required R objects
#' @param repo_dir_1L_chr Path to the root folder of your repository.
#' @param data_objects_chr Character vector of data/config object names to locate.
#' @param function_names_chr Character vector of function names to locate.
#' @param extra_data_pattern_1L_chr Regex matching candidate saved data/cache filenames.
#' @param include_refs_1L_lgl Logical; if `TRUE`, also record lines referencing objects
#'   that have no `<-` / `<<-` / `assign()` definition found in scripts.
#' @param check_history_1L_lgl Logical; if `TRUE`, scan repo/HOME `.Rhistory` for recent
#'   commands creating or loading the missing data objects.
#' @return Named list with `definitions_df`, `io_calls_df`, `references_df`,
#'   `data_files_chr`, `missing_chr`, and `history_hits_chr`.
make_repo_object_search_ls <- function(
    repo_dir_1L_chr = ".",
    data_objects_chr = c(
      "aus_rev_allp", "intl_fix3",
      "aus_ms_ls", "intl_ms_ls",
      "aus_ms_snapshot_tb", "intl_ms_snapshot_tb",
      "aus_snap_cmp_ls", "intl_snap_cmp_ls",
      "intl_triage_lookup_tb",
      "aus_interv_rename_chr", "aus_interv_order_chr",
      "intl_interv_rename_chr", "intl_interv_order_chr",
      "ms_footnotes_shared_chr"
    ),
    function_names_chr = c(
      "write_validation_report_html",
      "knit_cohort_review_html",
      "make_cohort_report_ls",
      "make_cohort_manuscript_ls",
      "make_manuscript_summary_notes_ls",
      "add_manuscript_triage_tb",
      "make_manuscript_mirror_ls",
      "make_manuscript_snapshot_ls",
      "make_manuscript_reconciliation_ls",
      "reconcile_manuscript_vs_report_ls",
      "make_manuscript_table_html",
      "make_reviewer_rmd_chr",
      "add_official_ce_qa_tb",
      "transform_reviewer_base_tb",
      "make_change_history_tb",
      "calculate_med_only_arm_lgl",
      "make_pill_filter_bar_html",
      "make_reviewer_dt",
      "make_kpi_cards_html",
      "make_reviewer_assets_html",
      "assert_html_review_deps",
      "assert_external_output_dir"
    ),
    extra_data_pattern_1L_chr = "(aus|intl|rev|fix|snap|triage|manuscript|valid|cohort|summary)",
    include_refs_1L_lgl       = TRUE,
    check_history_1L_lgl      = TRUE
) {
  repo_abs_1L_chr <- normalizePath(repo_dir_1L_chr, winslash = "/", mustWork = FALSE)
  if (!dir.exists(repo_abs_1L_chr)) {
    stop("`repo_dir_1L_chr` does not exist: ", repo_abs_1L_chr, call. = FALSE)
  }

  skip_dir_pat_1L_chr <- "/(renv|packrat|\\.git|\\.Rproj\\.user|node_modules|rsconnect)(/|$)"
  skip_dir_pat_1L_chr <- gsub("\\$", intToUtf8(36L), skip_dir_pat_1L_chr, fixed = TRUE)

  all_files_chr <- list.files(
    repo_abs_1L_chr,
    recursive  = TRUE,
    full.names = TRUE,
    all.files  = FALSE
  )
  all_files_chr <- normalizePath(all_files_chr, winslash = "/", mustWork = FALSE)
  all_files_chr <- all_files_chr[!grepl(skip_dir_pat_1L_chr, all_files_chr)]

  script_files_chr <- all_files_chr[grepl("\\.(R|Rmd|qmd|Rnw)\\z", all_files_chr, ignore.case = TRUE, perl = TRUE)]
  data_files_chr   <- all_files_chr[grepl("\\.(rds|rda|RData|xlsx|xls|docx)\\z", all_files_chr, ignore.case = TRUE, perl = TRUE)]
  data_files_chr   <- data_files_chr[grepl(extra_data_pattern_1L_chr, basename(data_files_chr), ignore.case = TRUE)]

  rel_path_chr <- function(paths_chr) {
    sub(paste0("^", gsub("([^[:alnum:]_])", "\\\\\\1", repo_abs_1L_chr, perl = TRUE), "/?"), "", paths_chr, perl = TRUE)
  }

  if (length(script_files_chr) == 0L) {
    message("No .R/.Rmd/.qmd/.Rnw files found under: ", repo_abs_1L_chr, " (check `repo_dir_1L_chr`).")
  }

  # Read each script once into memory
  file_lines_ls <- stats::setNames(
    lapply(script_files_chr, function(fp_1L_chr) {
      tryCatch(readLines(fp_1L_chr, warn = FALSE, encoding = "UTF-8"), error = function(e) character(0L))
    }),
    rel_path_chr(script_files_chr)
  )

  targets_df <- data.frame(
    Target = c(data_objects_chr, function_names_chr),
    Kind   = c(rep("Data/Config", length(data_objects_chr)), rep("Function", length(function_names_chr))),
    stringsAsFactors = FALSE
  )

  def_rows_ls <- list()
  io_rows_ls  <- list()
  ref_rows_ls <- list()

  for (idx_1L_int in seq_len(nrow(targets_df))) {
    nm_1L_chr   <- targets_df[["Target"]][idx_1L_int]
    kind_1L_chr <- targets_df[["Kind"]][idx_1L_int]
    esc_1L_chr  <- gsub("([^[:alnum:]_])", "\\\\\\1", nm_1L_chr, perl = TRUE)

    def_pat_1L_chr <- paste0(
      "(?<![[:alnum:]_.])", esc_1L_chr, "(?![[:alnum:]_.])\\s*(<-|<<-)",
      "|\\bassign\\s*\\(\\s*[\"']", esc_1L_chr, "[\"']"
    )
    io_pat_1L_chr <- paste0(
      "\\b(saveRDS|readRDS|save|load|qsave|qread)\\s*\\(.*(?<![[:alnum:]_.])",
      esc_1L_chr, "(?![[:alnum:]_.])"
    )
    ref_pat_1L_chr <- paste0("(?<![[:alnum:]_.])", esc_1L_chr, "(?![[:alnum:]_.])")

    found_def_1L_lgl <- FALSE

    for (rel_1L_chr in names(file_lines_ls)) {
      lines_chr <- file_lines_ls[[rel_1L_chr]]
      if (length(lines_chr) == 0L) next

      # Ignore pure comment lines for defs and IO calls
      code_mask_lgl <- !grepl("^\\s*#", lines_chr)

      def_idx_int <- which(code_mask_lgl & grepl(def_pat_1L_chr, lines_chr, perl = TRUE))
      if (length(def_idx_int) > 0L) {
        found_def_1L_lgl <- TRUE
        def_rows_ls[[length(def_rows_ls) + 1L]] <- data.frame(
          Kind    = rep(kind_1L_chr, length(def_idx_int)),
          Target  = rep(nm_1L_chr, length(def_idx_int)),
          File    = rep(rel_1L_chr, length(def_idx_int)),
          Line    = def_idx_int,
          Snippet = substr(trimws(lines_chr[def_idx_int]), 1L, 110L),
          stringsAsFactors = FALSE
        )
      }

      if (identical(kind_1L_chr, "Data/Config")) {
        io_idx_int <- which(code_mask_lgl & grepl(io_pat_1L_chr, lines_chr, perl = TRUE))
        if (length(io_idx_int) > 0L) {
          io_rows_ls[[length(io_rows_ls) + 1L]] <- data.frame(
            Target  = rep(nm_1L_chr, length(io_idx_int)),
            File    = rep(rel_1L_chr, length(io_idx_int)),
            Line    = io_idx_int,
            Snippet = substr(trimws(lines_chr[io_idx_int]), 1L, 110L),
            stringsAsFactors = FALSE
          )
        }
      }

      if (isTRUE(include_refs_1L_lgl) && !found_def_1L_lgl && identical(kind_1L_chr, "Data/Config")) {
        ref_idx_int <- which(code_mask_lgl & grepl(ref_pat_1L_chr, lines_chr, perl = TRUE))
        if (length(ref_idx_int) > 0L) {
          keep_ref_int <- utils::head(ref_idx_int, 5L)
          ref_rows_ls[[length(ref_rows_ls) + 1L]] <- data.frame(
            Target  = rep(nm_1L_chr, length(keep_ref_int)),
            File    = rep(rel_1L_chr, length(keep_ref_int)),
            Line    = keep_ref_int,
            Snippet = substr(trimws(lines_chr[keep_ref_int]), 1L, 110L),
            stringsAsFactors = FALSE
          )
        }
      }
    }
  }

  empty_def_df <- data.frame(Kind = character(0L), Target = character(0L), File = character(0L), Line = integer(0L), Snippet = character(0L), stringsAsFactors = FALSE)
  empty_io_df  <- data.frame(Target = character(0L), File = character(0L), Line = integer(0L), Snippet = character(0L), stringsAsFactors = FALSE)

  definitions_df <- if (length(def_rows_ls) > 0L) do.call(rbind, def_rows_ls) else empty_def_df
  io_calls_df    <- if (length(io_rows_ls) > 0L)  do.call(rbind, io_rows_ls)  else empty_io_df
  references_df  <- if (length(ref_rows_ls) > 0L) do.call(rbind, ref_rows_ls) else empty_io_df

  # Drop references for targets that did turn out to have a definition in a later file
  if (nrow(references_df) > 0L && nrow(definitions_df) > 0L) {
    references_df <- references_df[!(references_df[["Target"]] %in% unique(definitions_df[["Target"]])), , drop = FALSE]
  }

  missing_chr <- setdiff(targets_df[["Target"]], unique(definitions_df[["Target"]]))

  # Optional scan of .Rhistory (useful after an unexpected R crash)
  history_hits_chr <- character(0L)
  if (isTRUE(check_history_1L_lgl) && length(data_objects_chr) > 0L) {
    hist_paths_chr <- unique(c(
      file.path(repo_abs_1L_chr, ".Rhistory"),
      file.path(Sys.getenv("HOME"), ".Rhistory")
    ))
    hist_paths_chr <- hist_paths_chr[file.exists(hist_paths_chr)]
    hist_pat_1L_chr <- paste0(
      "(", paste(gsub("([^[:alnum:]_])", "\\\\\\1", data_objects_chr, perl = TRUE), collapse = "|"),
      ")\\s*(<-|<<-)"
    )
    for (hp_1L_chr in hist_paths_chr) {
      h_lines_chr <- tryCatch(readLines(hp_1L_chr, warn = FALSE), error = function(e) character(0L))
      hits_int    <- grep(hist_pat_1L_chr, h_lines_chr, perl = TRUE)
      if (length(hits_int) > 0L) {
        hits_int <- utils::tail(hits_int, 25L)
        history_hits_chr <- c(
          history_hits_chr,
          sprintf("[%s:%d] %s", hp_1L_chr, hits_int, substr(trimws(h_lines_chr[hits_int]), 1L, 120L))
        )
      }
    }
  }

  res_ls <- list(
    repo_dir_1L_chr = repo_abs_1L_chr,
    n_scripts_int   = length(script_files_chr),
    definitions_df  = definitions_df,
    io_calls_df     = io_calls_df,
    references_df   = references_df,
    data_files_chr  = rel_path_chr(data_files_chr),
    missing_chr     = missing_chr,
    history_hits_chr = history_hits_chr
  )

  cat(sprintf("=== Searched %d scripts under: %s ===\n", res_ls[["n_scripts_int"]], repo_abs_1L_chr))

  cat(sprintf("\n--- 1. Definitions found (%d matches) ---\n", nrow(definitions_df)))
  if (nrow(definitions_df) > 0L) print(definitions_df, right = FALSE, row.names = FALSE)

  cat(sprintf("\n--- 2. saveRDS / readRDS / save / load lines (%d matches) ---\n", nrow(io_calls_df)))
  if (nrow(io_calls_df) > 0L) print(io_calls_df, right = FALSE, row.names = FALSE)

  cat(sprintf("\n--- 3. Candidate saved data / source files (%d matches) ---\n", length(res_ls[["data_files_chr"]])))
  if (length(res_ls[["data_files_chr"]]) > 0L) cat(paste0("  ", res_ls[["data_files_chr"]]), sep = "\n")

  cat(sprintf("\n--- 4. Targets with NO definition in scripts (%d) ---\n", length(missing_chr)))
  if (length(missing_chr) > 0L) cat(paste0("  ", missing_chr), sep = "\n")

  if (nrow(references_df) > 0L) {
    cat(sprintf("\n--- 5. References to undefined data objects (%d sample lines) ---\n", nrow(references_df)))
    print(references_df, right = FALSE, row.names = FALSE)
  }

  if (length(history_hits_chr) > 0L) {
    cat(sprintf("\n--- 6. Recent .Rhistory assignments (%d hits) ---\n", length(history_hits_chr)))
    cat(paste0("  ", history_hits_chr), sep = "\n")
  }

  invisible(res_ls)
}

