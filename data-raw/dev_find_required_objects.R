#' Search one or more directories for scripts and saved files for test-report objects
#' @param repo_dirs_chr Character vector of directory paths to search (default `"."`).
#' @param data_objects_chr Character vector of required data/config object names.
#' @param doc_pattern_1L_chr Regex filtering `.xlsx`/`.xls`/`.docx` filenames.
#' @param check_history_1L_lgl Logical; scan `.Rhistory` files for recent creations/loads.
#' @return Invisibly returns a named list with `definitions_df`, `io_calls_df`,
#'   `saved_data_chr`, `source_docs_chr`, `missing_chr`, `references_df`, and
#'   `history_hits_chr`.
find_report_objects_ls <- function(
    repo_dirs_chr = ".",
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
    doc_pattern_1L_chr   = "(aus|intl|rev|fix|snap|triage|manuscript|valid|cohort|summary)",
    check_history_1L_lgl = TRUE
) {
  skip_dir_pat_1L_chr <- "/(renv|packrat|\\.git|\\.Rproj\\.user|node_modules|rsconnect)(?:/|\\z)"

  read_safe_chr <- function(fp_1L_chr) {
    out_chr <- tryCatch(
      readLines(fp_1L_chr, warn = FALSE, encoding = "UTF-8"),
      error = function(e) character(0L)
    )
    if (length(out_chr) == 0L) return(out_chr)
    iconv(out_chr, from = "UTF-8", to = "UTF-8", sub = "")
  }

  esc_regex_chr <- function(x_1L_chr) {
    gsub("([^[:alnum:]_])", "\\\\\\1", x_1L_chr, perl = TRUE)
  }

  script_map_chr  <- character(0L)
  saved_data_chr  <- character(0L)
  source_docs_chr <- character(0L)
  valid_dirs_chr  <- character(0L)

  for (dir_1L_chr in repo_dirs_chr) {
    dir_abs_1L_chr <- normalizePath(dir_1L_chr, winslash = "/", mustWork = FALSE)
    if (!dir.exists(dir_abs_1L_chr)) {
      message("Skipping missing directory: ", dir_abs_1L_chr)
      next
    }
    valid_dirs_chr <- c(valid_dirs_chr, dir_abs_1L_chr)

    files_chr <- list.files(dir_abs_1L_chr, recursive = TRUE, full.names = TRUE, all.files = FALSE)
    files_chr <- normalizePath(files_chr, winslash = "/", mustWork = FALSE)
    files_chr <- files_chr[!grepl(skip_dir_pat_1L_chr, files_chr, perl = TRUE)]

    prefix_pat_1L_chr <- paste0("^", esc_regex_chr(dir_abs_1L_chr), "/?")
    rel_chr <- sub(prefix_pat_1L_chr, "", files_chr, perl = TRUE)
    lbl_chr <- if (length(repo_dirs_chr) > 1L) {
      paste0("[", basename(dir_abs_1L_chr), "] ", rel_chr)
    } else {
      rel_chr
    }

    is_script_lgl <- grepl("\\.(R|Rmd|qmd|Rnw)\\z", files_chr, ignore.case = TRUE, perl = TRUE)
    is_rdata_lgl  <- grepl("\\.(rds|rda|RData|qs)\\z", files_chr, ignore.case = TRUE, perl = TRUE)
    is_doc_lgl    <- grepl("\\.(xlsx|xls|docx)\\z", files_chr, ignore.case = TRUE, perl = TRUE) &
      grepl(doc_pattern_1L_chr, basename(files_chr), ignore.case = TRUE)

    if (any(is_script_lgl)) {
      script_map_chr <- c(script_map_chr, stats::setNames(files_chr[is_script_lgl], lbl_chr[is_script_lgl]))
    }
    if (any(is_rdata_lgl)) saved_data_chr  <- c(saved_data_chr,  lbl_chr[is_rdata_lgl])
    if (any(is_doc_lgl))   source_docs_chr <- c(source_docs_chr, lbl_chr[is_doc_lgl])
  }

  file_lines_ls <- stats::setNames(
    lapply(unname(script_map_chr), read_safe_chr),
    names(script_map_chr)
  )

  def_rows_ls <- list()
  io_rows_ls  <- list()
  ref_rows_ls <- list()

  for (nm_1L_chr in data_objects_chr) {
    esc_1L_chr <- esc_regex_chr(nm_1L_chr)
    def_pat_1L_chr <- paste0(
      "(?<![[:alnum:]_.])", esc_1L_chr, "(?![[:alnum:]_.])\\s*(<-|<<-|=(?!=))",
      "|\\bassign\\s*\\(\\s*[\"']", esc_1L_chr, "[\"']"
    )
    io_pat_1L_chr <- paste0(
      "\\b(saveRDS|readRDS|save|load|qsave|qread|get_cohort_obj)\\s*\\(.*(?<![[:alnum:]_.])",
      esc_1L_chr, "(?![[:alnum:]_.])"
    )
    ref_pat_1L_chr <- paste0("(?<![[:alnum:]_.])", esc_1L_chr, "(?![[:alnum:]_.])")

    for (rel_1L_chr in names(file_lines_ls)) {
      lines_chr <- file_lines_ls[[rel_1L_chr]]
      if (length(lines_chr) == 0L) next
      code_mask_lgl <- !grepl("^\\s*#", lines_chr)

      def_idx_int <- which(code_mask_lgl & grepl(def_pat_1L_chr, lines_chr, perl = TRUE))
      if (length(def_idx_int) > 0L) {
        def_rows_ls[[length(def_rows_ls) + 1L]] <- data.frame(
          Target  = rep(nm_1L_chr, length(def_idx_int)),
          File    = rep(rel_1L_chr, length(def_idx_int)),
          Line    = def_idx_int,
          Snippet = substr(trimws(lines_chr[def_idx_int]), 1L, 105L),
          stringsAsFactors = FALSE
        )
      }

      io_idx_int <- which(code_mask_lgl & grepl(io_pat_1L_chr, lines_chr, perl = TRUE))
      if (length(io_idx_int) > 0L) {
        io_rows_ls[[length(io_rows_ls) + 1L]] <- data.frame(
          Target  = rep(nm_1L_chr, length(io_idx_int)),
          File    = rep(rel_1L_chr, length(io_idx_int)),
          Line    = io_idx_int,
          Snippet = substr(trimws(lines_chr[io_idx_int]), 1L, 105L),
          stringsAsFactors = FALSE
        )
      }

      ref_idx_int <- which(code_mask_lgl & grepl(ref_pat_1L_chr, lines_chr, perl = TRUE))
      if (length(ref_idx_int) > 0L) {
        keep_int <- utils::head(ref_idx_int, 5L)
        ref_rows_ls[[length(ref_rows_ls) + 1L]] <- data.frame(
          Target  = rep(nm_1L_chr, length(keep_int)),
          File    = rep(rel_1L_chr, length(keep_int)),
          Line    = keep_int,
          Snippet = substr(trimws(lines_chr[keep_int]), 1L, 105L),
          stringsAsFactors = FALSE
        )
      }
    }
  }

  empty_df <- data.frame(
    Target = character(0L), File = character(0L),
    Line = integer(0L), Snippet = character(0L),
    stringsAsFactors = FALSE
  )
  definitions_df <- if (length(def_rows_ls) > 0L) do.call(rbind, def_rows_ls) else empty_df
  io_calls_df    <- if (length(io_rows_ls) > 0L)  do.call(rbind, io_rows_ls)  else empty_df
  references_df  <- if (length(ref_rows_ls) > 0L) do.call(rbind, ref_rows_ls) else empty_df

  # Keep sample references only for objects lacking any script definition
  if (nrow(references_df) > 0L && nrow(definitions_df) > 0L) {
    references_df <- references_df[
      !(references_df[["Target"]] %in% unique(definitions_df[["Target"]])),
      , drop = FALSE
    ]
  }
  missing_chr <- setdiff(data_objects_chr, unique(definitions_df[["Target"]]))

  history_hits_chr <- character(0L)
  if (isTRUE(check_history_1L_lgl) && length(data_objects_chr) > 0L) {
    hist_cand_chr <- c(
      Sys.getenv("R_HISTFILE", unset = ""),
      file.path(valid_dirs_chr, ".Rhistory"),
      path.expand("~/.Rhistory")
    )
    hist_cand_chr <- hist_cand_chr[nzchar(hist_cand_chr) & file.exists(hist_cand_chr)]
    hist_cand_chr <- unique(normalizePath(hist_cand_chr, winslash = "/", mustWork = FALSE))

    obj_alt_1L_chr <- paste(vapply(data_objects_chr, esc_regex_chr, character(1L)), collapse = "|")
    hist_pat_1L_chr <- paste0(
      "(", obj_alt_1L_chr, ")\\s*(<-|<<-|=(?!=))",
      "|\\b(saveRDS|readRDS|save|load|qsave|qread|get_cohort_obj)\\s*\\(.*(", obj_alt_1L_chr, ")"
    )
    for (hp_1L_chr in hist_cand_chr) {
      h_lines_chr <- read_safe_chr(hp_1L_chr)
      hit_int <- grep(hist_pat_1L_chr, h_lines_chr, perl = TRUE)
      if (length(hit_int) > 0L) {
        hit_int <- utils::tail(hit_int, 30L)
        history_hits_chr <- c(
          history_hits_chr,
          sprintf("[%s:%d] %s", basename(hp_1L_chr), hit_int, substr(trimws(h_lines_chr[hit_int]), 1L, 115L))
        )
      }
    }
  }

  cat(sprintf("=== Searched %d script(s) across %d dir(s) ===\n", length(script_map_chr), length(valid_dirs_chr)))
  cat(sprintf("\n--- 1. Object definitions (%d) ---\n", nrow(definitions_df)))
  if (nrow(definitions_df) > 0L) print(definitions_df, right = FALSE, row.names = FALSE)

  cat(sprintf("\n--- 2. readRDS / saveRDS / load / save / get_cohort_obj (%d) ---\n", nrow(io_calls_df)))
  if (nrow(io_calls_df) > 0L) print(io_calls_df, right = FALSE, row.names = FALSE)

  cat(sprintf("\n--- 3. All saved R data files (.rds/.rda/.RData/.qs) (%d) ---\n", length(saved_data_chr)))
  if (length(saved_data_chr) > 0L) cat(paste0("  ", saved_data_chr), sep = "\n")

  cat(sprintf("\n--- 4. Matching source docs (.xlsx/.xls/.docx) (%d) ---\n", length(source_docs_chr)))
  if (length(source_docs_chr) > 0L) cat(paste0("  ", source_docs_chr), sep = "\n")

  cat(sprintf("\n--- 5. Objects with NO script definition (%d) ---\n", length(missing_chr)))
  if (length(missing_chr) > 0L) cat(paste0("  ", missing_chr), sep = "\n")

  if (nrow(references_df) > 0L) {
    cat(sprintf("\n--- 6. Sample references to undefined objects (%d) ---\n", nrow(references_df)))
    print(references_df, right = FALSE, row.names = FALSE)
  }

  if (length(history_hits_chr) > 0L) {
    cat(sprintf("\n--- 7. Recent .Rhistory matches (%d) ---\n", length(history_hits_chr)))
    cat(paste0("  ", history_hits_chr), sep = "\n")
  }

  invisible(list(
    definitions_df   = definitions_df,
    io_calls_df      = io_calls_df,
    saved_data_chr   = saved_data_chr,
    source_docs_chr  = source_docs_chr,
    missing_chr      = missing_chr,
    references_df    = references_df,
    history_hits_chr = history_hits_chr
  ))
}

# Run inside compendium (add sibling directories to repo_dirs_chr if needed)
obj_hunt_ls <- find_report_objects_ls(repo_dirs_chr = ".")
