make_unused_fn_audit_tb <- function(
    entry_fns_chr = c(
      "make_he_pipeline_results_ls",
      "make_he_pipeline_config_ls",
      "make_stage1_master_ls",
      "make_stage1_ontology_ls",
      "get_he_overrides_ls",
      "write_he_review_gate_files",
      "make_unused_fn_audit_tb"
    ),
    r_file_chr = NULL,
    envir      = .GlobalEnv
) {
  all_objs_chr <- ls(envir = envir, all.names = FALSE)
  all_fns_chr  <- all_objs_chr[vapply(
    all_objs_chr,
    function(nm) is.function(get(nm, envir = envir, inherits = FALSE)),
    logical(1L)
  )]

  collect_ast_symbols <- function(expr) {
    if (is.symbol(expr)) {
      nm <- as.character(expr)
      return(if (nzchar(nm)) nm else character())
    }
    if (is.call(expr)) {
      head_nm <- if (is.symbol(expr[[1L]])) as.character(expr[[1L]]) else ""
      elems <- if (head_nm %in% c("$", "@") && length(expr) >= 2L) {
        list(expr[[1L]], expr[[2L]])
      } else {
        as.list(expr)
      }
      return(unique(unlist(lapply(elems, collect_ast_symbols), use.names = FALSE)))
    }
    if (is.pairlist(expr) || is.expression(expr) || is.list(expr)) {
      return(unique(unlist(lapply(as.list(expr), collect_ast_symbols), use.names = FALSE)))
    }
    character()
  }

  callees_ls <- stats::setNames(vector("list", length(all_fns_chr)), all_fns_chr)
  for (fn_nm in all_fns_chr) {
    fn_obj   <- get(fn_nm, envir = envir, inherits = FALSE)
    syms_chr <- unique(c(
      collect_ast_symbols(as.list(formals(fn_obj))),
      collect_ast_symbols(body(fn_obj))
    ))
    callees_ls[[fn_nm]] <- setdiff(intersect(syms_chr, all_fns_chr), fn_nm)
  }

  valid_entries_chr <- intersect(entry_fns_chr, all_fns_chr)
  visited_chr       <- valid_entries_chr
  queue_chr         <- valid_entries_chr

  while (length(queue_chr) > 0L) {
    curr_fn   <- queue_chr[[1L]]
    queue_chr <- queue_chr[-1L]
    next_fns  <- setdiff(callees_ls[[curr_fn]], visited_chr)
    if (length(next_fns) > 0L) {
      visited_chr <- c(visited_chr, next_fns)
      queue_chr   <- c(queue_chr, next_fns)
    }
  }

  callers_vec <- vapply(all_fns_chr, function(target_nm) {
    hits <- names(callees_ls)[vapply(callees_ls, function(x) target_nm %in% x, logical(1L))]
    hits_active <- intersect(hits, visited_chr)
    if (length(hits_active) == 0L) NA_character_ else paste(sort(hits_active), collapse = ", ")
  }, character(1L))

  n_callers_vec <- vapply(all_fns_chr, function(target_nm) {
    hits <- names(callees_ls)[vapply(callees_ls, function(x) target_nm %in% x, logical(1L))]
    length(intersect(hits, visited_chr))
  }, integer(1L))

  # Extract source file & line ranges directly from in-memory srcrefs
  srcref_tb <- dplyr::bind_rows(lapply(all_fns_chr, function(fn_nm) {
    fn_obj <- get(fn_nm, envir = envir, inherits = FALSE)
    sr     <- utils::getSrcref(fn_obj)
    sf     <- utils::getSrcFilename(fn_obj, full.names = TRUE)
    tibble::tibble(
      Function_Name = fn_nm,
      Source_File   = if (length(sf) == 1L && nzchar(sf)) sf else NA_character_,
      Line_Start    = if (!is.null(sr)) as.integer(sr)[1L] else NA_integer_,
      Line_End      = if (!is.null(sr)) as.integer(sr)[3L] else NA_integer_
    )
  })) %>%
    dplyr::mutate(Line_Count = .data$Line_End - .data$Line_Start + 1L)

  # Optional: refine line ranges by parsing explicit file path(s)
  if (!is.null(r_file_chr)) {
    missing_chr <- r_file_chr[!file.exists(r_file_chr)]
    if (length(missing_chr) > 0L) {
      warning(
        "r_file_chr not found: ", paste(missing_chr, collapse = ", "),
        " (getwd() = ", getwd(), "). Falling back to in-memory srcref.",
        call. = FALSE
      )
    }
    existing_chr <- r_file_chr[file.exists(r_file_chr)]
    if (length(existing_chr) > 0L) {
      parsed_rows_ls <- unlist(lapply(existing_chr, function(fp) {
        parsed_exprs <- parse(file = fp, keep.source = TRUE)
        srcrefs      <- utils::getSrcref(parsed_exprs)
        lapply(seq_along(parsed_exprs), function(i) {
          ex <- parsed_exprs[[i]]
          sr <- srcrefs[[i]]
          if (is.null(sr) || !is.call(ex)) return(NULL)
          op <- as.character(ex[[1L]])[1L]
          if (!op %in% c("<-", "=")) return(NULL)
          lhs <- ex[[2L]]
          rhs <- ex[[3L]]
          if (!is.symbol(lhs) || !is.call(rhs) || !identical(as.character(rhs[[1L]])[1L], "function")) {
            return(NULL)
          }
          tibble::tibble(
            Function_Name    = as.character(lhs),
            Source_File_File = fp,
            Line_Start_File  = as.integer(sr)[1L],
            Line_End_File    = as.integer(sr)[3L]
          )
        })
      }), recursive = FALSE)

      file_map_tb <- dplyr::bind_rows(parsed_rows_ls) %>%
        dplyr::distinct(.data$Function_Name, .keep_all = TRUE)

      if (nrow(file_map_tb) > 0L) {
        srcref_tb <- srcref_tb %>%
          dplyr::left_join(file_map_tb, by = "Function_Name") %>%
          dplyr::mutate(
            Source_File = dplyr::coalesce(.data$Source_File_File, .data$Source_File),
            Line_Start  = dplyr::coalesce(.data$Line_Start_File,  .data$Line_Start),
            Line_End    = dplyr::coalesce(.data$Line_End_File,    .data$Line_End),
            Line_Count  = .data$Line_End - .data$Line_Start + 1L
          ) %>%
          dplyr::select("Function_Name", "Source_File", "Line_Start", "Line_End", "Line_Count")
      }
    }
  }

  tibble::tibble(
    Function_Name    = all_fns_chr,
    Status           = dplyr::case_when(
      all_fns_chr %in% valid_entries_chr ~ "Entry_Point",
      all_fns_chr %in% visited_chr       ~ "Active_Helper",
      TRUE                               ~ "Unused_Candidate"
    ),
    Direct_Callers_N = n_callers_vec,
    Called_By        = callers_vec
  ) %>%
    dplyr::left_join(srcref_tb, by = "Function_Name") %>%
    dplyr::arrange(
      factor(.data$Status, levels = c("Unused_Candidate", "Entry_Point", "Active_Helper")),
      .data$Line_Start,
      .data$Function_Name
    )
}
write_pruned_functions_file <- function(
    retire_map_tb,
    in_file_chr              = NULL,
    out_file_chr             = NULL,
    keep_fns_chr             = character(),
    drop_leading_comments_lgl = TRUE,
    collapse_blank_lines_lgl = TRUE,
    verify_parse_lgl         = TRUE
) {
  # 1. Resolve target function names to retire
  if (is.character(retire_map_tb)) {
    target_fns_chr <- unique(stats::na.omit(retire_map_tb))
  } else {
    stopifnot(is.data.frame(retire_map_tb), "Function_Name" %in% names(retire_map_tb))
    tbl <- retire_map_tb
    if ("Status" %in% names(tbl)) {
      tbl <- dplyr::filter(tbl, .data$Status == "Unused_Candidate")
    }
    target_fns_chr <- unique(stats::na.omit(as.character(tbl$Function_Name)))
  }
  target_fns_chr <- setdiff(target_fns_chr, keep_fns_chr)

  if (length(target_fns_chr) == 0L) {
    stop("No functions remain to retire after applying `keep_fns_chr`.", call. = FALSE)
  }

  # 2. Auto-detect input file from retire_map_tb$Source_File if omitted
  if (is.null(in_file_chr)) {
    cand_files <- if (is.data.frame(retire_map_tb) && "Source_File" %in% names(retire_map_tb)) {
      unique(stats::na.omit(as.character(retire_map_tb$Source_File)))
    } else {
      character()
    }
    cand_files <- cand_files[file.exists(cand_files)]
    if (length(cand_files) == 0L) {
      stop("Provide `in_file_chr` explicitly; no existing file found in `retire_map_tb$Source_File`.", call. = FALSE)
    }
    in_file_chr <- cand_files[[1L]]
  }
  if (!file.exists(in_file_chr)) {
    stop("Input file not found: ", in_file_chr, " (getwd() = ", getwd(), ")", call. = FALSE)
  }

  # 3. Build default output path and block overwriting the original file
  if (is.null(out_file_chr)) {
    out_file_chr <- file.path(
      dirname(in_file_chr),
      paste0(tools::file_path_sans_ext(basename(in_file_chr)), "_clean.R")
    )
  }

  in_norm  <- tolower(normalizePath(in_file_chr,  winslash = "/", mustWork = TRUE))
  out_norm <- tolower(normalizePath(out_file_chr, winslash = "/", mustWork = FALSE))
  if (identical(in_norm, out_norm)) {
    stop("Refusing to overwrite `in_file_chr`. Supply a different `out_file_chr`.", call. = FALSE)
  }

  # 4. Parse original file directly from disk for exact top-level expression spans
  lines_chr    <- readLines(in_file_chr, warn = FALSE)
  parsed_exprs <- parse(file = in_file_chr, keep.source = TRUE)
  srcrefs      <- utils::getSrcref(parsed_exprs)

  drop_lgl     <- rep(FALSE, length(lines_chr))
  removed_rows <- list()

  for (i in seq_along(parsed_exprs)) {
    ex <- parsed_exprs[[i]]
    sr <- srcrefs[[i]]
    if (is.null(sr) || !is.call(ex) || length(ex) < 3L) next

    op <- if (is.symbol(ex[[1L]])) as.character(ex[[1L]]) else ""
    if (!op %in% c("<-", "=")) next

    lhs      <- ex[[2L]]
    rhs      <- ex[[3L]]
    rhs_head <- if (is.call(rhs) && is.symbol(rhs[[1L]])) as.character(rhs[[1L]]) else ""
    if (!is.symbol(lhs) || !identical(rhs_head, "function")) next

    fn_nm <- as.character(lhs)
    if (!fn_nm %in% target_fns_chr) next

    sr_int   <- as.integer(sr)
    start_ln <- sr_int[[1L]]
    end_ln   <- sr_int[[3L]]

    # Optionally include contiguous doc comments directly above the function (preserving section banners)
    if (isTRUE(drop_leading_comments_lgl) && start_ln > 1L) {
      prev_ln <- start_ln - 1L
      while (prev_ln >= 1L) {
        txt               <- lines_chr[[prev_ln]]
        is_comment        <- grepl("^\\s*#", txt)
        is_section_banner <- grepl("^\\s*#\\s*[=\\-]{4,}|#{4,}\\s*$", txt)
        if (!is_comment || is_section_banner) break
        start_ln <- prev_ln
        prev_ln  <- prev_ln - 1L
      }
    }

    drop_lgl[start_ln:end_ln] <- TRUE
    removed_rows[[length(removed_rows) + 1L]] <- tibble::tibble(
      Function_Name = fn_nm,
      Line_Start    = start_ln,
      Line_End      = end_ln,
      Lines_Removed = end_ln - start_ln + 1L
    )
  }

  removed_tb    <- dplyr::bind_rows(removed_rows)
  found_fns_chr <- if (nrow(removed_tb) > 0L) unique(removed_tb$Function_Name) else character()
  not_found_chr <- setdiff(target_fns_chr, found_fns_chr)

  # 5. Filter lines and tidy excess blank-line runs
  kept_lines_chr <- lines_chr[!drop_lgl]
  if (isTRUE(collapse_blank_lines_lgl) && length(kept_lines_chr) > 2L) {
    is_blank       <- !nzchar(trimws(kept_lines_chr))
    keep_blank_lgl <- rep(TRUE, length(kept_lines_chr))
    blank_run      <- 0L
    for (k in seq_along(kept_lines_chr)) {
      if (is_blank[[k]]) {
        blank_run <- blank_run + 1L
        if (blank_run > 2L) keep_blank_lgl[[k]] <- FALSE
      } else {
        blank_run <- 0L
      }
    }
    kept_lines_chr <- kept_lines_chr[keep_blank_lgl]
  }

  # 6. Write clean file and verify valid R syntax
  out_dir <- dirname(out_file_chr)
  if (!dir.exists(out_dir)) {
    dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  }
  writeLines(kept_lines_chr, con = out_file_chr, useBytes = FALSE)

  if (isTRUE(verify_parse_lgl)) {
    parse(file = out_file_chr)
  }

  message(sprintf(
    "Wrote %s: removed %d function(s) (%d -> %d lines; -%d lines). Original untouched: %s",
    out_file_chr,
    nrow(removed_tb),
    length(lines_chr),
    length(kept_lines_chr),
    length(lines_chr) - length(kept_lines_chr),
    in_file_chr
  ))
  if (length(not_found_chr) > 0L) {
    message(
      "Note: ", length(not_found_chr),
      " target function(s) not defined in `in_file_chr` (likely sourced interactively or from another file): ",
      paste(not_found_chr, collapse = ", ")
    )
  }

  list(
    in_file_chr      = in_file_chr,
    out_file_chr     = out_file_chr,
    removed_tb       = removed_tb,
    not_found_chr    = not_found_chr,
    lines_before_int = length(lines_chr),
    lines_after_int  = length(kept_lines_chr)
  )
}
