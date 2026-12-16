#' Audit Reachable and Unused Functions Across Pipeline Files
#'
#' Builds a static AST call graph over functions in `envir` starting from
#' `entry_fns_chr`, marks each function as `"Entry_Point"`, `"Active_Helper"`,
#' or `"Unused_Candidate"`, and attaches source file paths and line ranges from
#' in-memory `srcref` attributes or optional `r_file_chr` paths.
#'
#' @param entry_fns_chr Character vector of top-level entry-point function
#'   names used as roots for reachability traversal.
#' @param r_file_chr Optional character vector of `.R` file paths to parse for
#'   exact line ranges when in-memory `srcref` metadata is unavailable.
#' @param envir Environment containing loaded pipeline functions (default
#'   `.GlobalEnv`).
#'
#' @return Tibble with columns `Function_Name`, `Status`, `Direct_Callers_N`,
#'   `Called_By`, `Source_File`, `Line_Start`, `Line_End`, and `Line_Count`.
#' @export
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
