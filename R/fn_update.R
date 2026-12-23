#' Force page size, orientation, and margins in every sectPr of a .docx file
#'
#' Writes explicit OOXML twip dimensions so output is immune to
#' `officer::page_size()` swapping width/height on landscape pages or Pandoc
#' inheriting a portrait section from a multi-section template.
#'
#' @param docx_path_1L Path to `.docx` file to modify in place.
#' @param landscape_1L_lgl Logical; `TRUE` for A4 landscape (`11.69 x 8.27 in`).
#' @param mar_lr_in_dbl Left/right margin in inches (`0.47` -> `10.75 in` usable).
#' @param mar_tb_in_dbl Top/bottom margin in inches (`0.60` leaves room for headers).
#' @param hdr_ftr_in_dbl Header/footer distance from page edge in inches.
#' @return Invisibly returns `docx_path_1L`.
#' @export
update_docx_page_orientation <- function(
    docx_path_1L,
    landscape_1L_lgl = TRUE,
    mar_lr_in_dbl    = 0.47,
    mar_tb_in_dbl    = 0.60,
    hdr_ftr_in_dbl   = 0.30
) {
  stopifnot(file.exists(docx_path_1L))
  tmp_dir_1L <- tempfile("docx_orient_")
  tmp_zip_1L <- tempfile("docx_orient_", fileext = ".docx")
  on.exit(unlink(c(tmp_dir_1L, tmp_zip_1L), recursive = TRUE, force = TRUE), add = TRUE)

  utils::unzip(docx_path_1L, exdir = tmp_dir_1L)
  doc_xml_1L <- file.path(tmp_dir_1L, "word", "document.xml")
  stopifnot(file.exists(doc_xml_1L))

  dx <- xml2::read_xml(doc_xml_1L)
  ns <- xml2::xml_ns(dx)

  # A4 in twips (1 inch = 1440 twips): 297mm = 16838, 210mm = 11906
  w_twips   <- if (isTRUE(landscape_1L_lgl)) 16838L else 11906L
  h_twips   <- if (isTRUE(landscape_1L_lgl)) 11906L else 16838L
  lr_twips  <- as.integer(round(mar_lr_in_dbl  * 1440))
  tb_twips  <- as.integer(round(mar_tb_in_dbl  * 1440))
  hf_twips  <- as.integer(round(hdr_ftr_in_dbl * 1440))
  orient_1L <- if (isTRUE(landscape_1L_lgl)) "landscape" else "portrait"

  sect_nodes <- xml2::xml_find_all(dx, ".//w:sectPr", ns = ns)
  for (s_nd in sect_nodes) {
    pg_sz <- xml2::xml_find_first(s_nd, "w:pgSz", ns = ns)
    if (inherits(pg_sz, "xml_missing")) pg_sz <- xml2::xml_add_child(s_nd, "w:pgSz")
    xml2::xml_set_attr(pg_sz, "w:w",      as.character(w_twips))
    xml2::xml_set_attr(pg_sz, "w:h",      as.character(h_twips))
    xml2::xml_set_attr(pg_sz, "w:orient", orient_1L)

    pg_mar <- xml2::xml_find_first(s_nd, "w:pgMar", ns = ns)
    if (inherits(pg_mar, "xml_missing")) pg_mar <- xml2::xml_add_child(s_nd, "w:pgMar")
    xml2::xml_set_attr(pg_mar, "w:top",    as.character(tb_twips))
    xml2::xml_set_attr(pg_mar, "w:bottom", as.character(tb_twips))
    xml2::xml_set_attr(pg_mar, "w:left",   as.character(lr_twips))
    xml2::xml_set_attr(pg_mar, "w:right",  as.character(lr_twips))
    xml2::xml_set_attr(pg_mar, "w:header", as.character(hf_twips))
    xml2::xml_set_attr(pg_mar, "w:footer", as.character(hf_twips))
    xml2::xml_set_attr(pg_mar, "w:gutter", "0")
  }

  xml2::write_xml(dx, doc_xml_1L)
  zip::zip(
    zipfile = normalizePath(tmp_zip_1L, winslash = "/", mustWork = FALSE),
    files   = list.files(tmp_dir_1L, all.files = TRUE, no.. = TRUE),
    recurse = TRUE,
    root    = tmp_dir_1L
  )
  ok_lgl <- file.copy(tmp_zip_1L, docx_path_1L, overwrite = TRUE)
  if (!isTRUE(ok_lgl)) {
    stop("Failed to overwrite ", docx_path_1L, " (is the file open in Word?).", call. = FALSE)
  }
  invisible(docx_path_1L)
}

#' Apply Schema Aliases and Row Identifiers to Raw Input Sheets
#'
#' Normalizes column names on `raw_data_ls` sheets using a schema validation
#' report and optional custom renames, assigns deterministic row IDs, and
#' standardizes `Paper_id` strings.
#'
#' @param raw_data_ls Named list of raw input data frames (e.g., `summary`, `extended`).
#' @param schema_report_tb Tibble produced by [validate_input_schema()].
#' @param custom_renames_ls Optional named list of rename vectors keyed by sheet name.
#'
#' @return Updated list of input tibbles with canonical column names.
#' @export
update_input_data_ls <- function(
    raw_data_ls,
    schema_report_tb,
    custom_renames_ls = list()
) {
  out_ls <- raw_data_ls

  for (sheet_nm in unique(schema_report_tb$Sheet)) {
    if (is.null(out_ls[[sheet_nm]])) next
    df <- tibble::as_tibble(out_ls[[sheet_nm]])
    if (sheet_nm == "summary"  && !".summary_row_id"  %in% names(df)) df$.summary_row_id  <- seq_len(nrow(df))
    if (sheet_nm == "extended" && !".extended_row_id" %in% names(df)) df$.extended_row_id <- seq_len(nrow(df))
    if (!is.null(custom_renames_ls[[sheet_nm]])) {
      ren_map <- custom_renames_ls[[sheet_nm]]
      ren_map <- ren_map[ren_map %in% names(df)]
      if (length(ren_map) > 0L) df <- dplyr::rename(df, !!!ren_map)
    }

    sub_rep <- schema_report_tb %>%
      dplyr::filter(.data$Sheet == sheet_nm, .data$Status == "Mapped_Alias")
    for (k in seq_len(nrow(sub_rep))) {
      old_nm <- sub_rep$Matched_Col[k]
      new_nm <- sub_rep$Canonical[k]
      if (old_nm %in% names(df) && !(new_nm %in% names(df))) {
        df[[new_nm]] <- df[[old_nm]]
      }
    }

    if ("Paper_id" %in% names(df)) {
      df$Paper_id <- stringr::str_squish(as.character(df$Paper_id))
    }
    if (sheet_nm == "extended" && "Paper_id" %in% names(df) && !"paper_id" %in% names(df)) {
      df$paper_id <- df$Paper_id
    }

    out_ls[[sheet_nm]] <- df
  }

  out_ls
}

#' Prepare International Summary and Extended Tables for Stage 1 Extraction
#'
#' Collapses extended result text per `Paper_id` and maps international summary
#' columns onto the canonical schema expected by the extraction pipeline.
#'
#' @param intl_summary_tb Tibble of international summary records.
#' @param intl_extended_tb Tibble of international extended records containing
#'   `paper_id` and `Results`.
#'
#' @return A list with `summary` (prepared tibble) and `extended = NULL`.
#' @export
update_intl_raw_ls <- function(intl_summary_tb, intl_extended_tb) {
  ext_collapsed_tb <- intl_extended_tb %>%
    dplyr::mutate(
      Paper_id = stringr::str_squish(as.character(.data[["paper_id"]])),
      Results  = stringr::str_trim(as.character(.data[["Results"]]))
    ) %>%
    dplyr::group_by(.data[["Paper_id"]]) %>%
    dplyr::summarise(
      Raw_Extended_Results_Text = {
        v <- unique(stats::na.omit(.data[["Results"]]))
        v <- v[nzchar(v)]
        if (length(v) == 0L) NA_character_ else paste(v, collapse = "\n")
      },
      .groups = "drop"
    )

  sum_prep_tb <- intl_summary_tb %>%
    dplyr::mutate(
      .summary_row_id          = dplyr::row_number(),
      Paper_id                 = stringr::str_squish(as.character(.data[["paper_id"]])),
      Author_Year              = stringr::str_squish(as.character(.data[["Lead author (Year)"]])),
      Year_of_Pricing          = as.character(.data[["Year of pricing & Discounting"]]),
      `Population extract`     = as.character(.data[["Target population"]]),
      Diagnosis                = NA_character_,
      Setting_Category         = as.character(.data[["Delivery Setting"]]),
      `Study design (Cleaned)` = as.character(.data[["Study design"]]),
      Intervention_Category    = NA_character_,
      `Evaluation methods`     = as.character(.data[["Evaluation method"]]),
      Cost_Components          = as.character(.data[["Costs"]]),
      CE_Code_Raw              = stringr::str_trim(as.character(.data[["CE Code"]])),
      CE_Effective_Raw         = stringr::str_trim(as.character(.data[["Cost-effective"]])),
      EAG_PF_Fallback_Chr      = stringr::str_squish(as.character(.data[["EAG Planning Framework category"]]))
    ) %>%
    dplyr::left_join(ext_collapsed_tb, by = "Paper_id")

  list(summary = sum_prep_tb, extended = NULL)
}

#' Attach Unambiguous Passthrough Metadata Columns to the Master Table
#'
#' Propagates non-metric metadata columns from `updated_inputs_ls` onto
#' `master_tb` via exact row-ID matching, paper-level invariance, or
#' token-Jaccard intervention matching.
#'
#' @param master_tb Master evaluation tibble.
#' @param updated_inputs_ls List containing `summary` and/or `extended` input tibbles.
#' @param passthrough_meta_cols_ls Either `"auto"`, a character vector of column
#'   names, or a named list of column vectors per sheet.
#' @param sheet_int_cols_ls Named list of candidate intervention columns per sheet.
#' @param sheet_row_id_cols_ls Named list of row-ID columns per sheet.
#' @param ambiguous_int_policy_chr Policy when arm-level variation cannot be
#'   uniquely resolved: `"leave_na"` or `"collapse_paper"`.
#' @param min_token_sim_dbl Minimum Jaccard similarity threshold (0 to 1) for
#'   fuzzy intervention matching.
#'
#' @return `master_tb` enriched with passthrough metadata columns.
#' @export
update_master_with_passthrough_meta <- function(
    master_tb,
    updated_inputs_ls,
    passthrough_meta_cols_ls = "auto",
    sheet_int_cols_ls = list(
      summary  = c("Intervention", "Intervention description", "Final_Intervention"),
      extended = c("Intervention", "Intervention_Type")
    ),
    sheet_row_id_cols_ls = list(
      summary  = ".summary_row_id",
      extended = ".extended_row_id"
    ),
    ambiguous_int_policy_chr = c("leave_na", "collapse_paper"),
    min_token_sim_dbl = 0.50
) {
  ambiguous_int_policy_chr <- match.arg(ambiguous_int_policy_chr)
  if (nrow(master_tb) == 0L || is.null(passthrough_meta_cols_ls) || length(passthrough_meta_cols_ls) == 0L) {
    return(master_tb)
  }

  auto_exclude_chr <- c(
    "No.", "Paper_id", "paper_id", ".summary_row_id", ".extended_row_id",
    "Results", "ICER_Text", "ICER/ROI/BCR",
    "Costs", "Outcomes", "Raw_Sum_Costs_Col", "Raw_Sum_Out_Col",
    "Notes", "Cost_Components", "Intervention description",
    "Year of pricing & Discounting", "Year_of_Pricing", "Discounting"
  )

  norm_key <- function(x) {
    dplyr::na_if(stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(as.character(x), ""))), "")
  }

  tokenize_arm <- function(x) {
    if (is.na(x) || !nzchar(x)) return(character())
    stop_w <- c("group", "arm", "intervention", "comparator", "vs", "versus", "the", "and", "with", "for", "to", "a", "an", "of", "in")
    setdiff(unlist(stringr::str_split(stringr::str_replace_all(x, "[^a-z0-9]+", " "), "\\s+")), c("", stop_w))
  }

  token_jaccard <- function(a, b) {
    ta <- tokenize_arm(a)
    tb <- tokenize_arm(b)
    if (length(ta) == 0L || length(tb) == 0L) return(0)
    length(intersect(ta, tb)) / length(union(ta, tb))
  }

  coerce_to_template <- function(val, template) {
    if (is.factor(val)) val <- as.character(val)
    if (is.integer(template))   return(suppressWarnings(as.integer(val)))
    if (is.numeric(template))   return(suppressWarnings(as.numeric(val)))
    if (is.logical(template))   return(as.logical(val))
    if (is.character(template)) return(as.character(val))
    val
  }

  resolve_col_for_master <- function(m_tb, df, col_nm, sheet_nm, row_id_col, sheet_int_col) {
    n_m <- nrow(m_tb)
    raw_vals <- df[[col_nm]]
    if (is.factor(raw_vals)) raw_vals <- as.character(raw_vals)

    empty_typed <- raw_vals[rep(NA_integer_, n_m)]
    out_vec     <- empty_typed
    ambig_pids  <- character()

    if (!is.null(row_id_col) && row_id_col %in% names(m_tb) && row_id_col %in% names(df)) {
      hit_idx <- match(m_tb[[row_id_col]], df[[row_id_col]])
      matched <- !is.na(hit_idx)
      out_vec[matched] <- raw_vals[hit_idx[matched]]
      if (all(matched | is.na(m_tb[[row_id_col]]))) {
        return(list(values = out_vec, ambig_pids = ambig_pids))
      }
    }

    df_pid <- as.character(df$Paper_id)
    keep   <- !is.na(df_pid) & nzchar(df_pid)
    df_sub <- df[keep, , drop = FALSE]
    df_pid <- df_pid[keep]
    df_val <- raw_vals[keep]
    df_int <- if (!is.na(sheet_int_col)) norm_key(df_sub[[sheet_int_col]]) else rep(NA_character_, length(df_pid))

    m_pid       <- as.character(m_tb$Paper_id)
    m_int_raw   <- if ("Intervention" %in% names(m_tb))       norm_key(m_tb$Intervention)       else rep(NA_character_, n_m)
    m_int_final <- if ("Final_Intervention" %in% names(m_tb)) norm_key(m_tb$Final_Intervention) else rep(NA_character_, n_m)

    idx_by_pid <- split(seq_along(df_pid), df_pid)
    need_fill  <- which(is.na(out_vec))

    for (i in need_fill) {
      pid <- m_pid[i]
      s_idx <- idx_by_pid[[pid]]
      if (is.null(s_idx) || length(s_idx) == 0L) next

      cand_vals <- df_val[s_idx]
      non_na    <- !is.na(cand_vals) & (!is.character(cand_vals) | nzchar(stringr::str_squish(as.character(cand_vals))))
      if (!any(non_na)) next

      u_vals <- unique(cand_vals[non_na])

      if (length(u_vals) == 1L) {
        out_vec[i] <- u_vals[1L]
        next
      }

      cand_ints <- df_int[s_idx]
      m_keys    <- unique(stats::na.omit(c(m_int_raw[i], m_int_final[i])))

      matched_idx <- integer()
      if (!is.na(sheet_int_col) && length(m_keys) > 0L) {
        for (mk in m_keys) {
          hits <- which(!is.na(cand_ints) & cand_ints == mk & non_na)
          if (length(hits) > 0L) {
            matched_idx <- hits
            break
          }
        }
        if (length(matched_idx) == 0L) {
          valid_cands <- which(!is.na(cand_ints) & non_na)
          if (length(valid_cands) > 0L) {
            sims <- vapply(valid_cands, function(ci) {
              max(vapply(m_keys, function(mk) {
                if (stringr::str_detect(cand_ints[ci], stringr::fixed(mk)) ||
                    stringr::str_detect(mk, stringr::fixed(cand_ints[ci]))) {
                  0.90
                } else {
                  token_jaccard(mk, cand_ints[ci])
                }
              }, numeric(1L)))
            }, numeric(1L))
            best_sim <- max(sims)
            if (best_sim >= min_token_sim_dbl) {
              top_cands <- valid_cands[sims == best_sim]
              if (length(unique(cand_vals[top_cands])) == 1L) {
                matched_idx <- top_cands[1L]
              }
            }
          }
        }
      }

      if (length(matched_idx) > 0L && length(unique(cand_vals[matched_idx])) == 1L) {
        out_vec[i] <- cand_vals[matched_idx[1L]]
      } else if (ambiguous_int_policy_chr == "collapse_paper") {
        if (!is.character(out_vec)) out_vec <- as.character(out_vec)
        out_vec[i] <- paste(unique(stringr::str_squish(as.character(u_vals))), collapse = "; ")
      } else {
        ambig_pids <- c(ambig_pids, pid)
      }
    }

    list(values = out_vec, ambig_pids = unique(ambig_pids))
  }

  out_tb <- master_tb %>%
    dplyr::mutate(Paper_id = as.character(.data$Paper_id))

  sheet_order_chr <- intersect(c("summary", "extended"), names(updated_inputs_ls))

  for (sheet_nm in sheet_order_chr) {
    df <- updated_inputs_ls[[sheet_nm]]
    if (is.null(df) || nrow(df) == 0L || !"Paper_id" %in% names(df)) next

    if (identical(passthrough_meta_cols_ls, "auto")) {
      sum_ce_cols <- if (sheet_nm == "summary") get_summary_ce_result_cols(df) else character()
      target_cols <- setdiff(names(df), c(auto_exclude_chr, sum_ce_cols))
    } else if (is.list(passthrough_meta_cols_ls)) {
      target_cols <- intersect(passthrough_meta_cols_ls[[sheet_nm]] %||% character(), names(df))
    } else {
      target_cols <- intersect(as.character(passthrough_meta_cols_ls), names(df))
    }

    sheet_int_col <- intersect(sheet_int_cols_ls[[sheet_nm]] %||% character(), names(df))[1L]
    row_id_col    <- sheet_row_id_cols_ls[[sheet_nm]] %||% NULL

    for (col_nm in target_cols) {
      res <- resolve_col_for_master(out_tb, df, col_nm, sheet_nm, row_id_col, sheet_int_col)

      if (length(res$ambig_pids) > 0L) {
        message(sprintf(
          "Passthrough [%s$%s]: left NA for %d paper(s) with arm-level variation that could not be unambiguously matched (%s)",
          sheet_nm, col_nm, length(res$ambig_pids), paste(utils::head(res$ambig_pids, 5L), collapse = ", ")
        ))
      }

      if (col_nm %in% names(out_tb)) {
        cur  <- out_tb[[col_nm]]
        fill <- coerce_to_template(res$values, cur)
        miss <- is.na(cur) | (is.character(cur) & !nzchar(as.character(cur)))
        out_tb[[col_nm]][miss] <- fill[miss]
      } else {
        out_tb[[col_nm]] <- res$values
      }
    }
  }

  stopifnot(nrow(out_tb) == nrow(master_tb))
  out_tb
}

#' Update menu tibble with preserved pipeline metadata attributes
#'
#' @param dst_tb Destination menu tibble.
#' @param src_tb Source menu tibble carrying metadata attributes.
#' @return `dst_tb` with matching metadata attributes restored from `src_tb`.
#' @keywords internal
update_menu_attrs_tb <- function(dst_tb, src_tb) {
  for (anm_1L_chr in c(
    "unique_aus_total", "unique_intl_total", "expanded_pf_cats",
    "unique_eff_total", "unique_nom_total"
  )) {
    val <- attr(src_tb, anm_1L_chr, exact = TRUE)
    if (!is.null(val)) attr(dst_tb, anm_1L_chr) <- val
  }
  dst_tb
}


#' Update flextable with a Word SEQ Table auto-numbered caption
#'
#' @param ft A `flextable` object.
#' @param caption_1L Descriptive caption text (without `"Table N:"` prefix).
#' @param bookmark_1L Unique ASCII bookmark ID starting with a letter (max 40 chars).
#' @param caption_style_1L Word paragraph style name (e.g., `"Caption"` or `"Table Caption"`).
#' @param seq_id_1L Word SEQ field identifier (`"Table"` matches Insert Caption).
#' @param pre_label_1L Prefix to use for table caption numbers, default: "Table "
#' @param post_label_1L Suffix to use for table caption numbers, default: ": "
#' @param tnd_1L_int Default, NULL
#' @param tns_1L_chr Separator between chapter and table numbers, default: "-"
#' @param start_at_1L_int Start at reference number, default: NULL
#' @return Updated `flextable` object.
#' @export
update_menu_ft_caption <- function(
    ft,
    caption_1L,
    bookmark_1L,
    caption_style_1L = "Caption",
    seq_id_1L        = "Table",
    pre_label_1L     = "Table ",
    post_label_1L    = ": ",
    tnd_1L_int       = NULL,
    tns_1L_chr       = "-",
    start_at_1L_int  = NULL
) {
  if (is.null(ft)) return(NULL)
  bkm_clean_1L <- substr(gsub("[^A-Za-z0-9_]", "_", bookmark_1L), 1L, 40L)
  if (!grepl("^[A-Za-z]", bkm_clean_1L)) bkm_clean_1L <- paste0("t_", bkm_clean_1L)

  tnd_val_1L_int <- if (is.null(tnd_1L_int) || length(tnd_1L_int) == 0L || is.na(tnd_1L_int[1L])) {
    0L
  } else {
    as.integer(tnd_1L_int[1L])
  }
  tns_val_1L_chr <- if (is.null(tns_1L_chr) || length(tns_1L_chr) == 0L || is.na(tns_1L_chr[1L])) {
    "-"
  } else {
    as.character(tns_1L_chr[1L])
  }

  auto_num <- officer::run_autonum(
    seq_id     = seq_id_1L,
    pre_label  = pre_label_1L,
    post_label = post_label_1L,
    bkm        = bkm_clean_1L,
    start_at   = start_at_1L_int,
    tnd        = tnd_val_1L_int,
    tns        = tns_val_1L_chr
  )

  flextable::set_caption(
    x                = ft,
    caption          = stringr::str_squish(caption_1L),
    autonum          = auto_num,
    style            = caption_style_1L,
    align_with_table = TRUE
  )
}

#' Filter and Prepare Value Catalogue Rows by Perspective, Completeness, and QA
#'
#' Applies perspective priority filtering (`Healthcare` > `Payer` > `Societal`),
#' removes incomplete evaluations (unless `allow_ce_only_lgl = TRUE`), excludes
#' flagged QA patterns and conversion audit statuses, and parses author/year
#' display fields.
#'
#' @param joined_tb Joined master and metadata tibble.
#' @param pipe_res_ls Pipeline results list containing `stage4_ls$conversion_audit_tb`.
#' @param config_ls Configuration list from [make_vc_pipeline_config_ls()].
#' @param perspective_priority_chr Perspective priority sequence.
#'
#' @return Filtered catalogue tibble ready for classification and export.
#' @export
update_to_clean_filtered_catalogue_tb <- function(joined_tb, pipe_res_ls, config_ls,
                                                  perspective_priority_chr = c("Healthcare", "Payer", "Societal")) {
  allow_ce_only_lgl <- isTRUE(config_ls[["allow_ce_only_lgl"]])
  author_yr_chr <- dplyr::coalesce(get_vec_typed(joined_tb, "Author_Year", "character"), "")
  ce_rev_raw_chr <- dplyr::coalesce(get_vec_typed(joined_tb, "CE_Code_Raw", "character"), "")
  if (!is.null(perspective_priority_chr) && !is.character(perspective_priority_chr)) {
    stop("`perspective_priority_chr` must be a character vector or NULL.", call. = FALSE)
  }

  persp_prio_norm_chr <- if (is.null(perspective_priority_chr)) {
    character(0L)
  } else {
    vals <- stringr::str_to_lower(stringr::str_squish(perspective_priority_chr))
    unique(vals[!is.na(vals) & nzchar(vals)])
  }

  prep_tb <- joined_tb %>%
    dplyr::mutate(
      .persp_norm = dplyr::coalesce(get_vec_typed(., "Perspective", "character"), ""),
      .author_parsed = dplyr::coalesce(
        get_vec_typed(., "Author", "character"),
        stringr::str_trim(stringr::str_remove(author_yr_chr, "[,\\s(]*\\b(19|20)\\d{2}\\b.*$"))
      ),
      .yr_parsed = dplyr::coalesce(
        get_vec_typed(., "Publication_Year", "integer"),
        suppressWarnings(as.integer(stringr::str_extract(author_yr_chr, "\\b(19|20)\\d{2}\\b")))
      ),
      .ce_status_norm = get_vec_typed(., "Cost_Effectiveness_Status", "character"),
      .ce_val_num     = get_vec_typed(., "Cost_Effectiveness_Value", "numeric"),
      .ce_result = dplyr::case_when(
        .data[[".ce_status_norm"]] %in% c("Dominant", "Dominated") ~ .data[[".ce_status_norm"]],
        !is.na(.data[[".ce_val_num"]]) ~ as.character(signif(.data[[".ce_val_num"]], 5)),
        TRUE ~ .data[[".ce_status_norm"]]
      ),
      .has_complete_trio = !is.na(get_vec_typed(., "Incremental_Cost", "numeric")) &
        !is.na(get_vec_typed(., "Incremental_Outcome", "numeric")) &
        (!is.na(.data[[".ce_val_num"]]) | .data[[".ce_status_norm"]] %in% c("Dominant", "Dominated")),
      .is_dom_sub = .data[[".ce_status_norm"]] %in% c("Dominant", "Dominated"),
      .has_any_ce = !is.na(.data[[".ce_val_num"]]) | !is.na(.data[[".ce_status_norm"]]) | nzchar(ce_rev_raw_chr)
    ) %>%
    dplyr::group_by(
      .data[["Paper_id"]],
      .data[["Final_Intervention"]],
      .data[["Final_Comparator"]],
      .data[["Time_Horizon"]]
    ) %>%
    dplyr::mutate(
      .persp_key = stringr::str_to_lower(stringr::str_squish(.data[[".persp_norm"]])),
      .persp_rank_int = if (length(persp_prio_norm_chr) > 0L) {
        match(.data[[".persp_key"]], persp_prio_norm_chr)
      } else {
        NA_integer_
      },
      .best_persp_rank_int = if (any(!is.na(.data[[".persp_rank_int"]]))) {
        min(.data[[".persp_rank_int"]], na.rm = TRUE)
      } else {
        NA_integer_
      },
      .keep_persp_lgl = dplyr::case_when(
        length(persp_prio_norm_chr) == 0L ~ TRUE,
        !is.na(.data[[".best_persp_rank_int"]]) ~ !is.na(.data[[".persp_rank_int"]]) &
          .data[[".persp_rank_int"]] == .data[[".best_persp_rank_int"]],
        TRUE ~ TRUE
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::filter(
      .data[[".keep_persp_lgl"]],
      if (allow_ce_only_lgl) {
        .data[[".has_any_ce"]]
      } else {
        .data[[".has_complete_trio"]] | .data[[".is_dom_sub"]]
      }
    ) %>%
    dplyr::select(-tidyselect::any_of(c(
      ".persp_key", ".persp_rank_int", ".best_persp_rank_int", ".keep_persp_lgl"
    )))

  if (length(config_ls[["exclude_interventions_chr"]]) > 0L) {
    excl_pat_1L_chr <- paste0("^(", paste(stringr::str_escape(config_ls[["exclude_interventions_chr"]]), collapse = "|"), ")")
    prep_tb <- prep_tb %>%
      dplyr::filter(!stringr::str_detect(dplyr::coalesce(get_vec_typed(., "Final_Intervention", "character"), ""), excl_pat_1L_chr))
  }

  qa_pat_1L_chr <- config_ls[["exclude_qa_pattern_1L_chr"]]
  if (!is.null(qa_pat_1L_chr) && length(qa_pat_1L_chr) == 1L &&
      !is.na(qa_pat_1L_chr) && nzchar(qa_pat_1L_chr)) {
    qa_chr <- dplyr::coalesce(get_vec_typed(prep_tb, "QA_Flags", "character"), "")
    prep_tb <- prep_tb %>%
      dplyr::filter(!stringr::str_detect(qa_chr, qa_pat_1L_chr))
  }

  conv_audit_tb <- pipe_res_ls[["stage4_ls"]][["conversion_audit_tb"]]
  if (!is.null(conv_audit_tb) && length(config_ls[["exclude_conv_statuses_chr"]]) > 0L) {
    join_cols_chr <- intersect(
      c("Paper_id", "Perspective", "Time_Horizon", "Outcome_Measure"),
      intersect(names(prep_tb), names(conv_audit_tb))
    )
    if (length(join_cols_chr) > 0L) {
      flagged_keys_tb <- conv_audit_tb %>%
        dplyr::filter(.data[["Audit_Status"]] %in% config_ls[["exclude_conv_statuses_chr"]])
      if ("Paper_id" %in% join_cols_chr) {
        flagged_keys_tb <- flagged_keys_tb %>%
          dplyr::filter(!is.na(.data[["Paper_id"]]))
      }
      flagged_keys_tb <- flagged_keys_tb %>%
        dplyr::distinct(dplyr::across(dplyr::all_of(join_cols_chr)))
      if (nrow(flagged_keys_tb) > 0L) {
        prep_tb <- dplyr::anti_join(
          prep_tb, flagged_keys_tb,
          by = join_cols_chr, na_matches = "na"
        )
      }
    }
  }

  prep_tb
}

#' Normalize and Deduplicate International Cost-Effectiveness Results
#'
#' Harmonizes PF taxonomy, optionally normalizes perspective labels, applies
#' configurable perspective- and outcome-measure priority ranking, and
#' optionally suppresses `"Unknown"` rows when substantive estimates exist in
#' the same comparison group. Intervention exclusions are handled upstream in
#' `make_cohort_ce_results_ls()`.
#'
#' @param tb Tibble of International cohort cost-effectiveness rows (typically
#'   `cohort_ce_ls[["intl"]][["classified_tb"]]`).
#' @param qa_overrides_tb Optional tibble of QA overrides passed to
#'   `transform_with_he_qa_overrides()`.
#' @param normalize_perspective_1L_lgl Logical scalar; if `TRUE` (default),
#'   stores original labels in `Perspective_Raw` and collapses labels matching
#'   `^healthcare`, `^payer`, or `societal` (case-insensitive) to canonical
#'   names.
#' @param perspective_priority_chr Character vector defining perspective rank
#'   order (highest to lowest priority, case-insensitive). Unlisted perspectives
#'   tie behind all listed values. Set to `NULL` or `character(0)` to disable
#'   perspective-rank deduplication.
#' @param outcome_priority_chr Character vector defining `Outcome_Measure` rank
#'   order (highest to lowest priority, case-insensitive). Unlisted values tie
#'   behind all listed values. Set to `NULL` or `character(0)` to disable
#'   outcome-rank deduplication.
#' @param dedup_order_1L_chr Character scalar specifying tie-breaking order
#'   when both `perspective_priority_chr` and `outcome_priority_chr` are
#'   active: `"perspective_first"` (default) or `"outcome_first"`.
#' @param suppress_unknown_ce_1L_lgl Logical scalar; if `TRUE` (default), drops
#'   rows whose `Cost_Effectiveness_Status` is `"Unknown"` (or `NA`) when at
#'   least one substantive row exists in the same group.
#' @param dedup_group_cols_chr Character vector of columns defining a unique
#'   comparison for perspective/outcome deduplication. Defaults to
#'   `c("Paper_id", "Final_Intervention", "Final_Comparator", "Time_Horizon")`.
#' @param unknown_group_cols_chr Character vector of additional grouping columns
#'   appended to `dedup_group_cols_chr` for `"Unknown"` suppression. Pass
#'   `character(0)` or `NULL` to suppress `"Unknown"` rows across perspectives
#'   and outcomes within each comparison. Defaults to
#'   `c("Perspective", "Outcome_Measure")`.
#'
#' @return Normalized and filtered tibble of International results.
#' @export
update_to_filter_intl <- function(
    tb,
    qa_overrides_tb = NULL,
    normalize_perspective_1L_lgl = TRUE,
    perspective_priority_chr = c("Healthcare", "Payer", "Societal", "Provider", "Unspecified_Multi_Perspective"),
    outcome_priority_chr = c("QALY", "DALY"),
    dedup_order_1L_chr = c("perspective_first", "outcome_first"),
    suppress_unknown_ce_1L_lgl = TRUE,
    dedup_group_cols_chr = c("Paper_id", "Final_Intervention", "Final_Comparator", "Time_Horizon"),
    unknown_group_cols_chr = c("Perspective", "Outcome_Measure")
) {
  dedup_order_1L_chr <- match.arg(dedup_order_1L_chr)

  for (flag_nm in c("normalize_perspective_1L_lgl", "suppress_unknown_ce_1L_lgl")) {
    val <- get(flag_nm, inherits = FALSE)
    if (!is.logical(val) || length(val) != 1L || is.na(val)) {
      stop("`", flag_nm, "` must be TRUE or FALSE.", call. = FALSE)
    }
  }

  clean_prio_chr <- function(x, arg_nm) {
    if (is.null(x) || length(x) == 0L) return(character(0))
    if (!is.character(x)) {
      stop("`", arg_nm, "` must be a character vector or NULL.", call. = FALSE)
    }
    unique(stringr::str_squish(x[!is.na(x) & nzchar(stringr::str_squish(x))]))
  }

  persp_prio_chr <- clean_prio_chr(perspective_priority_chr, "perspective_priority_chr")
  out_prio_chr   <- clean_prio_chr(outcome_priority_chr, "outcome_priority_chr")

  if (!is.null(dedup_group_cols_chr) && !is.character(dedup_group_cols_chr)) {
    stop("`dedup_group_cols_chr` must be a character vector or NULL.", call. = FALSE)
  }
  if (!is.null(unknown_group_cols_chr) && !is.character(unknown_group_cols_chr)) {
    stop("`unknown_group_cols_chr` must be a character vector or NULL.", call. = FALSE)
  }

  eff_dedup_grp_chr <- if (is.null(dedup_group_cols_chr)) {
    character(0)
  } else {
    unique(dedup_group_cols_chr[!is.na(dedup_group_cols_chr) & nzchar(dedup_group_cols_chr)])
  }
  eff_unk_extra_chr <- if (is.null(unknown_group_cols_chr)) {
    character(0)
  } else {
    unique(unknown_group_cols_chr[!is.na(unknown_group_cols_chr) & nzchar(unknown_group_cols_chr)])
  }

  work_tb <- if (!is.null(qa_overrides_tb) && nrow(qa_overrides_tb) > 0L) {
    transform_with_he_qa_overrides(tb, qa_overrides_tb)
  } else {
    tb
  }

  out_tb <- work_tb %>%
    transform_to_harmonize_pf_taxonomy()

  if (isTRUE(normalize_perspective_1L_lgl) && "Perspective" %in% names(out_tb)) {
    out_tb <- out_tb %>%
      dplyr::mutate(
        Perspective_Raw = .data[["Perspective"]],
        Perspective = dplyr::case_when(
          stringr::str_detect(.data[["Perspective"]], stringr::regex("^healthcare", ignore_case = TRUE)) ~ "Healthcare",
          stringr::str_detect(.data[["Perspective"]], stringr::regex("^payer", ignore_case = TRUE))      ~ "Payer",
          stringr::str_detect(.data[["Perspective"]], stringr::regex("societal", ignore_case = TRUE))    ~ "Societal",
          TRUE ~ .data[["Perspective"]]
        )
      )
  }

  run_rank_dedup_lgl <- (length(persp_prio_chr) > 0L || length(out_prio_chr) > 0L) && nrow(out_tb) > 0L
  if (run_rank_dedup_lgl) {
    if (length(eff_dedup_grp_chr) == 0L) {
      stop("`dedup_group_cols_chr` must contain at least one column when ranking is enabled.", call. = FALSE)
    }
    missing_grp_chr <- setdiff(eff_dedup_grp_chr, names(out_tb))
    if (length(missing_grp_chr) > 0L) {
      stop("Missing `dedup_group_cols_chr` column(s) in `tb`: ",
           paste(missing_grp_chr, collapse = ", "), call. = FALSE)
    }

    filter_by_persp <- function(df) {
      if (length(persp_prio_chr) == 0L || !"Perspective" %in% names(df)) return(df)
      p_key  <- stringr::str_squish(tolower(dplyr::coalesce(as.character(df[["Perspective"]]), "")))
      p_rank <- match(p_key, tolower(persp_prio_chr))
      p_rank[is.na(p_rank)] <- length(persp_prio_chr) + 1L
      df %>%
        dplyr::mutate(.persp_rank = p_rank) %>%
        dplyr::group_by(dplyr::across(dplyr::all_of(eff_dedup_grp_chr))) %>%
        dplyr::filter(.data[[".persp_rank"]] == min(.data[[".persp_rank"]], na.rm = TRUE)) %>%
        dplyr::ungroup() %>%
        dplyr::select(-".persp_rank")
    }

    filter_by_outcome <- function(df) {
      if (length(out_prio_chr) == 0L || !"Outcome_Measure" %in% names(df)) return(df)
      o_key  <- toupper(stringr::str_squish(dplyr::coalesce(as.character(df[["Outcome_Measure"]]), "")))
      o_rank <- match(o_key, toupper(out_prio_chr))
      o_rank[is.na(o_rank)] <- length(out_prio_chr) + 1L
      df %>%
        dplyr::mutate(.out_rank = o_rank) %>%
        dplyr::group_by(dplyr::across(dplyr::all_of(eff_dedup_grp_chr))) %>%
        dplyr::filter(.data[[".out_rank"]] == min(.data[[".out_rank"]], na.rm = TRUE)) %>%
        dplyr::ungroup() %>%
        dplyr::select(-".out_rank")
    }

    if (dedup_order_1L_chr == "perspective_first") {
      out_tb <- out_tb %>% filter_by_persp() %>% filter_by_outcome()
    } else {
      out_tb <- out_tb %>% filter_by_outcome() %>% filter_by_persp()
    }
  }

  if (isTRUE(suppress_unknown_ce_1L_lgl) && nrow(out_tb) > 0L) {
    unk_grp_chr <- intersect(unique(c(eff_dedup_grp_chr, eff_unk_extra_chr)), names(out_tb))
    if (length(unk_grp_chr) > 0L && "Cost_Effectiveness_Status" %in% names(out_tb)) {
      has_val_lgl <- if ("Cost_Effectiveness_Value" %in% names(out_tb)) {
        !is.na(out_tb[["Cost_Effectiveness_Value"]])
      } else {
        rep(FALSE, nrow(out_tb))
      }
      is_known_status_lgl <- dplyr::coalesce(as.character(out_tb[["Cost_Effectiveness_Status"]]), "Unknown") != "Unknown"

      out_tb <- out_tb %>%
        dplyr::mutate(
          .is_known_status = is_known_status_lgl,
          .is_substantive  = is_known_status_lgl | has_val_lgl
        ) %>%
        dplyr::group_by(dplyr::across(dplyr::all_of(unk_grp_chr))) %>%
        dplyr::filter(!any(.data[[".is_substantive"]]) | .data[[".is_known_status"]]) %>%
        dplyr::ungroup() %>%
        dplyr::select(-".is_known_status", -".is_substantive")
    }
  }

  out_tb
}

#' Deduplicate and Sort Pattern Vectors Longest-First Within a Named List
#'
#' Ensures greedy regex alternation matches longer multi-word phrases before
#' shorter substrings.
#'
#' @param patterns_ls Named list of character pattern vectors.
#'
#' @return Named list with each vector deduplicated and ordered by decreasing `nchar()`.
#' @export
update_to_normalized_list <- function(patterns_ls) {
  purrr::map(
    patterns_ls,
    function(patterns_chr) {
      uniq_chr <- unique(patterns_chr)
      uniq_chr[order(nchar(uniq_chr), decreasing = TRUE)]
    }
  )
}

#' Convert [[PAGEREF:...]] Markers into Live Word PAGEREF Fields & Enable updateFields
#' @export
update_vc_pageref_and_fields <- function(docx_path_1L) {
  stopifnot(file.exists(docx_path_1L))
  tmp_dir_1L <- tempfile("vc_ooxml_")
  dir.create(tmp_dir_1L, recursive = TRUE)
  on.exit(unlink(tmp_dir_1L, recursive = TRUE, force = TRUE), add = TRUE)

  officer::unpack_folder(file = docx_path_1L, folder = tmp_dir_1L)

  # 1. Replace [[PAGEREF:bookmark]] text runs with real OOXML w:fldSimple PAGEREF fields
  doc_xml_1L <- file.path(tmp_dir_1L, "word", "document.xml")
  dx <- xml2::read_xml(doc_xml_1L)
  ns <- xml2::xml_ns(dx)

  run_nodes <- xml2::xml_find_all(dx, ".//w:r[contains(., '[[PAGEREF:')]", ns = ns)
  n_replaced <- 0L
  for (nd in run_nodes) {
    txt_1L <- stringr::str_squish(xml2::xml_text(nd))
    m <- regexec("^\\[\\[PAGEREF:([A-Za-z0-9_]+)\\]\\]$", txt_1L)
    hits <- regmatches(txt_1L, m)[[1L]]
    if (length(hits) == 2L) {
      bkm_1L <- hits[2L]
      rpr_nd <- xml2::xml_find_first(nd, "./w:rPr", ns = ns)
      rpr_xml_1L <- if (!inherits(rpr_nd, "xml_missing")) as.character(rpr_nd) else ""
      frag_1L <- paste0(
        '<root xmlns:w="http://schemas.openxmlformats.org/wordprocessingml/2006/main">',
        '<w:fldSimple w:instr=" PAGEREF ', bkm_1L, ' \\h ">',
        '<w:r>', rpr_xml_1L, '<w:t>\u2014</w:t></w:r>',
        '</w:fldSimple></root>'
      )
      new_nd <- xml2::xml_children(xml2::read_xml(frag_1L))[[1L]]
      xml2::xml_replace(nd, new_nd)
      n_replaced <- n_replaced + 1L
    }
  }
  xml2::write_xml(dx, doc_xml_1L)

  # 2. Enable <w:updateFields w:val="true"/> in word/settings.xml
  set_xml_1L <- file.path(tmp_dir_1L, "word", "settings.xml")
  if (file.exists(set_xml_1L)) {
    sx <- xml2::read_xml(set_xml_1L)
    sns <- xml2::xml_ns(sx)
    uf_nd <- xml2::xml_find_first(sx, ".//w:updateFields", ns = sns)
    if (inherits(uf_nd, "xml_missing")) {
      xml2::xml_add_child(sx, "w:updateFields", "w:val" = "true")
    } else {
      xml2::xml_set_attr(uf_nd, "w:val", "true")
    }
    xml2::write_xml(sx, set_xml_1L)
  }

  officer::pack_folder(folder = tmp_dir_1L, target = docx_path_1L)
  invisible(n_replaced)
}

