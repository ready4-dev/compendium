#' Calculate Reviewer Verdict vs. Auto Verdict confusion matrix counts
#' @param sub_tb Filtered subset of `base_tb`.
#' @return Named list with `mat` (integer matrix), `row_lvls`, `col_lvls`, `n_total`, `n_diag`.
#' @export
calculate_confusion_mat_ls <- function(sub_tb) {
  core_lvls <- c("CE", "Marginally CE", "Not CE", "Uncertain")
  r_vals <- dplyr::coalesce(as.character(sub_tb[["Reviewer_Verdict"]]), "Not scored / blank")
  c_vals <- dplyr::coalesce(as.character(sub_tb[["Auto_Verdict"]]),     "Not scored / blank")

  row_lvls <- c(intersect(core_lvls, unique(r_vals)), setdiff(sort(unique(r_vals)), core_lvls))
  col_lvls <- c(intersect(core_lvls, unique(c_vals)), setdiff(sort(unique(c_vals)), core_lvls))

  if (length(row_lvls) == 0L || length(col_lvls) == 0L) {
    return(list(mat = matrix(0L, nrow = 0L, ncol = 0L), row_lvls = character(0), col_lvls = character(0), n_total = 0L, n_diag = 0L))
  }

  tab <- table(factor(r_vals, levels = row_lvls), factor(c_vals, levels = col_lvls))
  mat <- unclass(tab)
  common_lvls <- intersect(row_lvls, col_lvls)
  n_diag <- sum(vapply(common_lvls, function(lv) as.integer(mat[lv, lv]), integer(1L)))

  list(
    mat      = mat,
    row_lvls = row_lvls,
    col_lvls = col_lvls,
    n_total  = as.integer(sum(mat)),
    n_diag   = as.integer(n_diag)
  )
}

#' Calculate comparable time horizon in years for hierarchy ranking
#' @param horizon_chr Character vector of time horizon labels.
#' @return Numeric vector in years (`Inf` for lifetime, `-Inf` for missing/unparseable).
#' @export
calculate_horizon_yrs_dbl <- function(horizon_chr) {
  z <- tolower(stringr::str_squish(dplyr::coalesce(as.character(horizon_chr), "")))
  out_dbl <- rep(-Inf, length(z))

  is_life <- grepl("\\blife[- ]?time\\b|\\buntil\\s+death\\b|\\bwhole\\s+life\\b", z)
  out_dbl[is_life] <- Inf

  idx_num <- which(
    !is_life & nzchar(z) &
      !grepl("^(not\\s+stated|not\\s+reported|nr|na|unclear|unspecified|—)\\z", z, perl = TRUE)
  )
  for (i in idx_num) {
    s <- z[i]
    nums <- suppressWarnings(as.numeric(unlist(regmatches(s, gregexpr("\\d+(?:\\.\\d+)?", s)))))
    nums <- nums[!is.na(nums)]
    if (length(nums) == 0L) next
    val <- max(nums)

    mult <- dplyr::case_when(
      grepl("\\byear|\\byrs?\\b", s)             ~ 1,
      grepl("\\bmonth|\\bmths?\\b|\\bmos?\\b", s) ~ 1 / 12,
      grepl("\\bweek|\\bwks?\\b", s)             ~ 1 / 52,
      grepl("\\bday|\\bdays\\b", s)              ~ 1 / 365.25,
      TRUE                                       ~ NA_real_
    )
    if (!is.na(mult)) out_dbl[i] <- val * mult
  }
  out_dbl
}

#' Calculate whether an arm label represents standalone pharmacotherapy/medication only
#' @param arm_chr Character vector of intervention or comparator names.
#' @param extra_med_terms_chr Optional character vector of additional regex terms to treat as standalone medications.
#' @return Logical vector (`TRUE` for pure medication arms like `SSRI`, `Pharmacotherapy alone`,
#'   `ADM monotherapy`; `FALSE` for combined psychosocial + medication arms like `CBT + SSRI`).
#' @export
calculate_med_only_arm_lgl <- function(arm_chr, extra_med_terms_chr = NULL) {
  base_chr <- transform_arm_base_chr(arm_chr)
  core_terms_chr <- c(
    "pharmacotherap\\w*", "ssris?", "snris?", "tcas?", "maois?", "adms?",
    "antidepressant\\w*", "antipsychotic\\w*", "medication\\w*", "meds?",
    "drug(?:\\s+therap\\w*)?", "mood\\s+stabilis\\w*", "mood\\s+stabiliz\\w*", "benzodiazepin\\w*",
    "fluoxetine", "sertraline", "citalopram", "escitalopram", "paroxetine", "fluvoxamine",
    "venlafaxine", "desvenlafaxine", "duloxetine", "bupropion", "mirtazapine", "amitriptyline",
    "imipramine", "nortriptyline", "clomipramine", "trazodone", "vortioxetine", "agomelatine",
    "lithium", "valproate", "lamotrigine", "quetiapine", "olanzapine", "risperidone",
    "aripiprazole", "clozapine", "haloperidol", "methylphenidate", "atomoxetine",
    "dexamphetamine", "lisdexamfetamine", "ketamine", "esketamine"
  )
  all_terms_chr <- unique(c(core_terms_chr, as.character(extra_med_terms_chr)))
  all_terms_chr <- all_terms_chr[!is.na(all_terms_chr) & nzchar(trimws(all_terms_chr))]

  med_pat <- paste0(
    "^(?:(?:oral|generic|standard|usual|adjunctive|continuation|maintenance|first[- ]?line|second[- ]?line|combined|combination|acute)\\s+)*",
    "(?:", paste(all_terms_chr, collapse = "|"), ")",
    "(?:\\s+(?:alone|only|monotherapy|therapy|treatment|medication|medications))?\\z"
  )

  vapply(base_chr, function(s) {
    if (!nzchar(s) || s %in% c("na", "<na>", "not stated", "—")) return(FALSE)
    parts <- trimws(unlist(strsplit(s, "\\s*(?:\\+|&|/|\\band\\b|\\bwith\\b|\\bplus\\b)\\s*", perl = TRUE)))
    parts <- parts[nzchar(parts)]
    if (length(parts) == 0L) return(FALSE)
    all(grepl(med_pat, parts, perl = TRUE))
  }, logical(1L))
}

#' Calculate numeric perspective priority rank from a configurable preference sequence
#' @param persp_chr Character vector of perspective labels.
#' @param persp_priority_chr Character permutation of `c("Societal", "Healthcare", "Payer")`.
#' @return Integer rank vector (`1` = highest priority, `4` = other named perspective, `5` = unspecified/blank).
#' @export
calculate_persp_rank_int <- function(persp_chr,
                                     persp_priority_chr = c("Societal", "Healthcare", "Payer")) {
  p_raw  <- tolower(stringr::str_squish(dplyr::coalesce(as.character(persp_chr), "")))
  norm_p <- tolower(trimws(as.character(persp_priority_chr)))
  norm_p <- ifelse(
    grepl("health", norm_p), "healthcare",
    ifelse(
      grepl("soc", norm_p), "societal",
      ifelse(grepl("pay|gov|insur", norm_p), "payer", norm_p)
    )
  )
  valid_chr <- c("societal", "healthcare", "payer")
  if (!all(norm_p %in% valid_chr) || length(unique(norm_p)) != 3L) {
    stop("`persp_priority_chr` must be a permutation of c('Societal', 'Healthcare', 'Payer').", call. = FALSE)
  }

  pats_ls <- list(
    societal   = "societal",
    healthcare = "health\\s*care|health\\s*system|provider|nhs|medical",
    payer      = "payer|insurer|third[- ]?party|government|public"
  )

  rank_int <- rep(5L, length(p_raw))
  has_txt  <- nzchar(p_raw) & !grepl("^unspecified\\z", p_raw, perl = TRUE)
  rank_int[has_txt] <- 4L

  for (k in rev(seq_along(norm_p))) {
    hit <- grepl(pats_ls[[norm_p[k]]], p_raw)
    rank_int[hit] <- as.integer(k)
  }
  rank_int
}

#' Calculate one summary row for the Overview scope breakdown table
#' @param sub_tb Filtered subset of `base_tb`.
#' @param label_1L_chr Row label for the record tier.
#' @return One-row summary tibble.
#' @export
calculate_scope_row_tb <- function(sub_tb, label_1L_chr) {
  n_rec <- nrow(sub_tb)
  n_std <- dplyr::n_distinct(sub_tb[["Study_ID"]])
  n_agr <- sum(sub_tb[["Review_Status"]] == "Agreed", na.rm = TRUE)
  n_ver <- sum(sub_tb[["Review_Status"]] == "Verify in paper (no CI extracted)", na.rm = TRUE)
  n_dis <- sum(sub_tb[["Review_Status"]] == "Action: Check disagreement", na.rm = TRUE)
  n_oth <- n_rec - n_agr - n_ver - n_dis
  pct_a <- if (n_rec > 0L) paste0(round(100 * n_agr / n_rec, 1L), "%") else "—"

  dplyr::tibble(
    `Record Set`                     = label_1L_chr,
    `Studies`                        = n_std,
    `Records`                        = n_rec,
    `Agreed`                         = n_agr,
    `Verify in Paper (No CI)`        = n_ver,
    `Disagreements`                  = n_dis,
    `Other / Judgement / Not Scored` = n_oth,
    `Exact Agreement`                = pct_a
  )
}


