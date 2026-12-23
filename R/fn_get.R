#' Identify active-verb dominance phrasing
#'
#' Detects active-verb phrases such as "Dominated both intervention" that
#' indicate dominance over comparators rather than passive domination.
#'
#' @param text_chr Character vector of result text strings.
#' @return Logical vector indicating active-verb dominance.
#' @export
get_active_dom_lgl <- function(text_chr) {
  txt_low_chr <- tolower(dplyr::coalesce(as.character(text_chr), ""))
  pat_1L_chr <- paste0(
    "\\bdominated\\s+(?:both|all)(?:\\s+(?:other|competing|remaining))?\\s+",
    "(?:interventions?|arms?|comparators?|alternatives?|options?|treatments?|",
    "therap(?:y|ies)|strateg(?:y|ies)|groups?)\\b"
  )
  grepl(pat_1L_chr, txt_low_chr, perl = TRUE)
}

#' Extract Sorted Unique Non-Placeholder Tokens From a Character Vector
#'
#' Splits strings on pipe (`|`) or comma (`,`) delimiters, squishes whitespace,
#' and removes empty strings and placeholder labels (`"Unspecified"`,
#' `"General / None"`, `"NA"`).
#'
#' @param vec Vector coercible to character containing delimited tokens.
#'
#' @return Sorted character vector of unique active tokens.
#' @export
get_active_tokens_chr <- function(vec) {
  toks <- unlist(stringr::str_split(as.character(vec), "\\s*[|,]\\s*"))
  toks <- stringr::str_squish(toks)
  sort(unique(toks[nzchar(toks) & !toks %in% c("Unspecified", "General / None", "NA")]))
}

#' Extract Deduplicated Base Menu Codes With Optional Compound-Token Splitting
#'
#' Extracts active menu tokens via [get_menu_tokens_chr()], splits space-separated
#' compound tokens when every constituent word matches a known codebook entry in
#' `cb_norm_set_chr`, strips trailing `+` qualifiers via
#' [transform_to_strip_trailing_plus()], and deduplicates case- and
#' separator-insensitively.
#'
#' @param vec Vector coercible to character containing delimited menu tokens.
#' @param cb_norm_set_chr Character vector of upper-cased, space-normalized
#'   codebook keys used to validate multi-word token splitting.
#'
#' @return Sorted character vector of unique base menu codes.
#' @export
get_base_menu_codes_chr <- function(vec, cb_norm_set_chr = character()) {
  toks <- get_menu_tokens_chr(vec)

  expanded_toks <- unlist(lapply(toks, function(tk) {
    parts <- unlist(stringr::str_split(tk, "\\s+"))
    if (length(parts) > 1L) {
      parts_norm <- stringr::str_to_upper(
        stringr::str_replace_all(transform_to_strip_trailing_plus(parts), "[-_]+", " ")
      )
      if (all(parts_norm %in% cb_norm_set_chr)) {
        return(parts)
      }
    }
    tk
  }))

  base_toks <- transform_to_strip_trailing_plus(expanded_toks)
  norm_key  <- stringr::str_to_upper(stringr::str_replace_all(base_toks, "[-_]+", " "))
  sort(base_toks[!duplicated(norm_key)])
}

#' Strip Bare-Dollar Disambiguation Suffix From Currency Codes
#'
#' @param curr_code_chr Character vector of currency codes (such as
#'   `"AUD_BARE_DOLLAR"`).
#'
#' @return Character vector with any trailing `"_BARE_DOLLAR"` suffix removed.
#' @export
get_canonical_currency_chr <- function(curr_code_chr) {
  stringr::str_remove(as.character(curr_code_chr), "_BARE_DOLLAR$")
}

#' Return Canonical Country-Alias, ISO3, and Currency Lookup Table
#'
#' Centralizes lowercase country/alias keys, canonical country names, ISO-3
#' country codes, and ISO-4217 currency codes for harmonised lookups across
#' study metadata, macro index retrieval, and PPP/CPI conversion.
#'
#' @return Tibble with columns `Alias_Key`, `Country_Canonical`, `ISO3`, and
#'   `Currency_Code`.
#' @keywords internal
get_canonical_country_curr_tb <- function() {
  tibble::tribble(
    ~Alias_Key,                 ~Country_Canonical, ~ISO3, ~Currency_Code,
    "au",                       "australia",        "AUS", "AUD",
    "aus",                      "australia",        "AUS", "AUD",
    "australia",                "australia",        "AUS", "AUD",
    "uk",                       "united kingdom",   "GBR", "GBP",
    "u.k.",                     "united kingdom",   "GBR", "GBP",
    "gbr",                      "united kingdom",   "GBR", "GBP",
    "united kingdom",           "united kingdom",   "GBR", "GBP",
    "england",                  "united kingdom",   "GBR", "GBP",
    "scotland",                 "united kingdom",   "GBR", "GBP",
    "wales",                    "united kingdom",   "GBR", "GBP",
    "us",                       "united states",    "USA", "USD",
    "u.s.",                     "united states",    "USA", "USD",
    "usa",                      "united states",    "USA", "USD",
    "u.s.a.",                   "united states",    "USA", "USD",
    "united states",            "united states",    "USA", "USD",
    "united states of america", "united states",    "USA", "USD",
    "nz",                       "new zealand",      "NZL", "NZD",
    "nzl",                      "new zealand",      "NZL", "NZD",
    "new zealand",              "new zealand",      "NZL", "NZD",
    "ca",                       "canada",           "CAN", "CAD",
    "can",                      "canada",           "CAN", "CAD",
    "canada",                   "canada",           "CAN", "CAD",
    "nl",                       "netherlands",      "NLD", "EUR",
    "nld",                      "netherlands",      "NLD", "EUR",
    "netherlands",              "netherlands",      "NLD", "EUR",
    "the netherlands",          "netherlands",      "NLD", "EUR",
    "de",                       "germany",          "DEU", "EUR",
    "deu",                      "germany",          "DEU", "EUR",
    "germany",                  "germany",          "DEU", "EUR",
    "fr",                       "france",           "FRA", "EUR",
    "fra",                      "france",           "FRA", "EUR",
    "france",                   "france",           "FRA", "EUR",
    "es",                       "spain",            "ESP", "EUR",
    "esp",                      "spain",            "ESP", "EUR",
    "spain",                    "spain",            "ESP", "EUR",
    "it",                       "italy",            "ITA", "EUR",
    "ita",                      "italy",            "ITA", "EUR",
    "italy",                    "italy",            "ITA", "EUR",
    "ie",                       "ireland",          "IRL", "EUR",
    "irl",                      "ireland",          "IRL", "EUR",
    "ireland",                  "ireland",          "IRL", "EUR",
    "fi",                       "finland",          "FIN", "EUR",
    "fin",                      "finland",          "FIN", "EUR",
    "finland",                  "finland",          "FIN", "EUR",
    "be",                       "belgium",          "BEL", "EUR",
    "bel",                      "belgium",          "BEL", "EUR",
    "belgium",                  "belgium",          "BEL", "EUR",
    "at",                       "austria",          "AUT", "EUR",
    "aut",                      "austria",          "AUT", "EUR",
    "austria",                  "austria",          "AUT", "EUR",
    "pt",                       "portugal",         "PRT", "EUR",
    "prt",                      "portugal",         "PRT", "EUR",
    "portugal",                 "portugal",         "PRT", "EUR",
    "gr",                       "greece",           "GRC", "EUR",
    "grc",                      "greece",           "GRC", "EUR",
    "greece",                   "greece",           "GRC", "EUR",
    "se",                       "sweden",           "SWE", "SEK",
    "swe",                      "sweden",           "SWE", "SEK",
    "sweden",                   "sweden",           "SWE", "SEK",
    "no",                       "norway",           "NOR", "NOK",
    "nor",                      "norway",           "NOR", "NOK",
    "norway",                   "norway",           "NOR", "NOK",
    "dk",                       "denmark",          "DNK", "DKK",
    "dnk",                      "denmark",          "DNK", "DKK",
    "denmark",                  "denmark",          "DNK", "DKK",
    "ch",                       "switzerland",      "CHE", "CHF",
    "che",                      "switzerland",      "CHE", "CHF",
    "switzerland",              "switzerland",      "CHE", "CHF",
    "jp",                       "japan",            "JPN", "JPY",
    "jpn",                      "japan",            "JPN", "JPY",
    "japan",                    "japan",            "JPN", "JPY",
    "kr",                       "south korea",      "KOR", "KRW",
    "kor",                      "south korea",      "KOR", "KRW",
    "south korea",              "south korea",      "KOR", "KRW",
    "republic of korea",        "south korea",      "KOR", "KRW",
    "sg",                       "singapore",        "SGP", "SGD",
    "sgp",                      "singapore",        "SGP", "SGD",
    "singapore",                "singapore",        "SGP", "SGD",
    "hk",                       "hong kong",        "HKG", "HKD",
    "hkg",                      "hong kong",        "HKG", "HKD",
    "hong kong",                "hong kong",        "HKG", "HKD",
    "cn",                       "china",            "CHN", "CNY",
    "chn",                      "china",            "CHN", "CNY",
    "china",                    "china",            "CHN", "CNY"
  )
}

#' Extract Cost-Effectiveness Point Estimates and Uncertainty Bounds From Extended Text
#'
#' Parses free-text extended results (`extended_tb`) and optional structured
#' summary rows (`summary_tb`) to extract ICER, INMB, and ROI point estimates,
#' confidence/uncertainty intervals, dominance/inferiority statuses, analysis
#' type, perspective, time horizon, and arm labels using `ontology_ls`.
#'
#' @param extended_tb Data frame or tibble containing `Paper_id` (or `paper_id`)
#'   and free-text `Results` (or `Result`/`Text`).
#' @param summary_tb Optional summary data frame or tibble providing baseline
#'   context and summary cost-effectiveness cells.
#' @param ontology_ls Health-economic extraction ontology list returned by
#'   [make_he_extraction_ontology_ls()].
#'
#' @return Tibble of extracted cost-effectiveness estimates and bounds.
#' @export
get_ce_bounds_from_extended_tb <- function(
    extended_tb,
    summary_tb = NULL,
    ontology_ls = make_he_extraction_ontology_ls()
) {
  empty_ce_tb <- tibble::tibble(
    Paper_id = character(),
    Ext_Source = character(),
    Metric_Type = character(),
    Cost_Subtype = character(),
    CE_Subtype = character(),
    Ext_Analysis_Type = character(),
    Ext_Perspective = character(),
    Ext_Time_Horizon = character(),
    Ext_Intervention = character(),
    Ext_Comparator = character(),
    Ext_Outcome_Measure = character(),
    Ext_Point_Estimate = numeric(),
    Ext_Point_Status = character(),
    Ext_CI_Lower = numeric(),
    Ext_CI_Upper = numeric(),
    Ext_CI_Lower_Status = character(),
    Ext_CI_Upper_Status = character(),
    Ext_Metric_Text = character()
  )

  mult_map <- ontology_ls$scale_multipliers
  curr_pat <- ontology_ls$currency_re_chr

  get_cleaned_header_chr <- function(x) {
    x %>%
      stringr::str_remove("^[-*\u2022\\d.)\\s]+") %>%
      stringr::str_remove(":\\s*$") %>%
      stringr::str_squish()
  }

  get_horizon_chr <- function(x) {
    if (is.na(x) || !nzchar(x)) return(NA_character_)
    m <- stringr::str_match(
      x,
      "(?i)\\b(\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?|lifetime|life[-\\s]?time)\\b"
    )
    if (is.na(m[1L, 2L])) return(NA_character_)
    h <- stringr::str_squish(stringr::str_to_lower(m[1L, 2L]))
    h <- stringr::str_replace(h, "\\s+", "-")
    h <- stringr::str_replace(h, "(?:years|yrs|yr)$", "year")
    h <- stringr::str_replace(h, "(?:months|mos|mo)$", "month")
    h <- stringr::str_replace(h, "(?:weeks|wks|wk)$", "week")
    dplyr::case_when(
      h == "12-month" ~ "1-year",
      h == "24-month" ~ "2-year",
      h == "36-month" ~ "3-year",
      h == "60-month" ~ "5-year",
      TRUE ~ h
    )
  }

  get_ce_subtype_chr <- function(x) {
    xl <- stringr::str_to_lower(dplyr::coalesce(x, ""))
    dplyr::case_when(
      stringr::str_detect(xl, "\\b(?:i?nmb|i?nhb)\\b|net\\s+(?:monetary|health)\\s+benefit") ~ "INMB",
      stringr::str_detect(xl, "\\b(?:roi|bcr)\\b|return\\s+on\\s+investment|benefit[-\\s]cost\\s+ratio") ~ "ROI",
      TRUE ~ "ICER"
    )
  }

  get_scaled_number_dbl <- function(tok, fallback_mult = 1) {
    if (is.na(tok) || !nzchar(stringr::str_squish(tok))) return(NA_real_)
    s <- stringr::str_squish(tok)
    s <- stringr::str_replace_all(s, "[\u2212\u2013\u2014]", "-")
    s <- stringr::str_remove_all(s, "(?i)/\\s*(?:QALYs?|DALYs?|LYGs?|person|patient|year|yr|case)\\b")
    s <- stringr::str_remove_all(s, "(?i)\\bper\\s+(?:QALYs?|DALYs?|LYGs?|person|patient|year|yr|case)\\b")
    s <- stringr::str_remove_all(s, "(?i)\\b\\d+(?:\\.\\d+)?\\s*%\\s*(?:CI|UI|CrI)?\\b")
    s <- stringr::str_remove_all(s, "(?i)\\b\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?\\b")

    pat <- paste0(
      "(?i)([+-])?\\s*(?:", curr_pat, ")?\\s*([+-])?\\s*",
      "(\\d{1,3}(?:,\\d{3})+|\\d+)(?:\\.(\\d+))?\\s*",
      "(billion|bn|million|mn|thousand|k|m|b)?\\b"
    )
    m <- stringr::str_match(s, pat)
    if (is.na(m[1L, 4L])) return(NA_real_)

    sgn <- if (identical(m[1L, 2L], "-") || identical(m[1L, 3L], "-")) -1 else 1
    int_part <- stringr::str_remove_all(m[1L, 4L], ",")
    dec_part <- if (!is.na(m[1L, 5L]) && nzchar(m[1L, 5L])) paste0(".", m[1L, 5L]) else ""
    base_val <- suppressWarnings(as.numeric(paste0(int_part, dec_part)))
    if (is.na(base_val)) return(NA_real_)

    mult_tok <- stringr::str_to_lower(dplyr::coalesce(m[1L, 6L], ""))
    mult <- if (nzchar(mult_tok) && mult_tok %in% names(mult_map)) {
      unname(mult_map[[mult_tok]])
    } else {
      fallback_mult
    }
    sgn * base_val * mult
  }

  get_trailing_mult_dbl <- function(tok) {
    if (is.na(tok)) return(1)
    m <- stringr::str_match(tok, "(?i)\\d+(?:\\.\\d+)?\\s*(billion|bn|million|mn|thousand|k|m|b)\\b")
    mt <- stringr::str_to_lower(dplyr::coalesce(m[1L, 2L], ""))
    if (nzchar(mt) && mt %in% names(mult_map)) unname(mult_map[[mt]]) else 1
  }

  get_ce_bound_ls <- function(tok, fallback_mult = 1) {
    if (is.na(tok) || !nzchar(stringr::str_squish(tok))) {
      return(list(val = NA_real_, status = NA_character_))
    }
    tl <- stringr::str_to_lower(stringr::str_squish(tok))
    if (stringr::str_detect(tl, "\\bdominant\\b") && !stringr::str_detect(tl, "\\bdominated\\b")) {
      return(list(val = NA_real_, status = "Dominant"))
    }
    if (stringr::str_detect(tl, "\\bdominated\\b")) {
      return(list(val = NA_real_, status = "Dominated"))
    }
    if (stringr::str_detect(tl, "\\bnon[- ]?inferior(?:ity)?\\b|no\\s+(?:statistically\\s+)?significant\\s+differences?|\\bcost[- ]?neutral\\b|\\bequivalen(?:t|ce)\\b")) {
      return(list(val = NA_real_, status = "Similar"))
    }
    v <- get_scaled_number_dbl(tok, fallback_mult = fallback_mult)
    if (!is.na(v)) return(list(val = v, status = "Numeric"))
    list(val = NA_real_, status = NA_character_)
  }

  get_ce_interval_ls <- function(txt) {
    empty_ci <- list(lo = NA_real_, hi = NA_real_, lo_st = NA_character_, hi_st = NA_character_)

    parens <- stringr::str_extract_all(txt, "\\([^()]+\\)")[[1L]]
    cand_inners <- stringr::str_remove_all(parens, "^\\(|\\)$")
    cand_inners <- cand_inners[stringr::str_detect(
      cand_inners,
      "(?i)\\b(?:CI|UI|CrI|dominant|dominated)\\b|\\d.*(?:\\bto\\b|\\band\\b|;|[\u2013\u2014-]).*\\d"
    )]

    ci_inner <- if (length(cand_inners) > 0L) {
      cand_inners[1L]
    } else {
      m2 <- stringr::str_match(txt, "(?i)(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]+(.+)$")
      m2[1L, 2L]
    }
    if (is.na(ci_inner)) return(empty_ci)

    ci_inner <- stringr::str_remove(ci_inner, "(?i)^(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]*")
    ci_inner <- stringr::str_squish(ci_inner)

    parts <- unlist(stringr::str_split(ci_inner, "(?i)\\s+(?:to|and)\\s+|\\s*;\\s*"))
    if (length(parts) != 2L) {
      parts <- unlist(stringr::str_split(
        ci_inner,
        "(?<=\\d|[kKmMbBnN]|ominant|ominated)\\s*[\u2013\u2014-]\\s*(?=[+-]?(?:\\d|[A-Za-z$\u00a3\u20ac\u00a5]))"
      ))
    }
    if (length(parts) != 2L) return(empty_ci)

    hi_mult <- get_trailing_mult_dbl(parts[2L])
    b1 <- get_ce_bound_ls(parts[1L], fallback_mult = hi_mult)
    b2 <- get_ce_bound_ls(parts[2L], fallback_mult = 1)
    if (is.na(b1$status) || is.na(b2$status)) return(empty_ci)

    if (b1$status == "Numeric" && b2$status == "Numeric") {
      return(list(
        lo = min(b1$val, b2$val),
        hi = max(b1$val, b2$val),
        lo_st = "Numeric",
        hi_st = "Numeric"
      ))
    }
    list(lo = b1$val, hi = b2$val, lo_st = b1$status, hi_st = b2$status)
  }

  validate_ce_segment_lgl <- function(seg) {
    sl <- stringr::str_to_lower(seg)
    stringr::str_detect(
      sl,
      "\\b(?:icer|icur|inmb|nmb|inhb|nhb|roi|bcr)\\b|incremental\\s+cost[-\\s]effectiveness|incremental\\s+cost[-\\s]utility|net\\s+(?:monetary|health)\\s+benefit|return\\s+on\\s+investment|benefit[-\\s]cost\\s+ratio|\\bcost\\s*(?:/|per)\\s*(?:qaly|daly|lyg|life[-\\s]?year|case|responder|remission|avoided|averted)|/\\s*(?:qaly|daly|lyg)"
    )
  }

  get_ce_metric_chunks_chr <- function(txt) {
    unlist(stringr::str_split(
      txt,
      "(?i)\\s+(?=(?:ICER|ICUR|i?NMB|i?NHB|ROI|BCR|Incremental\\s+NMB|Incremental\\s+net\\s+(?:monetary|health)\\s+benefit|Return\\s+on\\s+investment)\\b)"
    ))
  }

  make_ce_segment_row_tb <- function(
    seg, raw_line, pid, src_label, cur_analysis, cur_persp, cur_horiz, cur_int, cur_comp, cur_meas = NA_character_
  ) {
    is_non_ce_cost_or_out <- !validate_ce_segment_lgl(seg) &&
      !stringr::str_detect(stringr::str_to_lower(seg), "\\b(?:dominant|dominated)\\b") &&
      stringr::str_detect(
        stringr::str_to_lower(seg),
        "\\b(?:incremental\\s+(?:annual\\s+|net\\s+|total\\s+)?costs?|cost\\s+savings?|incremental\\s+(?:outcomes?|qalys?|dalys?))\\b"
      )
    if (is_non_ce_cost_or_out) return(NULL)
    if (!validate_ce_segment_lgl(seg) && src_label != "Summary") return(NULL)

    ci_ls <- get_ce_interval_ls(seg)
    if (is.na(ci_ls$lo_st) || is.na(ci_ls$hi_st)) return(NULL)

    ce_sub   <- get_ce_subtype_chr(seg)
    seg_int  <- cur_int
    seg_comp <- cur_comp

    arm_m <- stringr::str_match(seg, "^(?:\\(\\d+\\)\\s*)?([^:]{2,75}):\\s*(.+)$")
    if (!is.na(arm_m[1L, 2L])) {
      cand_hdr <- get_cleaned_header_chr(arm_m[1L, 2L])
      if (!validate_ce_segment_lgl(cand_hdr) &&
          !stringr::str_detect(stringr::str_to_lower(cand_hdr), "\\b(?:perspective|horizon|dominant|dominated|nr|not\\s+reported)\\b")) {
        if (stringr::str_detect(cand_hdr, "(?i)\\b(?:vs\\.?|versus|compared\\s+to)\\b")) {
          vp <- stringr::str_split(cand_hdr, "(?i)\\s+(?:vs\\.?|versus|compared\\s+to)\\s+", n = 2L)[[1L]]
          seg_int  <- get_cleaned_header_chr(vp[1L])
          seg_comp <- get_cleaned_header_chr(vp[2L])
        } else {
          seg_int <- cand_hdr
        }
        seg <- arm_m[1L, 3L]
      }
    }

    pre_ci <- stringr::str_remove(
      seg,
      "\\((?:[^()]*?(?:CI|UI|CrI|dominant|dominated)|[^()]*?\\d\\s*(?:to|\\band\\b|;|[\u2013\u2014-])\\s*\\d)[^()]*\\).*$"
    )
    pre_ci <- stringr::str_remove(pre_ci, "(?i)\\b(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]+.*$")
    pre_ci <- stringr::str_remove_all(pre_ci, "\\([^()]*\\)")
    pre_low <- stringr::str_to_lower(pre_ci)

    if (stringr::str_detect(pre_low, "\\bdominant\\b") && !stringr::str_detect(pre_low, "\\bdominated\\b")) {
      pt_val <- NA_real_
      pt_st  <- "Dominant"
    } else if (stringr::str_detect(pre_low, "\\bdominated\\b")) {
      pt_val <- NA_real_
      pt_st  <- "Dominated"
    } else if (stringr::str_detect(pre_low, "\\bnon[- ]?inferior(?:ity)?\\b|no\\s+(?:statistically\\s+)?significant\\s+differences?|\\bcost[- ]?neutral\\b|\\bequivalen(?:t|ce)\\b")) {
      pt_val <- NA_real_
      pt_st  <- "Similar"
    } else if (stringr::str_detect(
      stringr::str_squish(pre_low),
      "^(?:(?:icer|icur|bcr|roi|inmb|nmb)\\s*[:=\\-\u2013\u2014]?\\s*)?(?:nr|not\\s+reported|n\\.?/?a\\.?)(?![a-z])"
    )) {
      pt_val <- NA_real_
      pt_st <- NA_character_
    }
    else {
      pt_val <- get_scaled_number_dbl(pre_ci)
      pt_st <- if (!is.na(pt_val))
        "Numeric"
      else NA_character_
    }

    if (identical(pt_st, "Numeric") && identical(ci_ls$lo_st, "Numeric") && identical(ci_ls$hi_st, "Numeric")) {
      if (pt_val < (ci_ls$lo - 1e-6) || pt_val > (ci_ls$hi + 1e-6)) return(NULL)
    }

    tibble::tibble(
      Paper_id = pid,
      Ext_Source = src_label,
      Metric_Type = "Cost_Effectiveness",
      Cost_Subtype = NA_character_,
      CE_Subtype = ce_sub,
      Ext_Analysis_Type = cur_analysis,
      Ext_Perspective = dplyr::coalesce(get_ontology_perspective_chr(seg, ontology_ls), cur_persp),
      Ext_Time_Horizon = dplyr::coalesce(get_horizon_chr(seg), cur_horiz),
      Ext_Intervention = seg_int,
      Ext_Comparator = seg_comp,
      Ext_Outcome_Measure = dplyr::coalesce(get_ontology_outcome_chr(seg, ontology_ls), cur_meas),
      Ext_Point_Estimate = pt_val,
      Ext_Point_Status = pt_st,
      Ext_CI_Lower = ci_ls$lo,
      Ext_CI_Upper = ci_ls$hi,
      Ext_CI_Lower_Status = ci_ls$lo_st,
      Ext_CI_Upper_Status = ci_ls$hi_st,
      Ext_Metric_Text = raw_line
    )
  }

  get_paper_ce_lines_tb <- function(pid, raw_txt) {
    if (is.na(raw_txt) || !nzchar(stringr::str_squish(raw_txt))) return(empty_ce_tb)
    lines_chr <- stringr::str_squish(unlist(stringr::str_split(raw_txt, "\\r?\\n")))
    lines_chr <- lines_chr[nzchar(lines_chr)]

    cur_analysis <- "Base_Case"
    cur_persp    <- NA_character_
    cur_horiz    <- NA_character_
    cur_int      <- NA_character_
    cur_comp     <- NA_character_
    rows_ls <- list()

    for (ln in lines_chr) {
      ln_low <- stringr::str_to_lower(ln)

      if (stringr::str_detect(ln_low, "\\bsensitivity\\s+analys|\\bscenario\\s+analys|\\bsubgroup\\s+analys|\\bthreshold\\s+analys|\\bdsa\\b|\\bpsa\\b")) {
        cur_analysis <- "Sensitivity"
        next
      }
      if (stringr::str_detect(ln_low, "\\bbase[-\\s]?case\\b|\\bprimary\\s+analys")) {
        cur_analysis <- "Base_Case"
        next
      }

      has_num <- stringr::str_detect(ln, "\\d")

      if (!has_num && !is.na(get_ontology_perspective_chr(ln, ontology_ls)) &&
          stringr::str_detect(ln_low, "^(?:health[-\\s]?care(?:\\s+sector|\\s+system|\\s+payer|\\s+provider)?|health\\s+sector|societal|payer|third[-\\s]?party|government|public\\s+sector)(?:\\s+perspective)?(?:\\s*\\([^()]*\\))?[:\\s]*$")) {
        cur_persp <- get_ontology_perspective_chr(ln, ontology_ls)
        next
      }

      if (!stringr::str_detect(ln_low, "\\b(?:cost|outcome|qaly|daly|lyg|icer|savings|ratio)\\b") &&
          !stringr::str_detect(ln, curr_pat) &&
          stringr::str_detect(ln_low, "^(?:(?:time\\s+horizon|follow[-\\s]?up)[:\\s]+)?(?:\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?|lifetime|life[-\\s]?time)(?:\\s+(?:time\\s+horizon|horizon|follow[-\\s]?up))?(?:\\s*\\([^()]*\\))?[:\\s]*$")) {
        h_det <- get_horizon_chr(ln)
        if (!is.na(h_det)) cur_horiz <- h_det
        next
      }

      if (!stringr::str_detect(ln_low, "^(?:incremental|cost|outcome|icer|icur|inmb|nmb|roi|bcr)\\b") &&
          stringr::str_detect(ln, "(?i)\\b(?:vs\\.?|versus|compared\\s+to)\\b") &&
          !stringr::str_detect(ln, "(?i)\\b95%\\s*(?:CI|UI)\\b")) {
        vs_parts <- stringr::str_split(ln, "(?i)\\s+(?:vs\\.?|versus|compared\\s+to)\\s+", n = 2L)[[1L]]
        cur_int  <- get_cleaned_header_chr(vs_parts[1L])
        cur_comp <- get_cleaned_header_chr(vs_parts[2L])
        next
      }

      if (!has_num && !stringr::str_detect(ln_low, "\\b(?:dominant|dominated|nr|not\\s+reported|n/a|ns)\\b") &&
          nchar(ln) <= 90L && !validate_ce_segment_lgl(ln) &&
          !stringr::str_detect(ln_low, "\\b(?:cost|outcome|qaly|daly|savings)\\b")) {
        cur_int <- get_cleaned_header_chr(ln)
        next
      }

      for (chunk in get_ce_metric_chunks_chr(ln)) {
        r_tb <- make_ce_segment_row_tb(chunk, ln, pid, "Extended", cur_analysis, cur_persp, cur_horiz, cur_int, cur_comp)
        if (!is.null(r_tb)) rows_ls[[length(rows_ls) + 1L]] <- r_tb
      }
    }

    if (length(rows_ls) == 0L) empty_ce_tb else dplyr::bind_rows(rows_ls)
  }

  out_ls <- list()

  if (!is.null(extended_tb) && nrow(extended_tb) > 0L) {
    e_id <- intersect(c("Paper_id", "paper_id"), names(extended_tb))[1L]
    e_tx <- intersect(c("Results", "Result", "Text"), names(extended_tb))[1L]
    if (!is.na(e_id) && !is.na(e_tx)) {
      out_ls[[length(out_ls) + 1L]] <- purrr::map2_dfr(
        as.character(extended_tb[[e_id]]),
        as.character(extended_tb[[e_tx]]),
        get_paper_ce_lines_tb
      )
    }
  }

  if (!is.null(summary_tb) && nrow(summary_tb) > 0L) {
    s_id <- intersect(c("Paper_id", "paper_id"), names(summary_tb))[1L]
    s_tx_cols <- get_summary_ce_result_cols(summary_tb)
    if (!is.na(s_id) && length(s_tx_cols) > 0L) {
      sum_rows_ls <- lapply(seq_len(nrow(summary_tb)), function(i) {
        r <- summary_tb[i, ]
        pid <- as.character(r[[s_id]])
        vals <- stringr::str_squish(as.character(unlist(r[s_tx_cols])))
        vals <- vals[!is.na(vals) & nzchar(vals)]
        if (length(vals) == 0L) return(NULL)
        full_seg <- paste(unique(vals), collapse = " | ")
        p_val <- if ("Perspective" %in% names(r)) get_ontology_perspective_chr(as.character(r$Perspective), ontology_ls) else NA_character_
        h_val <- if ("Time_Horizon" %in% names(r)) get_horizon_chr(as.character(r$Time_Horizon)) else NA_character_
        m_val <- if ("Outcome_Measure" %in% names(r)) get_ontology_outcome_chr(as.character(r$Outcome_Measure), ontology_ls) else NA_character_
        i_col <- intersect(c("Final_Intervention", "Intervention"), names(r))[1L]
        c_col <- intersect(c("Final_Comparator", "Comparator"), names(r))[1L]
        i_val <- if (!is.na(i_col)) as.character(r[[i_col]]) else NA_character_
        c_val <- if (!is.na(c_col)) as.character(r[[c_col]]) else NA_character_

        chunks <- unlist(lapply(get_ce_metric_chunks_chr(full_seg), function(ch) {
          unlist(stringr::str_split(ch, "\\s+(?=\\(\\d+\\)\\s+[A-Za-z])"))
        }))
        dplyr::bind_rows(lapply(chunks, function(ch) {
          make_ce_segment_row_tb(ch, full_seg, pid, "Summary", "Base_Case", p_val, h_val, i_val, c_val, cur_meas = m_val)
        }))
      })
      out_ls[[length(out_ls) + 1L]] <- dplyr::bind_rows(sum_rows_ls)
    }
  }

  if (length(out_ls) == 0L) return(empty_ce_tb)
  dplyr::bind_rows(out_ls)
}

#' Parse a cost-effectiveness probability and WTP threshold from text
#'
#' Extracts the reported probability of cost-effectiveness and its associated
#' willingness-to-pay (WTP) threshold from a free-text result string. Strips
#' parenthetical `CI`, `UI`, and `CrI` clauses before matching so confidence
#' interval labels are never mistaken for cost-effectiveness probabilities, and
#' supports `$`, `A$`, `AU$`, `US$`, `NZ$`, `CA$`, and `AUD` currency prefixes
#' as well as `k`/`K` thousands multipliers.
#'
#' Handles label-first phrasings with WTP either before or after the percentage
#' (for example, `"CE probabilities at $50,000/QALY gained: 96% (1-year)"`,
#' `"CE probabilities: 0% at $64,000..."`, `"probability of being
#' cost-effective at $50,000/QALY: 72%"`) and percentage-first phrasings (for
#' example, `"73% CE at A$50,000 per QALY"` or
#' `"87% cost-effective at $50,000/QALY gained"`).
#'
#' @param text_chr Character scalar containing a single reported
#'   cost-effectiveness result string (for example, `Final_Result_Text`).
#'
#' @return A named list with two numeric scalars:
#'   \describe{
#'     \item{prob}{Probability of cost-effectiveness as a proportion in
#'       `[0, 1]`, or `NA_real_` when missing, unmatched, or outside
#'       `[0, 100]` percent.}
#'     \item{wtp}{Associated WTP threshold as a numeric value (in the source
#'       currency), or `NA_real_` when not reported.}
#'   }
#' @keywords internal
get_ce_probability <- function(text_chr) {
  na_out <- list(prob = NA_real_, wtp = NA_real_)
  if (is.null(text_chr) || length(text_chr) != 1L || is.na(text_chr)) {
    return(na_out)
  }
  txt <- stringr::str_squish(as.character(text_chr))
  if (!nzchar(txt)) {
    return(na_out)
  }

  # Remove parenthetical CI/UI/CrI intervals so "(95% CI ...)" never matches
  # while leaving "(1-year)" / "(3-month)" / "(Dominant ...)" untouched.
  txt_clean <- stringr::str_remove_all(
    txt,
    stringr::regex(
      "\\(\\s*(?:\\d+(?:\\.\\d+)?\\s*%\\s*)?(?:CI|UI|CrI)\\b[^\\)]*\\)",
      ignore_case = TRUE
    )
  )

  parse_wtp_dbl <- function(num_chr, suffix_chr) {
    if (is.na(num_chr) || !nzchar(num_chr)) return(NA_real_)
    val <- suppressWarnings(as.numeric(gsub(",", "", num_chr, fixed = TRUE)))
    if (is.na(val)) return(NA_real_)
    if (!is.na(suffix_chr) && stringr::str_to_lower(suffix_chr) == "k") {
      val <- val * 1000
    }
    val
  }

  to_out <- function(pct_chr, wtp_chr = NA_character_, suffix_chr = NA_character_) {
    val <- suppressWarnings(as.numeric(pct_chr))
    if (is.na(val) || val < 0 || val > 100) return(na_out)
    list(prob = val / 100, wtp = parse_wtp_dbl(wtp_chr, suffix_chr))
  }

  wtp_rx <- "(?:(?:AU?|US|NZ|CA)\\$|AUD\\s*\\$?|\\$)\\s*([\\d,]+(?:\\.\\d+)?)\\s*([kK])?"

  # Captures: (1) pre-colon WTP num, (2) pre-colon sfx, (3) pct, (4) post-pct WTP num, (5) post-pct sfx
  label_tail_rx <- paste0(
    "(?:[^:;\\n]{0,60}?", wtp_rx, ")?",
    "[^:;\\n]{0,40}?(?:[:=]|\\bis\\b)\\s*(\\d+(?:\\.\\d+)?)\\s*%",
    "(?:\\s+(?:at|@|below|under)\\s+(?:a\\s+WTP\\s+of\\s+)?", wtp_rx, ")?"
  )

  from_label_match <- function(m) {
    wtp_num <- if (!is.na(m[1L, 2L])) m[1L, 2L] else m[1L, 5L]
    wtp_sfx <- if (!is.na(m[1L, 2L])) m[1L, 3L] else m[1L, 6L]
    to_out(m[1L, 4L], wtp_num, wtp_sfx)
  }

  # Pattern 1: "CE probabilities at $50,000/QALY gained: 96% (1-year)" (431)
  #            or "CE probabilities: 0% at $64,000 per QALY gained or DALY averted" (436)
  pat_ce_label <- stringr::regex(
    paste0("(?:CE|cost[- ]effectiv(?:e|eness))\\s+probabilit(?:y|ies)", label_tail_rx),
    ignore_case = TRUE
  )
  m <- stringr::str_match(txt_clean, pat_ce_label)
  if (!is.na(m[1L, 1L])) return(from_label_match(m))

  # Pattern 2: "probability of being cost-effective at $50,000/QALY: 72%"
  pat_prob_of <- stringr::regex(
    paste0(
      "probabilit(?:y|ies)\\s+(?:of\\s+(?:being\\s+)?)?",
      "(?:cost[- ]effectiv(?:e|eness)|CE)\\b",
      label_tail_rx
    ),
    ignore_case = TRUE
  )
  m <- stringr::str_match(txt_clean, pat_prob_of)
  if (!is.na(m[1L, 1L])) return(from_label_match(m))

  # Pattern 3: "73% CE at A$50,000 per QALY" (446) / "95% cost-effective at $50,000" (436, 499, 504, 554, 622)
  pat_pct_first <- stringr::regex(
    paste0(
      "(?:^|[\\s,;(])(\\d+(?:\\.\\d+)?)\\s*%",
      "\\s+(?:(?:chance|likelihood|prob(?:ability)?)\\s+(?:of\\s+(?:being\\s+)?)?)?",
      "(?:cost[- ]effectiv(?:e|eness)|CE)\\b",
      "(?:\\s+(?:at|@|below|under)\\s+(?:a\\s+WTP\\s+of\\s+)?", wtp_rx, ")?"
    ),
    ignore_case = TRUE
  )
  m <- stringr::str_match(txt_clean, pat_pct_first)
  if (!is.na(m[1L, 1L])) return(to_out(m[1L, 2L], m[1L, 3L], m[1L, 4L]))

  na_out
}

#' Extract Line-Level Cost-Effectiveness Results With Context From Extended Text
#'
#' Splits extended results text by line, tracks contextual headers (time
#' horizon, perspective, intervention vs. comparator), parses ICER/dominance
#' point values and uncertainty intervals via [get_uncertainty_bounds_from_text()],
#' and numbers slices within `(Paper_id, Ext_Perspective, Ext_Time_Horizon)`.
#'
#' @param extended_tb Data frame or tibble containing study identifiers and free-text
#'   results.
#' @param id_col_chr Name of the study identifier column (default `"paper_id"`).
#' @param results_col_chr Name of the free-text results column (default
#'   `"Results"`).
#'
#' @return Tibble of extracted cost-effectiveness slices with contextual metadata
#'   and sequence indices.
#' @export
get_ce_results_from_extended_tb <- function(
    extended_tb,
    id_col_chr = "paper_id",
    results_col_chr = "Results"
) {
  id_sym  <- rlang::sym(id_col_chr)
  res_sym <- rlang::sym(results_col_chr)

  clean_label_chr <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_character_)
    x_chr %>%
      stringr::str_remove(":\\s*$") %>%
      stringr::str_remove("\\s*\\([^)]*\\)\\s*$") %>%
      stringr::str_squish()
  }

  normalize_comp_key_chr <- function(int_chr, comp_chr) {
    if (is.na(int_chr) || is.na(comp_chr) ||
        stringr::str_squish(int_chr) == "" || stringr::str_squish(comp_chr) == "") {
      return(NA_character_)
    }
    paste(
      stringr::str_squish(stringr::str_to_lower(int_chr)),
      "vs",
      stringr::str_squish(stringr::str_to_lower(comp_chr))
    )
  }

  normalize_horizon_chr <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_character_)
    low_chr <- stringr::str_to_lower(x_chr)

    m_months <- suppressWarnings(
      as.integer(stringr::str_match(low_chr, "\\b(\\d+)\\s*[- ]?months?\\b")[, 2])
    )
    m_years <- suppressWarnings(
      as.integer(stringr::str_match(low_chr, "\\b(\\d+)\\s*[- ]?years?\\b")[, 2])
    )

    dplyr::case_when(
      stringr::str_detect(low_chr, "\\blifetime\\b") ~ "Lifetime",
      !is.na(m_years) ~ paste0(m_years, "-year"),
      !is.na(m_months) & (m_months %% 12L == 0L) ~ paste0(m_months %/% 12L, "-year"),
      !is.na(m_months) ~ paste0(m_months, "-month"),
      TRUE ~ stringr::str_squish(x_chr)
    )
  }

  normalize_perspective_chr <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_character_)
    low_chr <- stringr::str_to_lower(x_chr)

    dplyr::case_when(
      stringr::str_detect(low_chr, "societal") ~ "Societal",
      stringr::str_detect(low_chr, "payer|third[- ]party|government|medicare|nhs") ~ "Payer",
      stringr::str_detect(low_chr, "health\\s*(sector|system|care)|clinical") ~ "Healthcare",
      TRUE ~ stringr::str_squish(x_chr)
    )
  }

  parse_ce_line_values <- function(line_chr) {
    lead_chr <- stringr::str_remove_all(line_chr, "\\([^)]*\\)")
    lead_chr <- stringr::str_remove(
      lead_chr,
      "(?i)\\b(wtp|probability cost-effective|ce plane|efficiency frontier)\\b.*$"
    )
    low_lead_chr <- stringr::str_to_lower(lead_chr)

    if (stringr::str_detect(low_lead_chr, "\\bdominant\\b|cost[- ]saving")) {
      return(list(value = NA_real_, status = "Dominant"))
    }
    if (stringr::str_detect(low_lead_chr, "\\bdominated\\b")) {
      return(list(value = NA_real_, status = "Dominated"))
    }
    if (stringr::str_detect(low_lead_chr, "\\bnon[- ]?inferior(?:ity)?\\b|no\\s+(?:statistically\\s+)?significant\\s+differences?|\\bcost[- ]?neutral\\b|\\bequivalen(?:t|ce)\\b")) {
      return(list(value = NA_real_, status = "Similar"))
    }

    m_mat <- stringr::str_match(
      lead_chr,
      "(?i)(?:icer|cost[- ]effectiveness|ce)(?:\\s*[:=\\-\u2013\u2014]\\s*|\\s+)[^\\d+\\-\u2212]*([+\\-\u2212]?\\s*(?:(?:AU|US|NZ|CA|A)?\\$|\u00a3|\u20ac)?\\s*\\d[\\d,]*(?:\\.\\d+)?\\s*(?:billion|million|b|m|k)?\\b)"
    )
    m_chr <- if (!is.na(m_mat[1L, 2L])) m_mat[1L, 2L] else NA_character_
    if (is.na(m_chr)) {
      m_chr <- stringr::str_extract(
        lead_chr,
        "(?i)[+\\-\u2212]?\\s*(?:(?:AU|US|NZ|CA|A)?\\$|\u00a3|\u20ac)\\s*\\d[\\d,]*(?:\\.\\d+)?\\s*(?:billion|million|b|m|k)?\\b"
      )
    }
    if (is.na(m_chr)) {
      return(list(value = NA_real_, status = "Other"))
    }

    scale_tok <- stringr::str_squish(stringr::str_extract(stringr::str_to_lower(m_chr), "(?:billion|million|b|m|k)\\s*$"))
    mult_dbl <- dplyr::case_when(
      scale_tok %in% c("billion", "b") ~ 1e9,
      scale_tok %in% c("million", "m") ~ 1e6,
      scale_tok == "k"                 ~ 1e3,
      TRUE                             ~ 1
    )

    clean_num_chr <- stringr::str_replace_all(
      m_chr,
      "(?i)[+\\-\u2212]|(?:au|us|nz|ca|a)?\\$|\u00a3|\u20ac|,|\\s|(?:billion|million|b|m|k)\\s*$",
      ""
    )
    val_dbl <- suppressWarnings(as.numeric(clean_num_chr))
    if (is.na(val_dbl)) {
      return(list(value = NA_real_, status = "Other"))
    }

    sign_dbl <- if (stringr::str_detect(m_chr, "^\\s*[\\-\u2212]")) -1 else 1
    list(value = sign_dbl * val_dbl * mult_dbl, status = "Numeric")
  }

  extract_lines_with_context <- function(raw_txt) {
    lines_chr <- stringr::str_squish(unlist(stringr::str_split(raw_txt, "\\r?\\n")))
    lines_chr <- lines_chr[lines_chr != ""]

    cur_horizon_chr <- NA_character_
    cur_perspective_chr <- NA_character_
    cur_int_chr <- NA_character_
    cur_comp_chr <- NA_character_
    rows_ls <- list()

    for (ln in lines_chr) {
      low_ln <- stringr::str_to_lower(ln)

      has_horizon_hdr <- stringr::str_detect(
        low_ln,
        "\\b\\d+\\s*[- ]?(months?|years?)\\b.*\\b(follow[- ]?up|horizon|effect)\\b|^\\d+\\s*[- ]?(months?|years?)\\b|\\blifetime\\b"
      ) && !stringr::str_detect(low_ln, "\\bicer\\b|incremental\\s+(cost|qaly|daly)")

      has_persp_hdr <- stringr::str_detect(
        low_ln,
        "^(health\\s*(sector|system|care)|societal|payer|third[- ]party)\\b.*:?$"
      ) && stringr::str_length(ln) <= 80L

      if (has_horizon_hdr) {
        cur_horizon_chr <- normalize_horizon_chr(ln)
      }
      if (has_persp_hdr) {
        cur_perspective_chr <- normalize_perspective_chr(ln)
      }

      if (stringr::str_detect(low_ln, "\\s+(?:vs\\.?|versus)\\s+")) {
        vs_parts_chr <- stringr::str_split(ln, "(?i)\\s+(?:vs\\.?|versus)\\s+", n = 2L)[[1L]]
        if (length(vs_parts_chr) == 2L) {
          cur_int_chr <- clean_label_chr(vs_parts_chr[1L])
          cur_comp_chr <- clean_label_chr(vs_parts_chr[2L])
        }
      }

      lead_no_paren_chr <- stringr::str_to_lower(stringr::str_remove_all(ln, "\\([^)]*\\)"))
      inline_horizon_chr <- normalize_horizon_chr(
        stringr::str_extract(lead_no_paren_chr, "\\b\\d+\\s*[- ]?(months?|years?)\\b|\\blifetime\\b")
      )
      inline_persp_chr <- normalize_perspective_chr(
        stringr::str_extract(lead_no_paren_chr, "\\b(health\\s*(sector|system|care)|societal|payer)\\b")
      )

      eff_horizon_chr <- dplyr::coalesce(inline_horizon_chr, cur_horizon_chr)
      eff_persp_chr <- dplyr::coalesce(inline_persp_chr, cur_perspective_chr)

      is_non_icer_summary_line <- stringr::str_detect(
        low_ln,
        "^(probability cost-effective|ce plane|wtp)\\b"
      )

      if (!is_non_icer_summary_line && stringr::str_detect(
        low_ln,
        "\\bicer\\b|\\bdominant\\b|\\bdominated\\b|cost[- ]effectiveness|cost[- ]saving"
      )) {
        parsed_ce_ls <- parse_ce_line_values(ln)
        ci_ls <- get_uncertainty_bounds_from_text(ln)

        rows_ls[[length(rows_ls) + 1L]] <- tibble::tibble(
          Ext_Perspective = eff_persp_chr,
          Ext_Time_Horizon = eff_horizon_chr,
          Ext_Intervention = cur_int_chr,
          Ext_Comparator = cur_comp_chr,
          Ext_Comp_Key = normalize_comp_key_chr(cur_int_chr, cur_comp_chr),
          Ext_CE_Value = parsed_ce_ls$value,
          Ext_CE_Status = parsed_ce_ls$status,
          Ext_CI_Lower = ci_ls$CI_Lower,
          Ext_CI_Upper = ci_ls$CI_Upper,
          Ext_CI_Lower_Status = ci_ls$CI_Lower_Status,
          Ext_CI_Upper_Status = ci_ls$CI_Upper_Status,
          Ext_CE_Text = ln
        )
      }
    }

    if (length(rows_ls) == 0L) {
      return(tibble::tibble(
        Ext_Perspective = character(),
        Ext_Time_Horizon = character(),
        Ext_Intervention = character(),
        Ext_Comparator = character(),
        Ext_Comp_Key = character(),
        Ext_CE_Value = numeric(),
        Ext_CE_Status = character(),
        Ext_CI_Lower = numeric(),
        Ext_CI_Upper = numeric(),
        Ext_CI_Lower_Status = character(),
        Ext_CI_Upper_Status = character(),
        Ext_CE_Text = character()
      ))
    }

    dplyr::bind_rows(rows_ls)
  }

  extended_tb %>%
    dplyr::transmute(
      Paper_id = as.character(!!id_sym),
      Raw_Results = as.character(!!res_sym)
    ) %>%
    dplyr::filter(!is.na(.data$Raw_Results) & stringr::str_squish(.data$Raw_Results) != "") %>%
    dplyr::mutate(Parsed_ls = purrr::map(.data$Raw_Results, extract_lines_with_context)) %>%
    dplyr::select(-"Raw_Results") %>%
    tidyr::unnest("Parsed_ls") %>%
    dplyr::group_by(
      .data$Paper_id,
      .persp_key = tidyr::replace_na(.data$Ext_Perspective, "__NA__"),
      .horiz_key = tidyr::replace_na(.data$Ext_Time_Horizon, "__NA__")
    ) %>%
    dplyr::mutate(
      Ext_Slice_Seq_Int = dplyr::row_number(),
      Ext_Slice_N_Int = dplyr::n()
    ) %>%
    dplyr::ungroup() %>%
    dplyr::select(-".persp_key", -".horiz_key")
}

#' Extract a Character Column or Return Typed Missing Values
#'
#' @param df Data frame or tibble.
#' @param col Scalar column name to extract.
#'
#' @return Character vector of column values, or `NA_character_` of length
#'   `nrow(df)` if `col` is absent.
#' @export
get_chr_or_na <- function(df, col) {
  get_vec_typed(df, col, "character")
}

#' Test Whether Confidence Intervals Span Zero
#'
#' @param lower_dbl Numeric vector of lower confidence bounds.
#' @param upper_dbl Numeric vector of upper confidence bounds.
#'
#' @return Logical vector indicating non-missing intervals with opposite signs.
#' @export
get_ci_crosses_zero <- function(lower_dbl, upper_dbl) {
  !is.na(lower_dbl) & !is.na(upper_dbl) &
    ((lower_dbl < 0 & upper_dbl > 0) | (lower_dbl > 0 & upper_dbl < 0))
}

#' Test Whether Confidence Intervals Strictly Exclude Zero
#'
#' @param lower_dbl Numeric vector of lower confidence bounds.
#' @param upper_dbl Numeric vector of upper confidence bounds.
#'
#' @return Logical vector indicating non-missing intervals strictly above or
#'   strictly below zero.
#' @export
get_ci_excludes_zero <- function(lower_dbl, upper_dbl) {
  !is.na(lower_dbl) & !is.na(upper_dbl) &
    ((lower_dbl > 0 & upper_dbl > 0) | (lower_dbl < 0 & upper_dbl < 0))
}

#' Truncate Cost Text Before Trailing Terminator Patterns
#'
#' @param text_chr Scalar cost text string.
#' @param cost_terminator_patterns_chr Character vector of fixed terminator
#'   substrings marking the end of the cost clause.
#'
#' @return Squished scalar character string truncated before the earliest
#'   terminator match.
#' @export
get_clean_cost_text <- function(
    text_chr,
    cost_terminator_patterns_chr
) {
  if (is.na(text_chr)) {
    return(NA_character_)
  }

  cutoff_pos_int <- purrr::map_dbl(
    cost_terminator_patterns_chr,
    function(pattern_chr) {
      loc_int <- stringr::str_locate(
        stringr::str_to_lower(text_chr),
        stringr::fixed(stringr::str_to_lower(pattern_chr))
      )[1]
      if (is.na(loc_int)) Inf else loc_int
    }
  ) %>%
    min()

  if (is.finite(cutoff_pos_int)) {
    text_chr <- substr(text_chr, 1, cutoff_pos_int - 1)
  }

  stringr::str_squish(text_chr)
}

#' Truncate Outcome Text Before Trailing Terminator Patterns
#'
#' @param text_chr Scalar outcome text string.
#' @param outcome_terminator_patterns_chr Character vector of fixed terminator
#'   substrings marking the end of the outcome clause.
#'
#' @return Squished scalar character string with leading colons removed and
#'   truncated before the earliest terminator match.
#' @export
get_clean_outcome_text <- function(
    text_chr,
    outcome_terminator_patterns_chr
) {
  if (is.na(text_chr)) {
    return(NA_character_)
  }

  cutoff_pos_int <- purrr::map_dbl(
    outcome_terminator_patterns_chr,
    function(pattern_chr) {
      loc_int <- stringr::str_locate(
        stringr::str_to_lower(text_chr),
        stringr::fixed(stringr::str_to_lower(pattern_chr))
      )[1]
      if (is.na(loc_int)) Inf else loc_int
    }
  ) %>%
    min()

  if (is.finite(cutoff_pos_int)) {
    text_chr <- substr(text_chr, 1, cutoff_pos_int - 1)
  }

  text_chr %>%
    stringr::str_remove("^\\s*:\\s*") %>%
    stringr::str_squish()
}

#' Clean Trailing Semicolons and Whitespace From Temporal Result Segments
#'
#' @param text_chr Character vector of temporal result segments.
#'
#' @return Character vector with trailing semicolons removed and whitespace
#'   squished, preserving `NA_character_`.
#' @export
get_clean_temporal_segment <- function(text_chr) {
  out_chr <- text_chr %>%
    stringr::str_remove(";\\s*$") %>%
    stringr::str_squish()

  out_chr[is.na(text_chr)] <- NA_character_
  out_chr
}

#' Get a cohort object from the global environment or an RDS lock file
#' @description Looks up a named cohort object in `.GlobalEnv` (returning it if found)
#'   and otherwise falls back to reading `rds_file_1L` from `lock_dir_1L` via [readRDS()].
#' @param obj_name_1L Length-1 character name of the object to look up in `.GlobalEnv`
#'   (e.g., `"aus_rev_allp"` or `"intl_fix3"`).
#' @param rds_file_1L Length-1 character filename (or relative path within `lock_dir_1L`)
#'   of the fallback `.rds` file to read if the object is not found in `.GlobalEnv`.
#' @param lock_dir_1L Optional length-1 character path to the directory containing
#'   `rds_file_1L` (default `NULL`; skipped when `NULL` or `""`).
#' @return The retrieved cohort object from `.GlobalEnv` (or its search path) or from
#'   `file.path(lock_dir_1L, rds_file_1L)`, or `NULL` if neither exists.
#' @export
get_cohort_obj <- function(obj_name_1L, rds_file_1L, lock_dir_1L = NULL) {
  if (exists(obj_name_1L, envir = .GlobalEnv)) {
    return(get(obj_name_1L, envir = .GlobalEnv))
  }
  if (!is.null(lock_dir_1L) && nzchar(lock_dir_1L)) {
    fp <- file.path(lock_dir_1L, rds_file_1L)
    if (file.exists(fp)) return(readRDS(fp))
  }
  NULL
}

#' Extract a Typed Column or Return Typed Missing Defaults
#'
#' @param data_tb Data frame or tibble.
#' @param col_name_1L_chr Scalar column name to extract.
#' @param type_1L_chr Target atomic type (`"character"`, `"numeric"`, or
#'   `"logical"`).
#'
#' @return Typed vector of length `nrow(data_tb)`.
#' @export
get_col_or_na <- function(data_tb, col_name_1L_chr, type_1L_chr = c("character", "numeric", "logical")) {
  type_1L_chr <- match.arg(type_1L_chr)
  get_vec_typed(data_tb, col_name_1L_chr, type_1L_chr)
}

#' Split a Comparison Label Into Intervention and Comparator Components
#'
#' @param comparison_label_chr Scalar comparison string formatted as
#'   `"<intervention> vs <comparator>"`.
#'
#' @return Named list with `Comparison_Intervention_Label` and
#'   `Comparison_Comparator_Label`.
#' @export
get_comparison_components <- function(comparison_label_chr) {
  split_chr <- comparison_label_chr %>%
    stringr::str_split("\\s+vs\\s+", n = 2) %>%
    purrr::pluck(1)

  list(
    Comparison_Intervention_Label = split_chr[1] %||% NA_character_,
    Comparison_Comparator_Label   = split_chr[2] %||% NA_character_
  )
}

#' Extract Lower and Upper Bounds From a Parenthetical 95% CI/UI Clause
#'
#' @param text_chr Scalar result string potentially containing `(95% CI ...)` or
#'   `(95% UI ...)`.
#'
#' @return Named list with scalar character elements `lower` and `upper` (or
#'   `NA_character_` when no valid `"<lower> to <upper>"` interval is found).
#' @export
get_confidence_interval <- function(text_chr) {
  if (is.na(text_chr)) {
    return(list(lower = NA_character_, upper = NA_character_))
  }
  ci_chr <- stringr::str_extract(
    text_chr,
    stringr::regex("\\((95\\s*%?\\s*(CI|UI|CrI).*?)\\)", ignore_case = TRUE)
  )
  if (is.na(ci_chr)) {
    return(list(lower = NA_character_, upper = NA_character_))
  }
  ci_chr <- ci_chr %>%
    stringr::str_remove_all("^\\(|\\)$") %>%
    stringr::str_remove(
      stringr::regex("^95\\s*%?\\s*(CI|UI|CrI)\\s*:?\\s*", ignore_case = TRUE)
    )

  bounds_chr <- stringr::str_split(
    ci_chr, stringr::regex("\\s+to\\s+", ignore_case = TRUE)
  )[[1]]
  if (length(bounds_chr) != 2L) {
    bounds_chr <- stringr::str_split(ci_chr, "\\s*[\u2013\u2014]\\s*")[[1]]
  }
  if (length(bounds_chr) != 2L) {
    bounds_chr <- stringr::str_split(
      ci_chr, "\\s+-\\s+|(?<=\\d)-(?=\\s*[-\\$\u00a3\u20ac\\d])"
    )[[1]]
  }
  if (length(bounds_chr) != 2L) {
    return(list(lower = NA_character_, upper = NA_character_))
  }
  list(
    lower = stringr::str_squish(bounds_chr[1]),
    upper = stringr::str_squish(bounds_chr[2])
  )
}

#' Segment Result Text Into Typed Cost Sub-Blocks
#'
#' Locates cost-type anchor phrases from `cost_type_patterns_ls`, resolves
#' overlapping anchors by longest match, and slices subsequent text up to the
#' next anchor or terminator pattern via [get_clean_cost_text()].
#'
#' @param text_chr Scalar result text string.
#' @param cost_terminator_patterns_chr Character vector of terminator strings.
#' @param cost_type_patterns_ls Named list mapping cost types to pattern vectors.
#' @param keep_unmatched_rows_lgl Logical scalar; if `TRUE`, returns the full
#'   squished text under `Cost_Type = NA_character_` when no anchor matches.
#'
#' @return Tibble with columns `Cost_Type` and `Cost_Text`.
#' @export
get_cost_blocks <- function(
    text_chr,
    cost_terminator_patterns_chr,
    cost_type_patterns_ls,
    keep_unmatched_rows_lgl = TRUE
) {
  if (is.na(text_chr)) {
    return(tibble::tibble(Cost_Type = NA_character_, Cost_Text = NA_character_))
  }

  cost_type_patterns_ls <- update_to_normalized_list(cost_type_patterns_ls)

  matches_tb <- purrr::imap_dfr(
    cost_type_patterns_ls,
    function(patterns_chr, cost_type_chr) {
      purrr::map_dfr(
        patterns_chr,
        function(pattern_chr) {
          locs_mtx <- stringr::str_locate_all(
            string  = stringr::str_to_lower(text_chr),
            pattern = stringr::fixed(stringr::str_to_lower(pattern_chr))
          )[[1]]

          if (nrow(locs_mtx) == 0) {
            return(tibble::tibble())
          }

          tibble::tibble(
            Cost_Type   = cost_type_chr,
            pattern_chr = pattern_chr,
            start_int   = locs_mtx[, 1],
            end_int     = locs_mtx[, 2]
          )
        }
      )
    }
  )

  if (nrow(matches_tb) == 0) {
    if (keep_unmatched_rows_lgl) {
      return(tibble::tibble(Cost_Type = NA_character_, Cost_Text = stringr::str_squish(text_chr)))
    }
    return(tibble::tibble())
  }

  matches_tb <- matches_tb %>%
    dplyr::mutate(match_width = .data$end_int - .data$start_int) %>%
    dplyr::group_by(.data$start_int) %>%
    dplyr::slice_max(.data$match_width, n = 1, with_ties = FALSE) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(.data$start_int)

  out_ls <- vector("list", nrow(matches_tb))

  for (i in seq_len(nrow(matches_tb))) {
    start_pos <- matches_tb$end_int[i] + 1
    end_pos <- if (i < nrow(matches_tb)) {
      matches_tb$start_int[i + 1] - 1
    } else {
      nchar(text_chr)
    }

    out_ls[[i]] <- tibble::tibble(
      Cost_Type = matches_tb$Cost_Type[i],
      Cost_Text = get_clean_cost_text(
        substr(text_chr, start_pos, end_pos),
        cost_terminator_patterns_chr = cost_terminator_patterns_chr
      )
    )
  }

  dplyr::bind_rows(out_ls)
}

#' Parse Scaled Point Estimate, Sign, and Confidence Bounds From Cost Text
#'
#' @param cost_text_chr Scalar cost description string.
#' @param cost_direction_patterns_ls Named list of regex patterns used by
#'   [get_cost_direction()] to infer sign direction (`"Negative"` or
#'   `"Positive"`).
#' @param scale_multipliers_dbl Named numeric vector mapping scale names to
#'   multipliers.
#'
#' @return One-row tibble with columns `Cost_Status`, `Cost_Value`,
#'   `Cost_Scale`, `Cost_CI_Lower`, and `Cost_CI_Upper`.
#' @export
get_cost_details <- function(
    cost_text_chr,
    cost_direction_patterns_ls,
    scale_multipliers_dbl
) {
  parsed_ls <- get_numeric_result(cost_text_chr)
  ci_ls     <- get_confidence_interval(cost_text_chr)
  ci_low_ls <- get_numeric_result(ci_ls$lower)
  ci_hi_ls  <- get_numeric_result(ci_ls$upper)

  val_dbl <- make_scaled_numeric_values(
    values_dbl = parsed_ls$value,
    scales_chr = parsed_ls$scale,
    scale_multipliers_dbl = scale_multipliers_dbl
  )

  cost_dir_chr <- get_cost_direction(
    cost_text_chr = cost_text_chr,
    cost_direction_patterns_ls = cost_direction_patterns_ls
  )

  val_signed_dbl <- dplyr::case_when(
    cost_dir_chr == "Negative" ~ -abs(val_dbl),
    cost_dir_chr == "Positive" ~  abs(val_dbl),
    TRUE ~ val_dbl
  )

  tibble::tibble(
    Cost_Status   = parsed_ls$status,
    Cost_Value    = val_signed_dbl,
    Cost_Scale    = parsed_ls$scale,
    Cost_CI_Lower = make_scaled_numeric_values(ci_low_ls$value, ci_low_ls$scale, scale_multipliers_dbl),
    Cost_CI_Upper = make_scaled_numeric_values(ci_hi_ls$value,  ci_hi_ls$scale,  scale_multipliers_dbl)
  )
}

#' Infer Cost Sign Direction From Textual Cues
#'
#' @param cost_text_chr Scalar cost string.
#' @param cost_direction_patterns_ls Named list mapping direction labels to
#'   vectors of regex patterns.
#'
#' @return Matched direction label, or `"Explicit_Sign"` when no directional
#'   phrase is detected.
#' @export
get_cost_direction <- function(
    cost_text_chr,
    cost_direction_patterns_ls
) {
  if (is.na(cost_text_chr)) {
    return("Explicit_Sign")
  }

  text_lower_chr <- stringr::str_to_lower(cost_text_chr)

  for (direction_chr in names(cost_direction_patterns_ls)) {
    pattern_chr <- paste(cost_direction_patterns_ls[[direction_chr]], collapse = "|")
    if (stringr::str_detect(text_lower_chr, pattern_chr)) {
      return(direction_chr)
    }
  }

  "Explicit_Sign"
}

#' Extract Incremental Cost and Incremental Outcome Estimates From Extended Text
#'
#' Parses free-text extended study results (`extended_tb`) to extract standalone
#' incremental cost and incremental outcome point estimates and uncertainty
#' bounds (excluding ICER/INMB/ROI ratios) along with analysis type,
#' perspective, time horizon, and comparison arms.
#'
#' @param extended_tb Data frame or tibble containing `Paper_id` (or `paper_id`)
#'   and free-text `Results` (or `Result`/`Text`).
#' @param ontology_ls Health-economic extraction ontology list returned by
#'   [make_he_extraction_ontology_ls()].
#'
#' @return Tibble of extracted incremental cost and outcome rows.
#' @export
get_cost_outcome_results_from_extended_tb <- function(
    extended_tb,
    ontology_ls = make_he_extraction_ontology_ls()
) {
  empty_ext_tb <- tibble::tibble(
    Paper_id = character(),
    Metric_Type = character(),
    Cost_Subtype = character(),
    CE_Subtype = character(),
    Ext_Analysis_Type = character(),
    Ext_Perspective = character(),
    Ext_Time_Horizon = character(),
    Ext_Intervention = character(),
    Ext_Comparator = character(),
    Ext_Outcome_Measure = character(),
    Ext_Point_Estimate = numeric(),
    Ext_CI_Lower = numeric(),
    Ext_CI_Upper = numeric(),
    Ext_CI_Lower_Status = character(),
    Ext_CI_Upper_Status = character(),
    Ext_Metric_Text = character()
  )

  if (is.null(extended_tb) || nrow(extended_tb) == 0L) return(empty_ext_tb)

  id_col  <- intersect(c("Paper_id", "paper_id"), names(extended_tb))[1L]
  txt_col <- intersect(c("Results", "Result", "Text"), names(extended_tb))[1L]
  if (is.na(id_col) || is.na(txt_col)) return(empty_ext_tb)

  mult_map <- ontology_ls$scale_multipliers
  if (is.null(mult_map)) {
    mult_map <- c(
      billion = 1e9, bn = 1e9, b = 1e9,
      million = 1e6, mn = 1e6, m = 1e6,
      thousand = 1e3, k = 1e3
    )
  }
  curr_pat  <- dplyr::coalesce(ontology_ls$currency_re_chr, "(?i)(?:AUD\\$|A\\$|AU\\$|US\\$|NZ\\$|CA\\$|S\\$|HK\\$|AUD|USD|GBP|EUR|CAD|NZD|\\$|\u00a3|\u20ac|\u00a5)")
  scale_pat <- dplyr::coalesce(ontology_ls$scale_names_re_chr, "(?i)\\b(?:K10|PHQ[- ]?9|GAD[- ]?7|EQ[- ]?5D(?:[- ]?[35]L)?|SF[- ]?(?:6D|12|36)|GHQ[- ]?12)\\b")
  neg_pat   <- dplyr::coalesce(ontology_ls$cost_negation_re_chr, "(?i)\\b(?:cost\\s+savings?|net\\s+savings?|cost\\s+reduction|lower|less|cheaper)\\b")
  hc_pat    <- dplyr::coalesce(ontology_ls$headers_ls$hc_util_re_chr, "health\\s*care\\s*utili[sz]ation|healthcare\\s*utili[sz]ation|utili[sz]ation")

  get_cleaned_header_chr <- function(x) {
    x %>%
      stringr::str_remove("^[-*\u2022\\d.)\\s]+") %>%
      stringr::str_remove(":\\s*$") %>%
      stringr::str_squish()
  }

  get_horizon_chr <- function(x) {
    if (is.na(x) || !nzchar(x)) return(NA_character_)
    m <- stringr::str_match(
      x,
      "(?i)\\b(\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?|lifetime|life[-\\s]?time)\\b"
    )
    if (is.na(m[1L, 2L])) return(NA_character_)
    h <- stringr::str_squish(stringr::str_to_lower(m[1L, 2L]))
    h <- stringr::str_replace(h, "\\s+", "-")
    h <- stringr::str_replace(h, "(?:years|yrs|yr)$", "year")
    h <- stringr::str_replace(h, "(?:months|mos|mo)$", "month")
    h <- stringr::str_replace(h, "(?:weeks|wks|wk)$", "week")
    dplyr::case_when(
      h == "12-month" ~ "1-year",
      h == "24-month" ~ "2-year",
      h == "36-month" ~ "3-year",
      h == "60-month" ~ "5-year",
      TRUE ~ h
    )
  }

  get_scaled_number_dbl <- function(tok, fallback_mult = 1) {
    if (is.na(tok) || !nzchar(stringr::str_squish(tok))) return(NA_real_)
    s <- stringr::str_squish(tok)
    s <- stringr::str_replace_all(s, "[\u2212\u2013\u2014]", "-")
    s <- stringr::str_remove_all(s, scale_pat)
    s <- stringr::str_remove_all(s, "(?i)\\b\\d+(?:\\.\\d+)?\\s*%\\s*(?:CI|UI|CrI)?\\b")
    s <- stringr::str_remove_all(s, "(?i)\\b\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?\\b")

    pat <- paste0(
      "(?i)([+-])?\\s*(?:", curr_pat, ")?\\s*([+-])?\\s*",
      "(\\d{1,3}(?:,\\d{3})+|\\d+)(?:\\.(\\d+))?",
      "(?:\\s*(billion|bn|million|mn|thousand)\\b|([kmb])\\b)?"
    )
    m <- stringr::str_match(s, pat)
    if (is.na(m[1L, 4L])) return(NA_real_)

    sgn <- if (identical(m[1L, 2L], "-") || identical(m[1L, 3L], "-")) -1 else 1
    int_part <- stringr::str_remove_all(m[1L, 4L], ",")
    dec_part <- if (!is.na(m[1L, 5L]) && nzchar(m[1L, 5L])) paste0(".", m[1L, 5L]) else ""
    base_val <- suppressWarnings(as.numeric(paste0(int_part, dec_part)))
    if (is.na(base_val)) return(NA_real_)

    mult_tok <- stringr::str_to_lower(dplyr::coalesce(m[1L, 6L], m[1L, 7L], ""))
    mult <- if (nzchar(mult_tok) && mult_tok %in% names(mult_map)) {
      unname(mult_map[[mult_tok]])
    } else {
      fallback_mult
    }
    sgn * base_val * mult
  }

  get_trailing_mult_dbl <- function(tok) {
    if (is.na(tok) || !nzchar(tok)) return(1)
    m <- stringr::str_match(
      tok,
      "(?i)\\d+(?:\\.\\d+)?(?:\\s*(billion|bn|million|mn|thousand)\\b|([kmb])\\b)"
    )
    mt <- stringr::str_to_lower(dplyr::coalesce(m[1L, 2L], m[1L, 3L], ""))
    if (nzchar(mt) && mt %in% names(mult_map)) unname(mult_map[[mt]]) else 1
  }

  get_interval_bounds_ls <- function(txt, is_savings = FALSE, pt_val = NA_real_, pt_mult = 1) {
    empty_ci <- list(lo = NA_real_, hi = NA_real_, lo_st = NA_character_, hi_st = NA_character_)

    parens <- stringr::str_extract_all(txt, "\\([^()]+\\)")[[1L]]
    cand_inners <- stringr::str_remove_all(parens, "^\\(|\\)$")
    cand_inners <- cand_inners[stringr::str_detect(
      cand_inners,
      "(?i)\\b(?:CI|UI|CrI)\\b|\\d.*(?:\\bto\\b|\\band\\b|;|[\u2013\u2014-]).*\\d"
    )]

    ci_inner <- if (length(cand_inners) > 0L) {
      cand_inners[1L]
    } else {
      m2 <- stringr::str_match(txt, "(?i)(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]+(.+)$")
      m2[1L, 2L]
    }
    if (is.na(ci_inner)) return(empty_ci)

    ci_inner <- stringr::str_remove(ci_inner, "(?i)^(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]*")
    ci_inner <- stringr::str_squish(ci_inner)

    parts <- unlist(stringr::str_split(ci_inner, "(?i)\\s+(?:to|and)\\s+|\\s*;\\s*"))
    if (length(parts) != 2L) {
      parts <- unlist(stringr::str_split(
        ci_inner,
        "(?<=\\d|[kKmMbBnN])\\s*[\u2013\u2014-]\\s*(?=[+-]?(?:\\d|[A-Za-z$\u00a3\u20ac\u00a5]))"
      ))
    }
    if (length(parts) != 2L) return(empty_ci)

    lo_mult <- get_trailing_mult_dbl(parts[1L])
    hi_mult <- get_trailing_mult_dbl(parts[2L])
    v1 <- get_scaled_number_dbl(parts[1L], fallback_mult = hi_mult)
    v2 <- get_scaled_number_dbl(parts[2L], fallback_mult = 1)
    if (is.na(v1) || is.na(v2)) return(empty_ci)

    if (is_savings && v1 > 0 && v2 > 0) {
      v1 <- -v1
      v2 <- -v2
    }

    if (lo_mult == 1 && hi_mult == 1 && pt_mult > 1 && !is.na(pt_val)) {
      raw_lo <- min(v1, v2)
      raw_hi <- max(v1, v2)
      scl_lo <- min(v1 * pt_mult, v2 * pt_mult)
      scl_hi <- max(v1 * pt_mult, v2 * pt_mult)
      pt_outside_raw <- pt_val < (raw_lo - 1e-6) || pt_val > (raw_hi + 1e-6)
      pt_inside_scl  <- pt_val >= (scl_lo - 1e-6) && pt_val <= (scl_hi + 1e-6)
      if (pt_outside_raw && pt_inside_scl) {
        v1 <- v1 * pt_mult
        v2 <- v2 * pt_mult
      }
    }

    list(
      lo = min(v1, v2),
      hi = max(v1, v2),
      lo_st = "Numeric",
      hi_st = "Numeric"
    )
  }

  get_metric_type_chr <- function(seg, is_inline_arm_seg = FALSE) {
    sl <- stringr::str_to_lower(seg)

    is_excluded <- stringr::str_detect(
      sl,
      "\\b(?:icer|icur|inmb|nmb|inhb|nhb|roi|bcr|ratio\\s+of|odds\\s+ratio|hazard\\s+ratio|risk\\s+ratio)\\b|incremental\\s+cost[-\\s]effectiveness|incremental\\s+cost[-\\s]utility|net\\s+(?:monetary|health)\\s+benefit|return\\s+on\\s+investment|benefit[-\\s]cost\\s+ratio|\\bcost\\s*(?:/|per)\\s*(?:qaly|daly|lyg|life[-\\s]?year|case|responder|remission|avoided|averted)|/\\s*(?:qaly|daly|lyg)"
    )
    if (is_excluded) return(NA_character_)

    is_out <- !is.na(get_ontology_outcome_chr(seg, ontology_ls)) ||
      stringr::str_detect(sl, "\\b(?:outcomes?|effects?|effectiveness|cases?\\s+averted|deaths?\\s+averted)\\b")
    if (is_out) return("Incremental_Outcome")

    is_cost <- stringr::str_detect(sl, "\\bcosts?\\b|\\bsavings?\\b|\\bexpenditure\\b") ||
      (is_inline_arm_seg && stringr::str_detect(seg, curr_pat))
    if (is_cost) return("Incremental_Cost")

    NA_character_
  }

  make_single_metric_row_tb <- function(
    seg, raw_line, pid, cur_analysis, cur_persp, cur_horiz, cur_int, cur_comp, is_inline_arm_seg = FALSE
  ) {
    m_type <- get_metric_type_chr(seg, is_inline_arm_seg = is_inline_arm_seg)
    if (is.na(m_type)) return(NULL)

    seg_persp <- dplyr::coalesce(get_ontology_perspective_chr(seg, ontology_ls), cur_persp)
    seg_horiz <- dplyr::coalesce(get_horizon_chr(seg), cur_horiz)
    seg_meas  <- get_ontology_outcome_chr(seg, ontology_ls)

    pre_ci <- stringr::str_remove(
      seg,
      "\\((?:[^()]*?(?:CI|UI|CrI)|[^()]*?\\d\\s*(?:to|\\band\\b|;|[\u2013\u2014-])\\s*\\d)[^()]*\\).*$"
    )
    pre_ci <- stringr::str_remove(pre_ci, "(?i)\\b(?:95%\\s*)?(?:CI|UI|CrI)[:\\s]+.*$")
    pre_ci <- stringr::str_remove_all(pre_ci, "\\([^()]*\\)")
    pre_low <- stringr::str_to_lower(pre_ci)

    is_savings <- (m_type == "Incremental_Cost") &&
      stringr::str_detect(pre_low, neg_pat) &&
      !stringr::str_detect(pre_low, "\\b(?:lower\\s+bound|less\\s+than)\\b")

    pt_mult <- get_trailing_mult_dbl(pre_ci)
    pt_val  <- get_scaled_number_dbl(pre_ci)
    if (!is.na(pt_val) && is_savings) pt_val <- -pt_val

    ci_ls <- get_interval_bounds_ls(
      txt        = seg,
      is_savings = is_savings,
      pt_val     = pt_val,
      pt_mult    = pt_mult
    )
    if (is.na(pt_val) && is.na(ci_ls$lo_st) && is.na(ci_ls$hi_st)) return(NULL)

    cost_sub <- if (m_type == "Incremental_Cost") {
      sl <- stringr::str_to_lower(seg)
      if (stringr::str_detect(sl, hc_pat) ||
          stringr::str_detect(sl, "health[-\\s]?care|health\\s+sector|medical|hospital")) {
        "healthcare_utilisation"
      } else if (stringr::str_detect(sl, "\\btotal\\b")) {
        "total"
      } else {
        "unspecified"
      }
    } else {
      NA_character_
    }

    tibble::tibble(
      Paper_id = pid,
      Metric_Type = m_type,
      Cost_Subtype = cost_sub,
      CE_Subtype = NA_character_,
      Ext_Analysis_Type = cur_analysis,
      Ext_Perspective = seg_persp,
      Ext_Time_Horizon = seg_horiz,
      Ext_Intervention = cur_int,
      Ext_Comparator = cur_comp,
      Ext_Outcome_Measure = if (m_type == "Incremental_Outcome") seg_meas else NA_character_,
      Ext_Point_Estimate = pt_val,
      Ext_CI_Lower = ci_ls$lo,
      Ext_CI_Upper = ci_ls$hi,
      Ext_CI_Lower_Status = ci_ls$lo_st,
      Ext_CI_Upper_Status = ci_ls$hi_st,
      Ext_Metric_Text = raw_line
    )
  }

  get_paper_lines_tb <- function(pid, raw_txt) {
    if (is.na(raw_txt) || !nzchar(stringr::str_squish(raw_txt))) return(empty_ext_tb)

    lines_chr <- stringr::str_squish(unlist(stringr::str_split(raw_txt, "\\r?\\n")))
    lines_chr <- lines_chr[nzchar(lines_chr)]

    cur_analysis <- "Base_Case"
    cur_persp    <- NA_character_
    cur_horiz    <- NA_character_
    cur_int      <- NA_character_
    cur_comp     <- NA_character_
    rows_ls      <- list()

    for (ln in lines_chr) {
      ln_low <- stringr::str_to_lower(ln)

      if (stringr::str_detect(ln_low, "\\bsensitivity\\s+analys|\\bscenario\\s+analys|\\bsubgroup\\s+analys|\\bthreshold\\s+analys|\\bdsa\\b|\\bpsa\\b")) {
        cur_analysis <- "Sensitivity"
      } else if (stringr::str_detect(ln_low, "\\bbase[-\\s]?case\\b|\\bprimary\\s+analys")) {
        cur_analysis <- "Base_Case"
      }

      has_num <- stringr::str_detect(ln, "\\d")

      if (!has_num && !is.na(get_ontology_perspective_chr(ln, ontology_ls)) &&
          stringr::str_detect(ln_low, "^(?:(?:mental\\s+)?health[-\\s]?care(?:\\s+sector|\\s+system|\\s+payer|\\s+provider)?|health\\s+sector|societal|payer|third[-\\s]?party|government|public\\s+sector)(?:\\s+perspective)?(?:\\s*\\([^()]*\\))?[:\\s]*$")) {
        cur_persp <- get_ontology_perspective_chr(ln, ontology_ls)
        next
      }

      if (!stringr::str_detect(ln_low, "\\b(?:cost|outcome|qaly|daly|lyg|icer|savings|ratio)\\b") &&
          !stringr::str_detect(ln, curr_pat) &&
          stringr::str_detect(ln_low, "^(?:(?:time\\s+horizon|follow[-\\s]?up)[:\\s]+)?(?:\\d+(?:\\.\\d+)?[-\\s]?(?:year|yr|month|mo|week|wk|day)s?|lifetime|life[-\\s]?time)(?:\\s+(?:time\\s+horizon|horizon|follow[-\\s]?up))?(?:\\s*\\([^()]*\\))?[:\\s]*$")) {
        h_det <- get_horizon_chr(ln)
        if (!is.na(h_det)) cur_horiz <- h_det
        next
      }

      if (!stringr::str_detect(ln_low, "^(?:incremental|cost|outcome|icer|icur|inmb|nmb|roi|bcr)\\b") &&
          stringr::str_detect(ln, "(?i)\\b(?:vs\\.?|versus|compared\\s+to)\\b") &&
          !stringr::str_detect(ln, "(?i)\\b95%\\s*(?:CI|UI)\\b")) {
        vs_parts <- stringr::str_split(ln, "(?i)\\s+(?:vs\\.?|versus|compared\\s+to)\\s+", n = 2L)[[1L]]
        cur_int  <- get_cleaned_header_chr(vs_parts[1L])
        cur_comp <- get_cleaned_header_chr(vs_parts[2L])
        next
      }

      if (!has_num && !stringr::str_detect(ln_low, "\\b(?:dominant|dominated|nr|not\\s+reported|n/a|ns)\\b") &&
          nchar(ln) <= 90L && is.na(get_metric_type_chr(ln))) {
        p_det <- get_ontology_perspective_chr(ln, ontology_ls)
        if (!is.na(p_det)) {
          cur_persp <- p_det
        } else {
          cur_int <- get_cleaned_header_chr(ln)
        }
        next
      }

      if (stringr::str_detect(ln, "^[^:]{2,70}:\\s*") &&
          !stringr::str_detect(
            ln_low,
            "^(?:incremental|cost|outcome|net|return|benefit|icer|icur|inmb|nmb|inhb|nhb|roi|bcr|base[-\\s]?case|sensitivity|perspective|time\\s+horizon|health\\s+sector|health[-\\s]?care|societal|payer)\\b"
          ) &&
          stringr::str_detect(ln, ",\\s+")) {
        parts <- stringr::str_split(ln, ":\\s*", n = 2L)[[1L]]
        inline_int <- get_cleaned_header_chr(parts[1L])
        comma_segs <- stringr::str_squish(unlist(stringr::str_split(parts[2L], ",\\s+")))
        seg_types  <- vapply(comma_segs, get_metric_type_chr, character(1L), is_inline_arm_seg = TRUE)
        if (dplyr::n_distinct(seg_types[!is.na(seg_types)]) >= 2L) {
          for (cseg in comma_segs) {
            r_tb <- make_single_metric_row_tb(
              seg = cseg, raw_line = ln, pid = pid,
              cur_analysis = cur_analysis, cur_persp = cur_persp, cur_horiz = cur_horiz,
              cur_int = inline_int, cur_comp = cur_comp, is_inline_arm_seg = TRUE
            )
            if (!is.null(r_tb)) rows_ls[[length(rows_ls) + 1L]] <- r_tb
          }
          next
        }
      }

      semi_segs <- stringr::str_squish(unlist(stringr::str_split(ln, ";\\s+")))
      if (length(semi_segs) > 1L && sum(!is.na(vapply(semi_segs, get_metric_type_chr, character(1L)))) > 1L) {
        for (sseg in semi_segs) {
          r_tb <- make_single_metric_row_tb(
            seg = sseg, raw_line = ln, pid = pid,
            cur_analysis = cur_analysis, cur_persp = cur_persp, cur_horiz = cur_horiz,
            cur_int = cur_int, cur_comp = cur_comp
          )
          if (!is.null(r_tb)) rows_ls[[length(rows_ls) + 1L]] <- r_tb
        }
        next
      }

      and_segs <- stringr::str_squish(unlist(stringr::str_split(
        ln,
        "(?<=\\))\\s+and\\s+(?=[+\u2212\u2013-]?\\s*\\d)"
      )))
      if (length(and_segs) > 1L &&
          sum(!is.na(vapply(and_segs, get_metric_type_chr, character(1L)))) > 1L) {
        for (aseg in and_segs) {
          r_tb <- make_single_metric_row_tb(
            seg = aseg, raw_line = ln, pid = pid,
            cur_analysis = cur_analysis, cur_persp = cur_persp, cur_horiz = cur_horiz,
            cur_int = cur_int, cur_comp = cur_comp
          )
          if (!is.null(r_tb)) rows_ls[[length(rows_ls) + 1L]] <- r_tb
        }
        next
      }

      r_tb <- make_single_metric_row_tb(
        seg = ln, raw_line = ln, pid = pid,
        cur_analysis = cur_analysis, cur_persp = cur_persp, cur_horiz = cur_horiz,
        cur_int = cur_int, cur_comp = cur_comp
      )
      if (!is.null(r_tb)) rows_ls[[length(rows_ls) + 1L]] <- r_tb
    }

    if (length(rows_ls) == 0L) return(empty_ext_tb)
    dplyr::bind_rows(rows_ls)
  }

  purrr::map2_dfr(
    as.character(extended_tb[[id_col]]),
    as.character(extended_tb[[txt_col]]),
    get_paper_lines_tb
  )
}

#' Detect Currency Codes From Economic Text and Study Country
#'
#' Identifies explicit currency symbols/ISO codes and disambiguates bare `$`
#' and `kr` tokens using `country_chr` or `default_dollar_chr`.
#'
#' @param x_chr Character vector of text strings containing monetary amounts.
#' @param country_chr Optional character vector of study country names.
#' @param default_dollar_chr Fallback currency code when `$` appears without a
#'   country prefix or country context (default `"AUD_BARE_DOLLAR"`).
#'
#' @return Character vector of detected currency codes (or `NA_character_`).
#' @export
get_currency_code <- function(
    x_chr,
    country_chr = NULL,
    default_dollar_chr = "AUD_BARE_DOLLAR"
) {
  x_str <- dplyr::coalesce(as.character(x_chr), "")
  n     <- length(x_str)

  ctry_low <- if (is.null(country_chr)) {
    rep("", n)
  } else {
    stringr::str_squish(stringr::str_to_lower(dplyr::coalesce(rep_len(as.character(country_chr), n), "")))
  }

  has_intl   <- stringr::str_detect(x_str, "(?i)(?:\\b(?:int|intl|ppp)\\$|\\bI\\$|international\\s+dollars?)")
  has_aud    <- stringr::str_detect(x_str, "(?i)(?:AU?D\\$|A\\$|AU\\$|\\bAUD\\b)")
  has_usd    <- stringr::str_detect(x_str, "(?i)(?:USD\\$|US\\$|\\bUSD\\b)")
  has_gbp    <- stringr::str_detect(x_str, "(?i)(?:\u00a3|\\bGBP\\b)")
  has_eur    <- stringr::str_detect(x_str, "(?i)(?:\u20ac|\\bEUR\\b)")
  has_nzd    <- stringr::str_detect(x_str, "(?i)(?:NZD\\$|NZ\\$|\\bNZD\\b)")
  has_cad    <- stringr::str_detect(x_str, "(?i)(?:CAD\\$|CA\\$|C\\$|\\bCAD\\b)")
  has_sgd    <- stringr::str_detect(x_str, "(?i)(?:SGD\\$|S\\$|\\bSGD\\b)")
  has_hkd    <- stringr::str_detect(x_str, "(?i)(?:HKD\\$|HK\\$|\\bHKD\\b)")
  has_jpy    <- stringr::str_detect(x_str, "(?i)(?:\u00a5|\\bJPY\\b)")
  has_cny    <- stringr::str_detect(x_str, "(?i)(?:\\bCNY\\b|\\bRMB\\b)")
  has_chf    <- stringr::str_detect(x_str, "(?i)\\bCHF\\b")
  has_sek    <- stringr::str_detect(x_str, "(?i)\\bSEK\\b")
  has_nok    <- stringr::str_detect(x_str, "(?i)\\bNOK\\b")
  has_dkk    <- stringr::str_detect(x_str, "(?i)\\bDKK\\b")
  has_kr_amb <- stringr::str_detect(x_str, "(?i)(?<=\\d|\\s)kr\\b")
  has_inr    <- stringr::str_detect(x_str, "(?i)(?:\u20b9|\\bINR\\b)")
  has_krw    <- stringr::str_detect(x_str, "(?i)(?:\u20a9|\\bKRW\\b)")
  has_other  <- stringr::str_detect(x_str, "(?i)(?:\\bZAR\\b|\\bBRL\\b|R\\$|\\bMXN\\b|\\bPLN\\b|z\u0142|\\bTWD\\b|NT\\$|\\bTHB\\b|\u0e3f|\\bMYR\\b)")
  has_bare_d <- stringr::str_detect(x_str, "(?i)(?<![A-Z])\\$")

  bare_dollar_code <- dplyr::case_when(
    !nzchar(ctry_low)                                                      ~ default_dollar_chr,
    stringr::str_detect(ctry_low, "\\baustralia\\b|\\bau\\b")              ~ "AUD_BARE_DOLLAR",
    stringr::str_detect(ctry_low, "\\busa\\b|\\bu\\.s\\.|united\\s+states") ~ "USD_BARE_DOLLAR",
    stringr::str_detect(ctry_low, "\\bcanada\\b")                          ~ "CAD_BARE_DOLLAR",
    stringr::str_detect(ctry_low, "new\\s+zealand|\\bnz\\b")               ~ "NZD_BARE_DOLLAR",
    stringr::str_detect(ctry_low, "\\bsingapore\\b")                       ~ "SGD_BARE_DOLLAR",
    stringr::str_detect(ctry_low, "hong\\s+kong")                          ~ "HKD_BARE_DOLLAR",
    TRUE                                                                   ~ "AMBIGUOUS_DOLLAR"
  )

  bare_kr_code <- dplyr::case_when(
    stringr::str_detect(ctry_low, "\\bsweden\\b")  ~ "SEK",
    stringr::str_detect(ctry_low, "\\bnorway\\b")  ~ "NOK",
    stringr::str_detect(ctry_low, "\\bdenmark\\b") ~ "DKK",
    TRUE                                           ~ "AMBIGUOUS_KRONA"
  )

  dplyr::case_when(
    has_intl   ~ "INTL_DOLLAR",
    has_usd    ~ "USD",
    has_gbp    ~ "GBP",
    has_eur    ~ "EUR",
    has_nzd    ~ "NZD",
    has_cad    ~ "CAD",
    has_sgd    ~ "SGD",
    has_hkd    ~ "HKD",
    has_jpy    ~ "JPY",
    has_cny    ~ "CNY",
    has_chf    ~ "CHF",
    has_sek    ~ "SEK",
    has_nok    ~ "NOK",
    has_dkk    ~ "DKK",
    has_inr    ~ "INR",
    has_krw    ~ "KRW",
    has_other  ~ "OTHER_FX",
    has_aud    ~ "AUD",
    has_kr_amb ~ bare_kr_code,
    has_bare_d ~ bare_dollar_code,
    TRUE       ~ NA_character_
  )
}

#' Detect Result Dimensions Present in a Text String
#'
#' @param text_chr Scalar result string.
#' @param result_dimension_patterns_ls Named list mapping dimension names to
#'   fixed substring patterns.
#'
#' @return Semicolon-separated scalar string of detected dimensions, or
#'   `NA_character_` if none match.
#' @export
get_detected_dimensions <- function(
    text_chr,
    result_dimension_patterns_ls
) {
  if (is.na(text_chr) || text_chr == "") {
    return(NA_character_)
  }

  text_chr <- stringr::str_to_lower(text_chr)
  detected_chr <- character()

  for (dimension_chr in names(result_dimension_patterns_ls)) {
    matched_lgl <- purrr::some(
      result_dimension_patterns_ls[[dimension_chr]],
      function(pattern_chr) {
        stringr::str_detect(
          text_chr,
          stringr::fixed(stringr::str_to_lower(pattern_chr))
        )
      }
    )

    if (matched_lgl) {
      detected_chr <- c(detected_chr, dimension_chr)
    }
  }

  detected_chr <- unique(detected_chr)
  if (length(detected_chr) == 0) {
    return(NA_character_)
  }

  paste(detected_chr, collapse = "; ")
}

#' Extract Clause Text for a Specific Dimension From Multi-Dimension Results
#'
#' @param statistic_text_chr Scalar statistic text string.
#' @param dimension_chr Scalar dimension name to isolate.
#' @param detected_dimensions_chr Semicolon-separated string of detected
#'   dimensions.
#' @param dimension_separator_patterns_chr Character vector of clause-splitting
#'   regex patterns.
#' @param result_dimension_patterns_ls Named list of dimension patterns.
#' @param result_status_patterns_ls Optional named list of qualitative status
#'   regex patterns appended when shared across clauses.
#'
#' @return Scalar character string containing the isolated dimension clause with
#'   any leading colon prefix preserved via [add_prefix_text()].
#' @export
get_dimension_text <- function(
    statistic_text_chr,
    dimension_chr,
    detected_dimensions_chr,
    dimension_separator_patterns_chr = c(
      "\\s+and\\s+",
      "\\s*&\\s*",
      "\\s*;\\s*"
    ),
    result_dimension_patterns_ls,
    result_status_patterns_ls = NULL
) {
  if (is.na(statistic_text_chr) || is.na(dimension_chr)) {
    return(statistic_text_chr)
  }

  text_chr <- stringr::str_squish(statistic_text_chr)
  prefix_chr <- get_prefix_text(text_chr)
  is_multidimension_lgl <- FALSE

  if (!is.na(detected_dimensions_chr)) {
    detected_dimensions_vec <- stringr::str_split(detected_dimensions_chr, "\\s*;\\s*")[[1]]
    is_multidimension_lgl <- length(detected_dimensions_vec) > 1
  }

  if (!is_multidimension_lgl) {
    return(add_prefix_text(extracted_chr = text_chr, prefix_chr = prefix_chr))
  }

  separator_regex_chr <- paste(dimension_separator_patterns_chr, collapse = "|")
  clauses_chr <- stringr::str_split(text_chr, separator_regex_chr)[[1]]

  matching_clauses_chr <- clauses_chr[
    stringr::str_detect(
      stringr::str_to_lower(clauses_chr),
      stringr::fixed(stringr::str_to_lower(dimension_chr))
    )
  ]

  if (length(matching_clauses_chr) == 0) {
    return(text_chr)
  }

  hit_chr <- stringr::str_squish(matching_clauses_chr[[1]])

  if (!is.null(result_status_patterns_ls)) {
    status_patterns_chr <- unique(unlist(result_status_patterns_ls, use.names = FALSE))
    status_regex_chr <- paste(status_patterns_chr, collapse = "|")

    text_contains_status_lgl <- stringr::str_detect(
      text_chr,
      stringr::regex(status_regex_chr, ignore_case = TRUE)
    )
    hit_contains_status_lgl <- stringr::str_detect(
      hit_chr,
      stringr::regex(status_regex_chr, ignore_case = TRUE)
    )

    if (text_contains_status_lgl && !hit_contains_status_lgl) {
      status_text_chr <- stringr::str_extract(
        text_chr,
        stringr::regex(paste0("(", status_regex_chr, ").*$"), ignore_case = TRUE)
      )
      if (!is.na(status_text_chr)) {
        hit_chr <- stringr::str_squish(paste(hit_chr, status_text_chr))
      }
    }
  }

  add_prefix_text(extracted_chr = hit_chr, prefix_chr = prefix_chr)
}

#' Return the First Matching Column Name Present in a Table
#'
#' @param tb Data frame or tibble.
#' @param candidates_chr Character vector of candidate column names in priority
#'   order.
#' @param default_1L Scalar fallback returned if no candidate exists (default
#'   `NA_character_`).
#'
#' @return Scalar character string naming the first matching column or
#'   `default_1L`.
#' @export
get_first_col_chr <- function(tb, candidates_chr, default_1L = NA_character_) {
  hits <- intersect(candidates_chr, names(tb))
  if (length(hits) > 0L) hits[1L] else default_1L
}

#' Get first non-missing, non-blank element of a character vector
#' @param x Character vector.
#' @param fallback_1L_chr Scalar returned if no valid element exists.
#' @return Scalar character.
#' @export
get_first_nonblank_chr <- function(x, fallback_1L_chr = NA_character_) {
  vals <- as.character(x)
  vals <- vals[!is.na(vals) & nzchar(trimws(vals)) & vals != "—"]
  if (length(vals) > 0L) vals[1L] else fallback_1L_chr
}

#' Identify High-Quality Study Ratings
#'
#' @param quality_vec Vector coercible to character containing study quality
#'   ratings.
#'
#' @return Logical vector (`TRUE` for `"h"`, `"high"`, or `"high quality"`,
#'   case-insensitive).
#' @export
get_high_quality_lgl <- function(quality_vec) {
  q_low <- stringr::str_to_lower(stringr::str_squish(as.character(quality_vec)))
  !is.na(q_low) & q_low %in% c("h", "high", "high quality")
}

#' Extract an Integer Column or Return Typed Missing Values
#'
#' @param df Data frame or tibble.
#' @param col Scalar column name to extract.
#'
#' @return Integer vector of column values, or `NA_integer_` of length
#'   `nrow(df)` if `col` is absent.
#' @export
get_int_or_na <- function(df, col) {
  get_vec_typed(df, col, "integer")
}

#' Tokenize Normalized Intervention Text Into Informative Word Sets
#'
#' @param txt_chr Character vector of normalized lower-case intervention strings.
#'
#' @return List of character vectors containing unique alphanumeric tokens of
#'   length `>= 2` with common intervention stopwords removed.
#' @export
get_inter_tokens <- function(txt_chr) {
  stop_vec <- c(
    "the", "and", "for", "with", "plus", "to", "of", "in", "on", "a", "an",
    "or", "by", "at", "from", "up", "over", "after", "care", "therapy",
    "intervention", "program", "programme", "sessions", "session", "weekly",
    "individual", "group", "online", "face", "based", "guided", "led"
  )
  words_ls <- stringr::str_extract_all(txt_chr, "[a-z0-9]+")
  lapply(words_ls, function(w_vec) {
    unique(w_vec[nchar(w_vec) >= 2L & !(w_vec %in% stop_vec)])
  })
}

#' Split an Intervention Category Label Into Category and Parenthetical Subcategory
#'
#' @param intervention_category_chr Scalar intervention category string (e.g.,
#'   `"Psychotherapy (CBT)"`).
#'
#' @return Named list with `Intervention_Category` and
#'   `Intervention_Subcategory`.
#' @export
get_intervention_category_components <- function(intervention_category_chr) {
  if (is.na(intervention_category_chr)) {
    return(list(
      Intervention_Category    = NA_character_,
      Intervention_Subcategory = NA_character_
    ))
  }

  category_chr <- intervention_category_chr %>%
    stringr::str_extract("^[^(]+") %>%
    stringr::str_squish()

  subcategory_chr <- intervention_category_chr %>%
    stringr::str_extract("(?<=\\().*(?=\\))") %>%
    stringr::str_squish()

  list(
    Intervention_Category    = dplyr::na_if(category_chr, ""),
    Intervention_Subcategory = dplyr::na_if(subcategory_chr, "")
  )
}

#' Get formatted subsection heading for an Intervention Type code
#'
#' @param itype_1L Scalar Intervention Type code.
#' @param cb_tb Optional active codebook tibble with `Domain`, `Code`, and `Label`.
#' @param include_code_1L_lgl Logical; if `FALSE` (default), return only long
#'   descriptions (falling back to the cleaned code when unmapped).
#' @param plus_suffix_1L_chr Label appended when a trailing `+` code falls back
#'   to its base codebook entry. Set to `""` to leave `+` codes literal.
#' @param heading_overrides_chr Optional named character vector mapping raw
#'   codes to preferred heading text.
#' @param prefix_map_chr Optional named character vector mapping leading prefix
#'   tokens for space-separated codes.
#' @param literal_plus_codes_chr Character vector of codes whose trailing `+`
#'   is part of the name itself and must not be stripped automatically.
#' @return Scalar character subsection heading.
#' @export
get_intv_type_heading_chr <- function(
    itype_1L,
    cb_tb                  = NULL,
    include_code_1L_lgl    = FALSE,
    plus_suffix_1L_chr     = " (plus additional components)",
    heading_overrides_chr  = c(
      "AEBT"        = "Acceptance-enhanced behaviour therapy",
      "MIXED"       = "Mixed delivery modes",
      "NS"          = "Unspecified psychological therapy",
      "PM+"         = "Problem management plus",
      "TFP"         = "Transference-focused psychotherapy",
      "Mindfulness" = "Mindfulness"
    ),
    prefix_map_chr         = c(
      "Brief" = "Brief",
      "ST"    = "Short-term"
    ),
    literal_plus_codes_chr = c("PM+")
) {
  code_raw_1L <- stringr::str_squish(dplyr::coalesce(as.character(itype_1L), "Unspecified"))
  if (!nzchar(code_raw_1L)) code_raw_1L <- "Unspecified"

  # Strip internal QA tag such as "(not in Code sheet)"
  code_1L <- stringr::str_squish(
    gsub("\\s*\\(not in Code sheet\\)\\s*$", "", code_raw_1L, ignore.case = TRUE)
  )
  if (!nzchar(code_1L)) code_1L <- code_raw_1L

  transform_code_key_chr <- function(x) {
    stringr::str_to_upper(
      stringr::str_replace_all(stringr::str_squish(as.character(x)), "[-_]+", " ")
    )
  }

  format_heading_text_chr <- function(x) {
    stringr::str_squish(sub("\\.+$", "", as.character(x)))
  }

  format_after_prefix_chr <- function(x) {
    if (grepl("^[A-Z][a-z]+(?:\\s+[a-z\\-]+)*$", x)) {
      paste0(tolower(substr(x, 1L, 1L)), substring(x, 2L))
    } else {
      x
    }
  }

  # Prepare codebook index
  cb_keys_chr <- character(0L)
  cb_lbls_chr <- character(0L)
  if (!is.null(cb_tb) && is.data.frame(cb_tb) && nrow(cb_tb) > 0L) {
    it_cb <- cb_tb[cb_tb[["Domain"]] == "Intervention Type", , drop = FALSE]
    if (nrow(it_cb) == 0L) it_cb <- cb_tb
    cb_lbls_all <- stringr::str_squish(as.character(it_cb[["Label"]]))
    ok_lbl_lgl  <- !is.na(cb_lbls_all) &
      nzchar(cb_lbls_all) &
      !grepl("^(\u2014|-|Definition not found)", cb_lbls_all, ignore.case = TRUE)
    cb_keys_chr <- transform_code_key_chr(it_cb[["Code"]][ok_lbl_lgl])
    cb_lbls_chr <- format_heading_text_chr(cb_lbls_all[ok_lbl_lgl])
  }

  # Prepare override & prefix indices
  ovr_keys_chr <- character(0L)
  ovr_lbls_chr <- character(0L)
  if (!is.null(heading_overrides_chr) && length(heading_overrides_chr) > 0L &&
      !is.null(names(heading_overrides_chr))) {
    ovr_keys_chr <- transform_code_key_chr(names(heading_overrides_chr))
    ovr_lbls_chr <- format_heading_text_chr(unname(heading_overrides_chr))
  }

  pfx_keys_chr <- character(0L)
  pfx_lbls_chr <- character(0L)
  if (!is.null(prefix_map_chr) && length(prefix_map_chr) > 0L &&
      !is.null(names(prefix_map_chr))) {
    pfx_keys_chr <- transform_code_key_chr(names(prefix_map_chr))
    pfx_lbls_chr <- format_heading_text_chr(unname(prefix_map_chr))
  }

  lit_plus_keys_chr <- transform_code_key_chr(literal_plus_codes_chr)

  get_token_label_chr <- function(tok_1L, allow_plus_lgl = TRUE, allow_space_lgl = TRUE) {
    tk_1L <- stringr::str_squish(gsub("\\s*\\(not in Code sheet\\)\\s*$", "", tok_1L, ignore.case = TRUE))
    if (!nzchar(tk_1L)) return(NA_character_)
    key_1L <- transform_code_key_chr(tk_1L)

    # 1. Explicit override (highest priority)
    h_ovr <- which(ovr_keys_chr == key_1L)
    if (length(h_ovr) > 0L) return(ovr_lbls_chr[h_ovr[1L]])

    # 2. Exact codebook lookup
    h_cb <- which(cb_keys_chr == key_1L)
    if (length(h_cb) > 0L) return(cb_lbls_chr[h_cb[1L]])

    # 3. Trailing "+" suffix (unless protected as a literal name like PM+)
    if (isTRUE(allow_plus_lgl) &&
        nzchar(plus_suffix_1L_chr) &&
        grepl("\\+$", tk_1L) &&
        !(key_1L %in% lit_plus_keys_chr)) {
      base_1L <- stringr::str_squish(sub("\\+$", "", tk_1L))
      if (nzchar(base_1L)) {
        base_lbl_1L <- get_token_label_chr(base_1L, allow_plus_lgl = FALSE, allow_space_lgl = TRUE)
        if (!is.na(base_lbl_1L)) return(paste0(base_lbl_1L, plus_suffix_1L_chr))
      }
    }

    # 4. Space-separated prefix or multi-token code (e.g., "Brief BA", "ST PDT", "CBT ET")
    if (isTRUE(allow_space_lgl) && grepl("\\s+", tk_1L)) {
      parts_chr <- strsplit(tk_1L, "\\s+")[[1L]]
      parts_chr <- parts_chr[nzchar(parts_chr)]
      if (length(parts_chr) >= 2L) {
        p1_key <- transform_code_key_chr(parts_chr[1L])
        h_pfx  <- which(pfx_keys_chr == p1_key)
        if (length(h_pfx) > 0L) {
          rest_1L  <- paste(parts_chr[-1L], collapse = " ")
          rest_lbl <- get_token_label_chr(rest_1L, allow_plus_lgl = allow_plus_lgl, allow_space_lgl = FALSE)
          if (!is.na(rest_lbl)) {
            return(paste(pfx_lbls_chr[h_pfx[1L]], format_after_prefix_chr(rest_lbl)))
          }
        }
        tok_lbls_chr <- vapply(
          parts_chr,
          get_token_label_chr,
          character(1L),
          allow_plus_lgl  = allow_plus_lgl,
          allow_space_lgl = FALSE
        )
        if (!any(is.na(tok_lbls_chr))) return(paste(tok_lbls_chr, collapse = " + "))
      }
    }

    NA_character_
  }

  # Pipe-delimited combination
  if (grepl("\\|", code_1L)) {
    toks_chr <- stringr::str_squish(unlist(strsplit(code_1L, "\\|")))
    toks_chr <- toks_chr[nzchar(toks_chr)]
    if (length(toks_chr) > 1L) {
      mapped_chr <- vapply(toks_chr, function(tk_1L) {
        lbl_1L <- get_token_label_chr(tk_1L)
        if (!is.na(lbl_1L)) {
          if (isTRUE(include_code_1L_lgl)) sprintf("%s (%s)", tk_1L, lbl_1L) else lbl_1L
        } else {
          tk_1L
        }
      }, character(1L))
      return(paste(mapped_chr, collapse = " + "))
    }
  }

  lbl_1L <- get_token_label_chr(code_1L)
  if (!is.na(lbl_1L)) {
    return(if (isTRUE(include_code_1L_lgl)) sprintf("%s \u2014 %s", code_1L, lbl_1L) else lbl_1L)
  }
  code_1L
}

#' Extract Sorted Unique Menu Tokens With Mixed Prefixes Stripped
#'
#' @param vec Vector coercible to character containing delimited menu tokens.
#'
#' @return Sorted character vector of unique non-placeholder tokens.
#' @export
get_menu_tokens_chr <- function(vec) {
  toks <- unlist(stringr::str_split(as.character(vec), "\\s*[|,]\\s*"))
  toks <- stringr::str_remove(toks, stringr::regex("^\\s*(mixed|miced):\\s*", ignore_case = TRUE))
  toks <- stringr::str_squish(toks)
  sort(unique(toks[!is.na(toks) & nzchar(toks) & !toks %in% c("Unspecified", "General / Unspecified", "General / None", "NA")]))
}

#' Extract Cost or Outcome Uncertainty Bounds From Multi-Clause Result Text
#'
#' Splits `text_chr` into clauses, excludes ICER/cost-effectiveness ratio
#' clauses so CE dominance intervals do not bleed into cost or outcome bounds,
#' matches `metric_pattern_chr`, and parses bounds via
#' [get_uncertainty_bounds_from_text()] and
#' [transform_to_normalize_metric_boundary()].
#'
#' @param text_chr Scalar result string.
#' @param metric_pattern_chr Regex pattern identifying target cost or outcome
#'   clauses.
#' @param metric_role_chr Role of the metric (`"cost"` or `"outcome"`).
#' @param require_metric_match_lgl Logical scalar; if `TRUE`, returns missing
#'   bounds when no non-CE clause matches `metric_pattern_chr`.
#'
#' @return One-row tibble with columns `CI_Lower`, `CI_Upper`,
#'   `CI_Lower_Status`, and `CI_Upper_Status`.
#' @export
get_metric_uncertainty_bounds <- function(
    text_chr,
    metric_pattern_chr,
    metric_role_chr = c("cost", "outcome"),
    require_metric_match_lgl = TRUE
) {
  metric_role_chr <- match.arg(metric_role_chr)

  empty_tb <- tibble::tibble(
    CI_Lower = NA_real_,
    CI_Upper = NA_real_,
    CI_Lower_Status = NA_character_,
    CI_Upper_Status = NA_character_
  )

  if (is.null(text_chr) || length(text_chr) == 0L || is.na(text_chr[1L])) {
    return(empty_tb)
  }

  txt_1 <- stringr::str_squish(as.character(text_chr[1L]))
  if (txt_1 == "") {
    return(empty_tb)
  }

  clauses_chr <- unlist(stringr::str_split(txt_1, "\\s*[;\\r\\n]+\\s*|(?<=[.!?])\\s+"))
  clauses_chr <- stringr::str_squish(clauses_chr[stringr::str_squish(clauses_chr) != ""])

  is_ce_clause_lgl <- stringr::str_detect(
    stringr::str_to_lower(clauses_chr),
    "\\b(icer|cost[- ]effectiveness)\\b|(?:per|/)\\s*(qalys?|dalys?|points?|cases?|relapses?|remissions?|life[- ]?years?)\\b"
  )
  non_ce_clauses_chr <- clauses_chr[!is_ce_clause_lgl]

  matched_clauses_chr <- non_ce_clauses_chr[
    stringr::str_detect(stringr::str_to_lower(non_ce_clauses_chr), metric_pattern_chr)
  ]

  if (length(matched_clauses_chr) == 0L) {
    if (require_metric_match_lgl) {
      return(empty_tb)
    }
    matched_clauses_chr <- non_ce_clauses_chr
  }

  if (length(matched_clauses_chr) == 0L) {
    return(empty_tb)
  }

  has_interval_lgl <- stringr::str_detect(
    stringr::str_to_lower(matched_clauses_chr),
    "\\([^)]*\\)|\\b(90%|95%|99%)?\\s*(cr?i|ui|uncertainty interval|confidence interval)\\b"
  )

  target_txt_chr <- if (any(has_interval_lgl)) {
    matched_clauses_chr[has_interval_lgl][1L]
  } else {
    matched_clauses_chr[1L]
  }

  bounds_tb <- get_uncertainty_bounds_from_text(target_txt_chr)

  bounds_tb %>%
    dplyr::mutate(
      CI_Lower_Status = transform_to_normalize_metric_boundary(.data$CI_Lower_Status, metric_role_chr),
      CI_Upper_Status = transform_to_normalize_metric_boundary(.data$CI_Upper_Status, metric_role_chr)
    )
}

#' Isolate One Outcome Dimension Segment From Multi-Dimension Outcome Text
#'
#' @param outcome_text_chr Scalar outcome text containing one or more outcome
#'   dimensions.
#' @param outcome_dimension_chr Scalar target outcome dimension key.
#' @param multidimension_outcome_patterns_ls Named list mapping outcome
#'   dimensions to anchor regex patterns.
#'
#' @return Scalar character string spanning the requested outcome dimension.
#' @export
get_multidimension_outcome_text <- function(
    outcome_text_chr,
    outcome_dimension_chr,
    multidimension_outcome_patterns_ls
) {
  if (is.na(outcome_dimension_chr)) {
    return(outcome_text_chr)
  }

  target_anchor_chr <- multidimension_outcome_patterns_ls[[outcome_dimension_chr]]
  if (is.null(target_anchor_chr)) {
    return(outcome_text_chr)
  }

  text_lower_chr <- stringr::str_to_lower(outcome_text_chr)

  anchor_tb <- purrr::imap_dfr(
    multidimension_outcome_patterns_ls,
    function(pattern_chr, dimension_chr) {
      loc_int <- stringr::str_locate(text_lower_chr, pattern_chr)[1]
      if (is.na(loc_int)) {
        return(NULL)
      }
      tibble::tibble(Dimension = dimension_chr, Anchor_Start = loc_int)
    }
  )

  if (nrow(anchor_tb) == 0 || !"Anchor_Start" %in% names(anchor_tb)) {
    return(outcome_text_chr)
  }

  anchor_tb <- anchor_tb %>%
    dplyr::arrange(.data$Anchor_Start)

  target_row_int <- which(anchor_tb$Dimension == outcome_dimension_chr)
  if (length(target_row_int) == 0) {
    return(outcome_text_chr)
  }

  target_anchor_start_int <- anchor_tb$Anchor_Start[target_row_int]
  next_anchor_start_int <- if (target_row_int < nrow(anchor_tb)) {
    anchor_tb$Anchor_Start[target_row_int + 1] - 1
  } else {
    nchar(outcome_text_chr)
  }

  anchor_prefix_chr <- substr(
    outcome_text_chr,
    max(1, target_anchor_start_int - 40),
    target_anchor_start_int
  )

  starts_new_clause_lgl <- stringr::str_detect(anchor_prefix_chr, ";\\s*[A-Za-z ]*$")

  if (starts_new_clause_lgl) {
    start_int <- target_anchor_start_int
  } else {
    prefix_chr <- substr(outcome_text_chr, 1, target_anchor_start_int)
    number_locs_tb <- stringr::str_locate_all(prefix_chr, "[-\u2212+]?[0-9,.]+")[[1]]
    start_int <- if (nrow(number_locs_tb) > 0) {
      number_locs_tb[nrow(number_locs_tb), "start"]
    } else {
      target_anchor_start_int
    }
  }

  extracted_chr <- substr(outcome_text_chr, start_int, next_anchor_start_int)
  stringr::str_squish(extracted_chr)
}

#' Map a Raw Time Horizon Label to Its Canonical Form
#'
#' @param value_chr Scalar raw time horizon label.
#' @param horizon_patterns_ls Named list mapping canonical horizon labels to
#'   character vectors of variant spellings.
#'
#' @return Canonical horizon label if matched, otherwise `value_chr`.
#' @export
get_normalized_horizon <- function(
    value_chr,
    horizon_patterns_ls
) {
  if (is.na(value_chr)) {
    return(NA_character_)
  }

  value_std_chr <- stringr::str_to_lower(stringr::str_squish(value_chr))

  for (canonical_chr in names(horizon_patterns_ls)) {
    variants_chr <- stringr::str_to_lower(stringr::str_squish(horizon_patterns_ls[[canonical_chr]]))
    if (value_std_chr %in% variants_chr) {
      return(canonical_chr)
    }
  }

  value_chr
}

#' Get numbered entries parsed from a summary-sheet cell
#' @description Splits strings formatted like `"(1) Telehealth\n(2) Online"` into a
#'   named character vector keyed by the entry index. Returns `character(0)` for blank
#'   inputs, unnumbered text, or range notation such as `"(1)-(4)"`.
#' @param x Length-1 character value (or vector coerced to character) containing
#'   numbered entries.
#' @return Named character vector mapping entry index strings (e.g., `"1"`, `"2"`) to
#'   trimmed entry labels, or `character(0)` when no standalone numbered entries are parsed.
#' @export
get_numbered_entries_chr <- function(x) {
  txt <- gsub("\r\n|\r", "\n", dplyr::coalesce(as.character(x), ""))
  txt <- trimws(txt)
  if (!nzchar(txt)) return(character(0L))

  pos <- gregexpr("\\(\\s*[0-9]+\\s*\\)", txt)[[1L]]
  if (length(pos) == 1L && pos[1L] == -1L) return(character(0L))

  lens <- attr(pos, "match.length")
  # Bail out cleanly if syntax contains ranges like "(1)-(4)" or "(1)-(2)"
  if (grepl("\\)\\s*[-\u2013]\\s*\\(", txt)) return(character(0L))

  vals <- character(length(pos))
  keys <- character(length(pos))
  for (i in seq_along(pos)) {
    k_raw   <- substr(txt, pos[i], pos[i] + lens[i] - 1L)
    keys[i] <- gsub("[^0-9]", "", k_raw)
    start_j <- pos[i] + lens[i]
    end_j   <- if (i < length(pos)) pos[i + 1L] - 1L else nchar(txt)
    vals[i] <- trimws(substr(txt, start_j, end_j))
  }
  keep <- nzchar(vals)
  stats::setNames(vals[keep], keys[keep])
}

#' Parse Status, Unscaled Numeric Value, and Scale Unit From Result Text
#'
#' @param text_chr Scalar result string.
#'
#' @return Named list with elements `status` (`"Dominant"`, `"Dominated"`,
#'   `"Numeric"`, `"Unknown"`, or `NA_character_`), `value` (numeric), and
#'   `scale` (`"billion"`, `"million"`, or `NA_character_`).
#' @export
get_numeric_result <- function(text_chr) {
  if (is.na(text_chr)) {
    return(list(status = NA_character_, value = NA_real_, scale = NA_character_))
  }
  text_chr <- text_chr %>%
    stringr::str_replace_all(stringr::fixed("\u2212"), "-") %>%
    stringr::str_replace_all(stringr::fixed("\u2013"), "-") %>%
    stringr::str_replace_all(stringr::fixed("\u2014"), "-") %>%
    stringr::str_squish()
  text_lower_chr <- stringr::str_to_lower(text_chr)

  if (stringr::str_detect(text_lower_chr, "^[:;\\s-]*(?:nr|not\\s+reported|n\\.?/?a\\.?|unknown)(?![a-z])") ||
      grepl(":\\s*cost[- ]?saving\\s*\\z", text_lower_chr, perl = TRUE)) {
    return(list(status = "Unknown", value = NA_real_, scale = NA_character_))
  }

  status_scan_chr <- transform_dom_status_scan_chr(text_lower_chr)

  dom_pos  <- stringr::str_locate(status_scan_chr, "\\bdominant\\b")[1L, 1L]
  domd_pos <- stringr::str_locate(status_scan_chr, "\\bdominated\\b")[1L, 1L]
  if (!is.na(dom_pos) || !is.na(domd_pos)) {
    is_domd <- !is.na(domd_pos) && (is.na(dom_pos) || domd_pos < dom_pos)
    return(list(
      status = if (is_domd) "Dominated" else "Dominant",
      value  = NA_real_,
      scale  = NA_character_
    ))
  }

  to_scale <- function(unit_1L) {
    if (is.na(unit_1L) || !nzchar(unit_1L)) return(NA_character_)
    u <- tolower(unit_1L)
    if (u %in% c("billion", "b")) "billion" else if (u %in% c("million", "m")) "million" else NA_character_
  }

  curr_m <- stringr::str_match(
    text_chr,
    "(?i)([+-]?(?:AUD\\$|A\\$|USD\\$|\\$)\\s*[0-9,]+(?:\\.[0-9]+)?)(?:\\s*(billion|million|b|m)(?![a-z]))?"
  )
  if (!is.na(curr_m[1L, 1L])) {
    value_chr <- curr_m[1L, 2L] %>%
      stringr::str_remove_all("(?i)AUD\\$|A\\$|USD\\$|\\$") %>%
      stringr::str_remove_all("[,\\s]+")
    return(list(
      status = "Numeric",
      value  = suppressWarnings(as.numeric(value_chr)),
      scale  = to_scale(curr_m[1L, 3L])
    ))
  }

  num_m <- stringr::str_match(
    text_chr,
    "(?i)([+-]?[0-9,]+(?:\\.[0-9]+)?)(?:\\s*(billion|million|b|m)(?![a-z]))?"
  )
  if (!is.na(num_m[1L, 1L])) {
    value_chr <- stringr::str_remove_all(num_m[1L, 2L], "[,\\s]+")
    return(list(
      status = "Numeric",
      value  = suppressWarnings(as.numeric(value_chr)),
      scale  = to_scale(num_m[1L, 3L])
    ))
  }

  list(status = "Unknown", value = NA_real_, scale = NA_character_)
}

#' Detect Canonical Outcome Measure Label Using Extraction Ontology
#'
#' @param x Scalar text string to match against `ontology_ls$outcome_measures_tb`.
#' @param ontology_ls Health-economic extraction ontology list returned by
#'   [make_he_extraction_ontology_ls()].
#'
#' @return Canonical outcome measure label, or `NA_character_` if unmatched.
#' @export
get_ontology_outcome_chr <- function(x, ontology_ls = make_he_extraction_ontology_ls()) {
  if (is.na(x) || !nzchar(stringr::str_squish(x))) return(NA_character_)
  xl <- stringr::str_to_lower(x)
  o_tb <- ontology_ls$outcome_measures_tb
  for (i in seq_len(nrow(o_tb))) {
    if (stringr::str_detect(xl, o_tb$pattern[i])) return(o_tb$label[i])
  }
  NA_character_
}

#' Detect Canonical Study Perspective Label Using Extraction Ontology
#'
#' @param x Scalar text string to match against `ontology_ls$perspectives_tb`.
#' @param ontology_ls Health-economic extraction ontology list returned by
#'   [make_he_extraction_ontology_ls()].
#'
#' @return Canonical study perspective label, or `NA_character_` if unmatched.
#' @export
get_ontology_perspective_chr <- function(x, ontology_ls = make_he_extraction_ontology_ls()) {
  if (is.na(x) || !nzchar(stringr::str_squish(x))) return(NA_character_)
  xl <- stringr::str_to_lower(x)
  p_tb <- ontology_ls$perspectives_tb
  for (i in seq_len(nrow(p_tb))) {
    if (stringr::str_detect(xl, p_tb$pattern[i])) return(p_tb$label[i])
  }
  NA_character_
}

#' Extract the First Matching Candidate Column With Typed Missing Fallback
#'
#' @param data_tb Data frame or tibble.
#' @param candidate_nms_chr Character vector of candidate column names in
#'   priority order.
#' @param type_1L_chr Target atomic type (`"character"`, `"numeric"`, or
#'   `"logical"`).
#'
#' @return Typed vector of length `nrow(data_tb)`.
#' @export
get_optional_vec <- function(data_tb, candidate_nms_chr, type_1L_chr = c("character", "numeric", "logical")) {
  type_1L_chr <- match.arg(type_1L_chr)
  matched_nm_1L_chr <- intersect(candidate_nms_chr, names(data_tb))[1]
  if (!is.na(matched_nm_1L_chr)) {
    return(get_vec_typed(data_tb, matched_nm_1L_chr, type_1L_chr))
  }
  switch(
    type_1L_chr,
    character = rep(NA_character_, nrow(data_tb)),
    numeric   = rep(NA_real_, nrow(data_tb)),
    logical   = rep(FALSE, nrow(data_tb))
  )
}

#' Extract Primary Outcome Type and Cleaned Outcome Text Block
#'
#' @param text_chr Scalar result string.
#' @param outcome_patterns_ls Named list mapping outcome types to fixed
#'   substring patterns.
#' @param outcome_terminator_patterns_chr Character vector of terminator
#'   substrings passed to [get_clean_outcome_text()].
#' @param keep_unmatched_rows_lgl Logical scalar; if `TRUE`, returns the full
#'   squished text under `Outcome_Type = NA_character_` when no anchor matches.
#'
#' @return Tibble with columns `Outcome_Type` and `Outcome_Text`.
#' @export
get_outcome_blocks <- function(
    text_chr,
    outcome_patterns_ls,
    outcome_terminator_patterns_chr,
    keep_unmatched_rows_lgl = TRUE
) {
  if (is.na(text_chr)) {
    return(tibble::tibble(Outcome_Type = NA_character_, Outcome_Text = NA_character_))
  }

  matches_tb <- purrr::imap_dfr(
    outcome_patterns_ls,
    function(patterns_chr, outcome_type_chr) {
      purrr::map_dfr(
        patterns_chr,
        function(pattern_chr) {
          locs_mtx <- stringr::str_locate_all(
            stringr::str_to_lower(text_chr),
            stringr::fixed(stringr::str_to_lower(pattern_chr))
          )[[1]]

          if (nrow(locs_mtx) == 0) {
            return(tibble::tibble())
          }

          tibble::tibble(
            Outcome_Type = outcome_type_chr,
            start_int    = locs_mtx[, 1],
            end_int      = locs_mtx[, 2]
          )
        }
      )
    }
  )

  if (nrow(matches_tb) == 0) {
    if (keep_unmatched_rows_lgl) {
      return(tibble::tibble(Outcome_Type = NA_character_, Outcome_Text = stringr::str_squish(text_chr)))
    }
    return(tibble::tibble())
  }

  matches_tb <- matches_tb %>%
    dplyr::mutate(match_width = .data$end_int - .data$start_int) %>%
    dplyr::group_by(.data$start_int) %>%
    dplyr::slice_max(.data$match_width, n = 1, with_ties = FALSE) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(.data$start_int)

  matched_label_chr <- substr(
    text_chr,
    matches_tb$start_int[1],
    matches_tb$end_int[1]
  )

  outcome_text_chr <- paste(
    matched_label_chr,
    substr(text_chr, matches_tb$end_int[1] + 1, nchar(text_chr))
  )

  tibble::tibble(
    Outcome_Type = matches_tb$Outcome_Type[1],
    Outcome_Text = get_clean_outcome_text(
      outcome_text_chr,
      outcome_terminator_patterns_chr = outcome_terminator_patterns_chr
    )
  )
}

#' Extract Parsed Outcome Value Tibble for a Specific Outcome Dimension
#'
#' @param outcome_text_chr Scalar outcome text string.
#' @param outcome_dimension_chr Scalar outcome dimension key.
#' @param outcome_value_patterns_ls Named list of dimension-specific value
#'   extraction regexes passed to [get_outcome_value()].
#'
#' @return One-row tibble with numeric column `Outcome_Value`.
#' @export
get_outcome_details <- function(
    outcome_text_chr,
    outcome_dimension_chr,
    outcome_value_patterns_ls
) {
  tibble::tibble(
    Outcome_Value = get_outcome_value(
      outcome_text_chr,
      outcome_dimension_chr,
      outcome_value_patterns_ls = outcome_value_patterns_ls
    )
  )
}

#' Extract Numeric Outcome Value for a Given Outcome Dimension
#'
#' @param outcome_text_chr Scalar outcome text string.
#' @param outcome_dimension_chr Scalar outcome dimension key.
#' @param outcome_value_patterns_ls Named list mapping outcome dimensions to
#'   extraction regexes.
#'
#' @return Numeric scalar outcome value (or `NA_real_`).
#' @export
get_outcome_value <- function(
    outcome_text_chr,
    outcome_dimension_chr,
    outcome_value_patterns_ls
) {
  if (is.na(outcome_dimension_chr)) {
    return(NA_real_)
  }

  pattern_chr <- outcome_value_patterns_ls[[outcome_dimension_chr]]
  if (is.null(pattern_chr)) {
    return(NA_real_)
  }

  matched_chr <- stringr::str_extract(
    outcome_text_chr,
    stringr::regex(pattern_chr, ignore_case = TRUE)
  )

  if (!is.na(matched_chr)) {
    parsed_ls <- get_numeric_result(matched_chr)
    return(parsed_ls$value)
  }

  parsed_ls <- get_numeric_result(outcome_text_chr)
  parsed_ls$value
}

get_pattern_b_blocks <- function(text_chr,
                                 perspective_patterns_ls = NULL,
                                 require_inner_persp_lgl = FALSE) {
  no_split_tb <- tibble::tibble(
    .Pre_Arm_Nbr   = NA_character_,
    .Pre_Arm_Label = NA_character_,
    .Text          = text_chr
  )

  if (is.na(text_chr) || !nzchar(stringr::str_squish(text_chr))) {
    return(no_split_tb)
  }

  marker_locs_mtx <- stringr::str_locate_all(
    text_chr,
    "(?<![A-Za-z0-9])\\([1-9]\\d?\\)\\s+(?=[A-Za-z0-9])"
  )[[1L]]

  if (nrow(marker_locs_mtx) < 2L) {
    return(no_split_tb)
  }

  first_persp_pos_fn <- function(x_chr, pats_ls) {
    flat_ls <- if (is.list(pats_ls) && any(vapply(pats_ls, is.list, logical(1L)))) {
      unlist(pats_ls, recursive = FALSE, use.names = FALSE)
    } else {
      as.list(pats_ls)
    }
    pos_int <- vapply(flat_ls, function(p) {
      if (is.character(p) && length(p) > 1L) {
        locs <- vapply(p, function(sp) {
          as.integer(stringr::str_locate(x_chr, sp)[1L, 1L])
        }, integer(1L))
        locs <- locs[!is.na(locs)]
        if (length(locs) == 0L) NA_integer_ else min(locs)
      } else if (is.character(p) && length(p) == 1L && !is.na(p) && nzchar(p)) {
        as.integer(stringr::str_locate(x_chr, p)[1L, 1L])
      } else {
        NA_integer_
      }
    }, integer(1L))
    pos_int <- pos_int[!is.na(pos_int)]
    if (length(pos_int) == 0L) NA_integer_ else min(pos_int)
  }

  # Pre-perspective mode: never split when a perspective header precedes marker (1) (e.g., Aus 549)
  if (isTRUE(require_inner_persp_lgl) && !is.null(perspective_patterns_ls)) {
    lead_persp_pos <- first_persp_pos_fn(text_chr, perspective_patterns_ls)
    if (!is.na(lead_persp_pos) && lead_persp_pos < marker_locs_mtx[1L, 1L]) {
      return(no_split_tb)
    }
  }

  stat_hdr_pat <- paste0(
    "(?i)(?:\\b(?:icers?|icurs?|inmb|nmb|roi|bcr)\\b|cost[- ]benefit|net\\s+benefit)",
    "\\s*(?:\\([^)]{1,45}\\))?(?:\\s+at\\s+[^:]{1,30})?\\s*[=:\\-\u2013\u2014$+\u2212]"
  )

  n_m       <- nrow(marker_locs_mtx)
  chunk_chr <- character(n_m)
  nbr_chr   <- character(n_m)

  for (i in seq_len(n_m)) {
    start_pos    <- marker_locs_mtx[i, 2L] + 1L
    end_pos      <- if (i < n_m) marker_locs_mtx[i + 1L, 1L] - 1L else nchar(text_chr)
    nbr_chr[i]   <- stringr::str_squish(substr(text_chr, marker_locs_mtx[i, 1L], marker_locs_mtx[i, 2L]))
    chunk_chr[i] <- stringr::str_squish(substr(text_chr, start_pos, end_pos))
  }

  has_stat_lgl <- stringr::str_detect(chunk_chr, stat_hdr_pat)

  # Only split true Pattern B (item 1 wraps a stat header AND >=2 items wrap stat headers)
  if (!isTRUE(has_stat_lgl[1L]) || sum(has_stat_lgl) < 2L) {
    return(no_split_tb)
  }

  # Pre-perspective mode: only split when >=2 numbered arms wrap inner perspective headers (e.g., Intl 5405)
  if (isTRUE(require_inner_persp_lgl) && !is.null(perspective_patterns_ls)) {
    has_persp_lgl <- vapply(chunk_chr, function(ch) {
      !is.na(first_persp_pos_fn(ch, perspective_patterns_ls))
    }, logical(1L))
    if (sum(has_persp_lgl) < 2L) {
      return(no_split_tb)
    }
  }

  out_ls <- lapply(seq_len(n_m), function(i) {
    stat_pos <- stringr::str_locate(chunk_chr[i], stat_hdr_pat)[1L, 1L]
    if (!is.na(stat_pos) && stat_pos > 1L) {
      lbl <- stringr::str_squish(substr(chunk_chr[i], 1L, stat_pos - 1L))
      lbl <- stringr::str_replace(lbl, "[:\\s\u2013\u2014-]+$", "")
      bdy <- stringr::str_squish(substr(chunk_chr[i], stat_pos, nchar(chunk_chr[i])))
      if (!nzchar(lbl)) lbl <- NA_character_
    } else {
      lbl <- NA_character_
      bdy <- chunk_chr[i]
    }
    tibble::tibble(
      .Pre_Arm_Nbr   = nbr_chr[i],
      .Pre_Arm_Label = lbl,
      .Text          = bdy
    )
  })

  dplyr::bind_rows(out_ls)
}

#' Segment Result Text Into Perspective-Tagged Blocks
#'
#' Locates perspective headers from `perspective_patterns_ls`, discards nested
#' sub-matches, and prepends any shared preamble text preceding the first
#' perspective header to each extracted block.
#'
#' @param text_chr Scalar result string.
#' @param perspective_patterns_ls Named list mapping canonical perspectives to
#'   pattern vectors.
#'
#' @return Tibble with columns `.Perspective` and `.Text`.
#' @export
get_perspective_blocks <- function(
    text_chr,
    perspective_patterns_ls
) {
  perspective_patterns_ls <- update_to_normalized_list(perspective_patterns_ls)

  if (is.na(text_chr) || !nzchar(stringr::str_squish(text_chr))) {
    return(tibble::tibble(.Perspective = NA_character_, .Text = text_chr))
  }

  positions_tb <- purrr::imap_dfr(
    perspective_patterns_ls,
    function(patterns_chr, perspective_chr) {
      purrr::map_dfr(
        patterns_chr,
        function(pattern_chr) {
          loc_mat <- stringr::str_locate_all(
            text_chr,
            stringr::fixed(pattern_chr, ignore_case = TRUE)
          )[[1L]]

          if (nrow(loc_mat) == 0L) {
            return(tibble::tibble())
          }

          tibble::tibble(
            .Perspective = perspective_chr,
            .Pattern     = pattern_chr,
            Start        = loc_mat[, 1L],
            End          = loc_mat[, 2L]
          )
        }
      )
    }
  )

  if (nrow(positions_tb) == 0L) {
    return(tibble::tibble(.Perspective = NA_character_, .Text = text_chr))
  }

  all_starts_int <- positions_tb$Start
  all_ends_int   <- positions_tb$End

  positions_tb <- positions_tb %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      Is_Nested = any(
        .data$Start >= all_starts_int &
          .data$End <= all_ends_int &
          (.data$Start != all_starts_int | .data$End != all_ends_int)
      )
    ) %>%
    dplyr::ungroup() %>%
    dplyr::filter(!.data$Is_Nested) %>%
    dplyr::distinct(.data$Start, .data$End, .keep_all = TRUE) %>%
    dplyr::arrange(.data$Start)

  shared_preamble_chr <- if (positions_tb$Start[1L] > 1L) {
    stringr::str_squish(stringr::str_sub(text_chr, 1L, positions_tb$Start[1L] - 1L))
  } else {
    ""
  }

  n_blk         <- nrow(positions_tb)
  block_end_int <- c(positions_tb$Start[-1L] - 1L, nchar(text_chr))

  raw_bodies_chr <- vapply(seq_len(n_blk), function(i) {
    s_pos <- positions_tb$End[i] + 1L
    e_pos <- block_end_int[i]
    if (s_pos > e_pos) {
      return("")
    }
    stringr::str_sub(text_chr, s_pos, e_pos) %>%
      stringr::str_remove("\\([0-9]+\\)\\s*$")
  }, character(1L))

  stat_hdr_pat <- paste0(
    "(?i)(?:\\b(?:icers?|icurs?|inmb|nmb|roi|bcr)\\b|cost[- ]benefit|net\\s+benefit)",
    "\\s*(?:\\([^)]{1,45}\\))?(?:\\s+at\\s+[^:]{1,30})?\\s*[=:\\-\u2013\u2014$+\u2212]"
  )

  trail_hdr_pat <- paste0(
    "(?i)\\r?\\n\\s*",
    "(?:[^\\r\\n:]{1,45}:\\s*)?",
    "(?:\\b(?:icers?|icurs?|inmb|nmb|roi|bcr)\\b|cost[- ]benefit|net\\s+benefit)",
    "(?:(?!\\$[0-9])[^\\r\\n]){0,120}:\\s*$"
  )

  out_text_chr        <- character(n_blk)
  active_preamble_chr <- shared_preamble_chr

  for (i in seq_len(n_blk)) {
    body_chr          <- raw_bodies_chr[i]
    next_preamble_chr <- NULL

    if (i < n_blk) {
      next_has_stat <- isTRUE(stringr::str_detect(raw_bodies_chr[i + 1L], stat_hdr_pat))
      if (!next_has_stat) {
        trail_loc <- stringr::str_locate(body_chr, trail_hdr_pat)
        if (!is.na(trail_loc[1L, 1L])) {
          pre_part <- stringr::str_sub(body_chr, 1L, trail_loc[1L, 1L] - 1L)
          hdr_part <- stringr::str_sub(body_chr, trail_loc[1L, 1L], nchar(body_chr))
          if (nzchar(stringr::str_squish(pre_part))) {
            body_chr          <- pre_part
            next_preamble_chr <- stringr::str_squish(hdr_part)
          }
        }
      }
    }

    body_clean_chr <- stringr::str_squish(body_chr)
    if (nzchar(active_preamble_chr)) {
      pre_has_stat  <- isTRUE(stringr::str_detect(active_preamble_chr, stat_hdr_pat))
      body_has_stat <- isTRUE(stringr::str_detect(body_clean_chr, stat_hdr_pat))
      if (!pre_has_stat || !body_has_stat) {
        body_clean_chr <- stringr::str_squish(paste(active_preamble_chr, body_clean_chr))
      }
    }

    out_text_chr[i] <- body_clean_chr

    if (!is.null(next_preamble_chr)) {
      active_preamble_chr <- next_preamble_chr
    }
  }

  tibble::tibble(
    .Perspective = positions_tb$.Perspective,
    .Text        = out_text_chr
  )
}

#' Strip Trailing Parenthetical Confidence Interval or Dominance Clauses
#'
#' @param text_chr Scalar result string.
#'
#' @return Squished scalar character string containing the leading point
#'   estimate text.
#' @export
get_point_estimate <- function(text_chr) {
  if (is.na(text_chr)) {
    return(NA_character_)
  }

  text_chr %>%
    stringr::str_squish() %>%
    stringr::str_remove(stringr::regex("\\s*\\(95\\s*%?\\s*(CI|UI).*", ignore_case = TRUE)) %>%
    stringr::str_remove(stringr::regex("\\s*\\(dominant.*", ignore_case = TRUE)) %>%
    stringr::str_remove(stringr::regex("\\s*\\(dominated.*", ignore_case = TRUE)) %>%
    stringr::str_squish()
}

#' Extract Leading Colon-Delimited Prefix Label From Text
#'
#' @param text_chr Scalar text string.
#'
#' @return Squished prefix string including trailing colon, or `NA_character_`
#'   if none exists.
#' @export
get_prefix_text <- function(text_chr) {
  prefix_chr <- stringr::str_extract(text_chr, "^[^:]+:")
  if (is.na(prefix_chr)) {
    return(NA_character_)
  }
  stringr::str_squish(prefix_chr)
}

#' Derive QA Triage Status Bucket From Concatenated QA Flags
#'
#' Classifies each evaluation row into `"Implausible"`, `"Flagged"`, or
#' `"Clean"` based on its `QA_Flags` string.
#'
#' @param qa_flags_chr Character vector of semicolon-delimited QA flag strings.
#'
#' @return Character vector of `"Implausible"`, `"Flagged"`, or `"Clean"`.
#' @keywords internal
get_qa_status_chr <- function(qa_flags_chr) {
  flags_chr <- dplyr::coalesce(as.character(qa_flags_chr), "")
  dplyr::case_when(
    stringr::str_detect(flags_chr, "IMPLAUSIBLE") ~ "Implausible",
    nzchar(stringr::str_squish(flags_chr))        ~ "Flagged",
    TRUE                                          ~ "Clean"
  )
}

#' Load Raw Cost-Effectiveness Summary and Extended Input Tables
#'
#' Reads `.rds` or `.xlsx` files configured under `config_ls$input_dir_1L_chr`
#' (`Cost_Effectiveness` subdirectory) and validates that both `"summary"` and
#' `"extended"` tables exist with non-empty extended results.
#'
#' @param config_ls Configuration list containing `input_dir_1L_chr`,
#'   `file_names_chr`, and `sheet_names_chr`.
#'
#' @return Named list of loaded data frames/tibbles including `"summary"` and
#'   `"extended"`.
#' @export
get_raw_ce_inputs_ls <- function(config_ls) {
  out_ls <- purrr::map2(
    config_ls$file_names_chr,
    config_ls$sheet_names_chr,
    function(file_nm_1L_chr, sheet_nm_1L_chr) {
      file_path_1L_chr <- file.path(config_ls$input_dir_1L_chr, "Cost_Effectiveness", file_nm_1L_chr)
      if (stringr::str_ends(stringr::str_to_lower(file_nm_1L_chr), "\\.rds")) {
        readRDS(file_path_1L_chr)
      } else {
        readxl::read_xlsx(file_path_1L_chr, sheet = sheet_nm_1L_chr)
      }
    }
  )
  names(out_ls) <- names(config_ls$file_names_chr) %||% config_ls$sheet_names_chr
  stopifnot(
    is.list(out_ls),
    all(c("summary", "extended") %in% names(out_ls)),
    nrow(out_ls$extended) > 0L
  )
  out_ls
}

#' Extract Leading Intervention Label Before the First Colon
#'
#' @param result_text_chr Scalar result text string.
#'
#' @return Squished intervention label string (or `NA_character_`).
#' @export
get_result_intervention_label <- function(result_text_chr) {
  if (is.na(result_text_chr)) {
    return(NA_character_)
  }

  label_chr <- result_text_chr %>%
    stringr::str_extract("^[^:]+") %>%
    stringr::str_squish()

  dplyr::na_if(label_chr, "")
}

#' Classify Qualitative or Numeric Status of a Result String
#'
#' @param text_chr Scalar result text string.
#' @param result_status_patterns_ls Named list mapping qualitative status
#'   labels to regex pattern vectors.
#' @param numeric_patterns_chr Character vector of regex patterns indicating a
#'   numeric estimate.
#'
#' @return Matched status label, `"Numeric"`, or `"Unknown"`.
#' @export
get_result_status <- function(
    text_chr,
    result_status_patterns_ls,
    numeric_patterns_chr
) {
  if (is.na(text_chr)) {
    return("Unknown")
  }

  text_chr <- stringr::str_squish(text_chr)
  text_lower_chr <- stringr::str_to_lower(text_chr)

  if (stringr::str_detect(text_lower_chr, "^[:;\\s-]*(?:nr|not\\s+reported|n\\.?/?a\\.?|unknown)(?![a-z])") ||
      grepl(":\\s*cost[- ]?saving\\s*\\z", text_lower_chr, perl = TRUE)) {
    return("Unknown")
  }

  status_scan_chr <- transform_dom_status_scan_chr(text_lower_chr)

  best_status <- NA_character_
  best_pos    <- Inf
  for (status_chr in names(result_status_patterns_ls)) {
    patterns_chr <- result_status_patterns_ls[[status_chr]]
    pattern_regex_chr <- paste(paste0("\\b(?:", patterns_chr, ")\\b"), collapse = "|")
    loc <- stringr::str_locate(
      status_scan_chr,
      stringr::regex(pattern_regex_chr, ignore_case = TRUE)
    )
    if (!is.na(loc[1L, 1L]) && loc[1L, 1L] < best_pos) {
      best_pos    <- loc[1L, 1L]
      best_status <- status_chr
    }
  }
  if (!is.na(best_status)) {
    return(best_status)
  }

  for (pattern_chr in numeric_patterns_chr) {
    if (stringr::str_detect(text_chr, pattern_chr)) {
      return("Numeric")
    }
  }

  "Unknown"
}

#' Get a character column safely from a tibble, returning fallback if absent
#' @param tb Tibble or data frame.
#' @param col_1L_chr Column name.
#' @param default_1L_chr Fallback scalar when column is absent.
#' @return Character vector of length `nrow(tb)`.
#' @export
get_safe_col_chr <- function(tb, col_1L_chr, default_1L_chr = NA_character_) {
  if (col_1L_chr %in% names(tb)) as.character(tb[[col_1L_chr]]) else rep(default_1L_chr, nrow(tb))
}

#' Get a numeric column safely from a tibble, returning NA if absent
#' @param tb Tibble or data frame.
#' @param col_1L_chr Column name.
#' @return Numeric vector of length `nrow(tb)`.
#' @export
get_safe_col_num <- function(tb, col_1L_chr) {
  if (col_1L_chr %in% names(tb)) suppressWarnings(as.numeric(tb[[col_1L_chr]])) else rep(NA_real_, nrow(tb))
}

#' Tokenize Normalized Text Into Unique Alphanumeric Tokens
#'
#' Lowercases strings, splits on non-alphanumeric characters, and strips empty
#' tokens, specified stopwords, and single-digit tokens (`"1"`-`"9"`).
#'
#' @param txt_chr Character vector of text strings to tokenize.
#' @param stop_words_chr Optional character vector of lowercase stopwords to
#'   exclude.
#' @param min_chars_1L_int Minimum character length required to retain a token
#'   (default `1L`).
#'
#' @return List of character vectors of unique retained tokens.
#' @keywords internal
get_shared_text_tokens <- function(
    txt_chr,
    stop_words_chr = character(),
    min_chars_1L_int = 1L
) {
  excl_chr <- unique(c("", as.character(1L:9L), tolower(as.character(stop_words_chr))))
  lapply(as.character(txt_chr), function(x) {
    if (is.na(x) || !nzchar(x)) return(character())
    toks <- unlist(stringr::str_split(stringr::str_replace_all(tolower(x), "[^a-z0-9]+", " "), "\\s+"))
    toks <- unique(setdiff(toks, excl_chr))
    toks[nchar(toks) >= as.integer(min_chars_1L_int)]
  })
}

#' Get original summary cell extracts and source Author_Year from a cohort list or visual_compare_tb
#' @param cohort_or_vc_obj Cohort results list containing `pipe_ls$visual_compare_tb`, or a bare `visual_compare_tb` data frame.
#' @param raw_sum_col_1L_chr Preferred raw summary text column name (auto-falls back to first `^Raw_Sum_CE` column if absent).
#' @return Tibble keyed by character `(Paper_id, .summary_row_id)`.
#' @export
get_source_context_tb <- function(cohort_or_vc_obj,
                                  raw_sum_col_1L_chr = "Raw_Sum_CE_2024") {
  vc_tb <- if (is.data.frame(cohort_or_vc_obj)) {
    cohort_or_vc_obj
  } else if (is.list(cohort_or_vc_obj)) {
    cohort_or_vc_obj[["pipe_ls"]][["visual_compare_tb"]]
  } else {
    NULL
  }

  empty_tb <- dplyr::tibble(
    Paper_id        = character(0),
    .summary_row_id = character(0),
    Source_Extract  = character(0),
    Author_Year_Src = character(0)
  )
  if (is.null(vc_tb) || !is.data.frame(vc_tb) || nrow(vc_tb) == 0L) return(empty_tb)

  raw_col <- if (!is.null(raw_sum_col_1L_chr) && raw_sum_col_1L_chr %in% names(vc_tb)) {
    raw_sum_col_1L_chr
  } else {
    hits <- grep("^Raw_Sum_CE", names(vc_tb), value = TRUE)
    if (length(hits) > 0L) hits[1L] else NA_character_
  }
  has_raw <- !is.na(raw_col)
  has_ay  <- "Author_Year" %in% names(vc_tb)
  if (!has_raw && !has_ay) return(empty_tb)

  dplyr::tibble(
    Paper_id        = as.character(vc_tb[["Paper_id"]]),
    .summary_row_id = as.character(vc_tb[[".summary_row_id"]]),
    Source_Extract  = if (has_raw) transform_extract_text_chr(vc_tb[[raw_col]]) else NA_character_,
    Author_Year_Src = if (has_ay)  transform_clean_text_chr(vc_tb[["Author_Year"]]) else NA_character_
  ) |>
    dplyr::group_by(.data[["Paper_id"]], .data[[".summary_row_id"]]) |>
    dplyr::summarise(
      Source_Extract  = get_first_nonblank_chr(.data[["Source_Extract"]], NA_character_),
      Author_Year_Src = get_first_nonblank_chr(.data[["Author_Year_Src"]], NA_character_),
      .groups = "drop"
    )
}

#' Segment Result Text Into Typed Statistic Blocks
#'
#' Locates statistic-type anchor phrases from `statistic_patterns_ls`, resolves
#' overlapping anchors by longest match, and slices subsequent text up to the
#' next anchor.
#'
#' @param text_chr Scalar result string.
#' @param statistic_patterns_ls Named list mapping statistic types to fixed
#'   substring patterns.
#' @param keep_unmatched_rows_lgl Logical scalar; if `TRUE`, returns the full
#'   squished text with missing `Statistic_Type` and `Statistic_Context` when no
#'   anchor matches.
#'
#' @return Tibble with columns `Statistic_Type`, `Statistic_Context`, and
#'   `Statistic_Text`.
#' @export
get_statistic_blocks <- function(
    text_chr,
    statistic_patterns_ls,
    keep_unmatched_rows_lgl = TRUE
) {
  if (is.na(text_chr)) {
    return(tibble::tibble(
      Statistic_Type    = NA_character_,
      Statistic_Context = NA_character_,
      Statistic_Text    = NA_character_
    ))
  }

  text_lower_chr <- stringr::str_to_lower(text_chr)

  fixed_matches_tb <- purrr::imap_dfr(
    statistic_patterns_ls,
    function(patterns_chr, statistic_chr) {
      purrr::map_dfr(
        patterns_chr,
        function(pattern_chr) {
          locs_mtx <- stringr::str_locate_all(
            string  = text_lower_chr,
            pattern = stringr::fixed(stringr::str_to_lower(pattern_chr))
          )[[1L]]

          if (nrow(locs_mtx) == 0L) {
            return(tibble::tibble())
          }

          tibble::tibble(
            Statistic_Type = statistic_chr,
            pattern_chr    = pattern_chr,
            start_int      = locs_mtx[, 1L],
            end_int        = locs_mtx[, 2L]
          )
        }
      )
    }
  )

  # Supplemental regex pass for plural headers (ICERs/ICURs) and parenthesized qualifiers
  supp_regex_ls <- list(
    ICER = "(?<![a-z])(?:icers|icurs)(?:\\s*\\([^)]{1,45}\\))?\\s*(?:[=:]|[-\u2013\u2014])",
    INMB = "(?<![a-z])inmb\\s*\\([^)]{1,45}\\)(?:\\s+at\\s+[^:]{1,30})?\\s*(?:[=:]|[-\u2013\u2014])",
    NMB  = "(?<![a-z])nmb\\s*\\([^)]{1,45}\\)(?:\\s+at\\s+[^:]{1,30})?\\s*(?:[=:]|[-\u2013\u2014])",
    BCR  = "(?<![a-z])bcr\\s*\\([^)]{1,45}\\)(?:\\s+at\\s+[^:]{1,30})?\\s*(?:[=:]|[-\u2013\u2014])",
    ROI  = "(?<![a-z])roi\\s*\\([^)]{1,45}\\)(?:\\s+at\\s+[^:]{1,30})?\\s*(?:[=:]|[-\u2013\u2014])"
  )

  supp_matches_tb <- purrr::imap_dfr(
    supp_regex_ls,
    function(pat_chr, statistic_chr) {
      locs_mtx <- stringr::str_locate_all(
        string  = text_chr,
        pattern = stringr::regex(pat_chr, ignore_case = TRUE)
      )[[1L]]

      if (nrow(locs_mtx) == 0L) {
        return(tibble::tibble())
      }

      tibble::tibble(
        Statistic_Type = statistic_chr,
        pattern_chr    = pat_chr,
        start_int      = locs_mtx[, 1L],
        end_int        = locs_mtx[, 2L]
      )
    }
  )

  matches_tb <- dplyr::bind_rows(fixed_matches_tb, supp_matches_tb)

  if (nrow(matches_tb) == 0L) {
    if (keep_unmatched_rows_lgl) {
      return(tibble::tibble(
        Statistic_Type    = NA_character_,
        Statistic_Context = NA_character_,
        Statistic_Text    = stringr::str_squish(text_chr)
      ))
    }
    return(tibble::tibble())
  }

  matches_tb <- matches_tb %>%
    dplyr::mutate(match_width = .data$end_int - .data$start_int) %>%
    dplyr::group_by(.data$start_int) %>%
    dplyr::slice_max(.data$match_width, n = 1L, with_ties = FALSE) %>%
    dplyr::ungroup() %>%
    dplyr::arrange(.data$start_int)

  out_ls <- list()
  n_m <- nrow(matches_tb)
  has_val_or_status_pat <- stringr::regex(
    "\\d|dominant|dominated|non[-\\s]?inferior|cost[-\\s]?neutral|cost[-\\s]?saving|equivalent|\\bnr\\b|not\\s+reported",
    ignore_case = TRUE
  )

  for (i in seq_len(n_m)) {
    start_pos <- matches_tb$end_int[i] + 1L
    end_pos <- if (i < n_m) matches_tb$start_int[i + 1L] - 1L else nchar(text_chr)
    stat_txt <- if (start_pos <= end_pos) {
      stringr::str_squish(substr(text_chr, start_pos, end_pos))
    } else {
      ""
    }

    # Skip empty/umbrella header stubs immediately followed by another statistic header
    if (i < n_m && !stringr::str_detect(stat_txt, has_val_or_status_pat)) {
      next
    }

    out_ls[[length(out_ls) + 1L]] <- tibble::tibble(
      Statistic_Type    = matches_tb$Statistic_Type[i],
      Statistic_Context = stringr::str_squish(substr(text_chr, matches_tb$start_int[i], matches_tb$end_int[i])),
      Statistic_Text    = stat_txt
    )
  }

  if (length(out_ls) == 0L) {
    return(tibble::tibble(
      Statistic_Type    = NA_character_,
      Statistic_Context = NA_character_,
      Statistic_Text    = stringr::str_squish(text_chr)
    ))
  }

  dplyr::bind_rows(out_ls)
}

#' Get canonical one-row-per-study Author / Year lookup (preserving metadata vs. source strings)
#' @param cl_tb Cohort `classified_tb`.
#' @param src_ctx_tb Tibble from `get_source_context_tb()`.
#' @return Tibble with `Study_ID`, `Author_Year`, `Author_Year_Meta`, `Author_Year_Src`.
#' @export
get_study_author_year_tb <- function(cl_tb, src_ctx_tb) {
  ids_chr <- sort(unique(as.character(cl_tb[["Paper_id"]])))
  meta_tb <- dplyr::tibble(
    Study_ID         = as.character(cl_tb[["Paper_id"]]),
    Author_Year_Meta = transform_clean_text_chr(get_safe_col_chr(cl_tb, "Author_Year"))
  ) |>
    dplyr::group_by(.data[["Study_ID"]]) |>
    dplyr::summarise(Author_Year_Meta = get_first_nonblank_chr(.data[["Author_Year_Meta"]], NA_character_), .groups = "drop")

  src_tb <- if (nrow(src_ctx_tb) > 0L) {
    src_ctx_tb |>
      dplyr::group_by(.data[["Paper_id"]]) |>
      dplyr::summarise(Author_Year_Src = get_first_nonblank_chr(.data[["Author_Year_Src"]], NA_character_), .groups = "drop") |>
      dplyr::rename(Study_ID = "Paper_id")
  } else {
    dplyr::tibble(Study_ID = character(0), Author_Year_Src = character(0))
  }

  dplyr::tibble(Study_ID = ids_chr) |>
    dplyr::left_join(meta_tb, by = "Study_ID") |>
    dplyr::left_join(src_tb,  by = "Study_ID") |>
    dplyr::mutate(
      Author_Year = dplyr::coalesce(.data[["Author_Year_Meta"]], .data[["Author_Year_Src"]], paste0("Study ", .data[["Study_ID"]]))
    )
}

#' Expand and Normalize Delimited Study Perspective Strings
#'
#' @param perspective_chr Character string containing one or more perspectives
#'   delimited by newlines or semicolons.
#' @param perspective_normalization_ls Named list mapping canonical perspective
#'   labels to vectors of raw variant strings.
#'
#' @return Tibble with single column `Expanded_Perspective` containing unique
#'   normalized perspective labels.
#' @export
get_study_perspective_blocks <- function(
    perspective_chr,
    perspective_normalization_ls
) {
  if (length(perspective_chr) == 0 || is.null(perspective_chr) || all(is.na(perspective_chr))) {
    return(tibble::tibble(Expanded_Perspective = NA_character_))
  }

  expanded_chr <- as.character(perspective_chr) %>%
    stringr::str_split("\\r\\n|\\n|;") %>%
    purrr::pluck(1) %>%
    stringr::str_trim()

  expanded_chr <- expanded_chr[expanded_chr != ""]
  if (length(expanded_chr) == 0) {
    return(tibble::tibble(Expanded_Perspective = NA_character_))
  }

  expanded_chr <- purrr::map_chr(
    expanded_chr,
    function(x) {
      matched_perspective_chr <- names(
        purrr::keep(
          perspective_normalization_ls,
          ~ any(stringr::str_to_lower(x) == stringr::str_to_lower(.x))
        )
      )
      if (length(matched_perspective_chr) > 0) matched_perspective_chr[1] else x
    }
  )

  tibble::tibble(Expanded_Perspective = unique(expanded_chr))
}

#' Identify Cost-Effectiveness Result Columns in a Summary Table
#'
#' @param summary_tb Summary data frame or tibble.
#'
#' @return Character vector of column names containing cost-effectiveness
#'   result text.
#' @export
get_summary_ce_result_cols <- function(summary_tb) {
  if (is.null(summary_tb) || ncol(summary_tb) == 0L) return(character(0L))
  nms <- names(summary_tb)
  excl_exact_pat <- "(?i)^(?:raw_extended_results_text|ce_code_raw|ce_effective_raw|ce\\s*code|ce\\s*classification|cost[- ]effective)\\s*$"
  excl_pref_pat  <- "(?i)^(?:no\\.?\\s+|studies\\s+employed|check\\s+sum)"
  cands <- nms[
    !stringr::str_detect(nms, excl_exact_pat) &
      !stringr::str_detect(nms, excl_pref_pat)
  ]
  exact_ce <- cands[stringr::str_detect(
    cands,
    "(?i)cost[- ]effect(?:iveness)?\\s+outcomes?|\\bce[-_ ]?(?:results?|outcomes?)\\b"
  )]
  if (length(exact_ce) > 0L) return(exact_ce)
  meta_pat <- "(?i)^(?:paper_?id|author|year|title|journal|country|setting|population|target|sample|age|sex|gender|perspective|time_?horizon|horizon|discount|currency|price_?year|intervention|comparator|outcome_?measure|study_?design|model|notes?|comment|source|doi|pmid|url)$"
  non_meta <- cands[!stringr::str_detect(cands, meta_pat)]
  ce_cols  <- non_meta[stringr::str_detect(non_meta, "(?i)\\b(?:results?|ce|icer|icur|inmb|nmb|roi|bcr)\\b")]
  if (length(ce_cols) > 0L) ce_cols else non_meta[vapply(summary_tb[non_meta], is.character, logical(1L))]
}

#' Get summary-sheet row indices from Sheet Row display labels
#' @description Extracts the integer row index `N` from labels such as `"Row 36 (#95)"`.
#' @param x Character vector of `Sheet Row` display labels.
#' @return Integer vector of the same length as `x`, with `NA_integer_` where no
#'   `"Row <digits>"` token is present.
#' @export
get_summary_row_idx_int <- function(x) {
  txt <- dplyr::coalesce(as.character(x), "")
  m   <- regexpr("Row\\s+[0-9]+", txt)
  out <- rep(NA_integer_, length(txt))
  ok  <- m > 0L
  out[ok] <- suppressWarnings(as.integer(gsub("[^0-9]", "", regmatches(txt, m))))
  out
}

#' Detect south-west quadrant cost-effectiveness evaluations
#'
#' Uses incremental cost and outcome signs when both are available (matching
#' less costly and less effective evaluations), and falls back to result-text
#' patterns while ignoring percentage-tagged quadrant probability splits.
#'
#' @param text_chr Character vector of result text strings.
#' @param inc_cost_dbl Optional numeric vector of incremental costs.
#' @param inc_out_dbl Optional numeric vector of incremental outcomes.
#' @param sw_flag_lgl Optional existing logical vector of SW-quadrant flags.
#' @return Logical vector flagging south-west quadrant evaluations.
#' @export
get_sw_quadrant_lgl <- function(
    text_chr,
    inc_cost_dbl = NULL,
    inc_out_dbl  = NULL,
    sw_flag_lgl  = NULL
) {
  n_1L_int <- length(text_chr)
  if (n_1L_int == 0L) return(logical(0L))

  base_lgl <- if (is.null(sw_flag_lgl) || length(sw_flag_lgl) != n_1L_int) {
    rep(FALSE, n_1L_int)
  } else {
    dplyr::coalesce(as.logical(sw_flag_lgl), FALSE)
  }

  has_dC_lgl <- !is.null(inc_cost_dbl) && length(inc_cost_dbl) == n_1L_int
  has_dE_lgl <- !is.null(inc_out_dbl)  && length(inc_out_dbl)  == n_1L_int
  sign_known_lgl <- rep(FALSE, n_1L_int)
  sign_sw_lgl    <- rep(FALSE, n_1L_int)
  if (has_dC_lgl && has_dE_lgl) {
    ic_dbl <- suppressWarnings(as.numeric(inc_cost_dbl))
    io_dbl <- suppressWarnings(as.numeric(inc_out_dbl))
    sign_known_lgl <- !is.na(ic_dbl) & !is.na(io_dbl)
    sign_sw_lgl    <- sign_known_lgl & ic_dbl < 0 & io_dbl < 0
  }

  txt_low_chr <- tolower(dplyr::coalesce(as.character(text_chr), ""))
  explicit_lgl <- grepl(
    "sav(?:e|ed|ing)\\s+per\\s+(?:qaly|daly)\\s+(?:loss|lost)|(?:\\bper\\s+|/)\\s*(?:qaly|daly)\\s+(?:loss|lost)\\b",
    txt_low_chr,
    perl = TRUE
  )
  pct_split_pat_1L_chr <- paste0(
    "\\b\\d+(?:\\.\\d+)?\\s*%\\s*(?:prob(?:ability)?\\s+|chance\\s+)?",
    "(?:of\\s+being\\s+)?(?:in\\s+(?:the\\s+)?)?",
    "(?:south[-\\s]?west(?:\\s+quadrant)?|less\\s+costly\\s*(?:&|and|,)\\s*less\\s+effective)"
  )
  quad_scan_chr <- gsub(pct_split_pat_1L_chr, " ", txt_low_chr, perl = TRUE)
  quad_lgl <- grepl(
    "south[-\\s]?west|less\\s+costly.{0,25}less\\s+effective",
    quad_scan_chr,
    perl = TRUE
  )

  base_lgl | sign_sw_lgl | (!sign_known_lgl & (explicit_lgl | quad_lgl))
}


#' Split Multi-Horizon Result Text Into Time-Horizon-Specific Segments
#'
#' Supports both estimate-before-horizon grammar (e.g.,
#' `"$45,005 (1-year); $2,711 (31-year)"`) and horizon-before-estimate grammar
#' (e.g., `"6mth: $1,272 ... 1yr: $2,788"`).
#'
#' @param text_chr Scalar result string.
#' @param horizon_patterns_ls Named list mapping canonical horizon labels to
#'   pattern vectors.
#'
#' @return Tibble with columns `Time_Horizon` and `Temporal_Result_Text`.
#' @export

get_temporal_results <- function(text_chr, horizon_patterns_ls) {
  if (is.na(text_chr)) {
    return(tibble::tibble(Time_Horizon = NA_character_, Temporal_Result_Text = NA_character_))
  }
  text_chr <- stringr::str_squish(text_chr)

  # Separate trailing probability note so parenthetical horizons inside it
  # never trigger spurious horizon splits or get truncated mid-parenthesis.
  prob_loc <- stringr::str_locate(
    text_chr,
    stringr::regex("\\s*(?:;\\s*)?(?:CE\\s+)?probabilit(?:y|ies)\\b.*$", ignore_case = TRUE)
  )
  has_prob_tail <- !is.na(prob_loc[1L, "start"])
  body_chr <- if (has_prob_tail) {
    stringr::str_squish(substr(text_chr, 1L, prob_loc[1L, "start"] - 1L))
  } else {
    text_chr
  }
  prob_tail <- if (has_prob_tail) {
    stringr::str_squish(stringr::str_remove(
      substr(text_chr, prob_loc[1L, "start"], nchar(text_chr)), "^;\\s*"
    ))
  } else {
    NA_character_
  }
  prob_prefix <- if (has_prob_tail) {
    stringr::str_trim(stringr::str_remove(prob_tail, ":.*$"))
  } else {
    NA_character_
  }

  all_horizon_patterns_chr <- unique(unlist(horizon_patterns_ls, use.names = FALSE))
  estimate_before_hits <- stringr::str_match_all(body_chr, "\\$[^;]+?\\(([^\\)]+)\\)")[[1]]
  if (nrow(estimate_before_hits) > 0) {
    keep_idx_lgl <- purrr::map_lgl(estimate_before_hits[, 2], function(label_chr) {
      any(stringr::str_detect(
        stringr::str_to_lower(label_chr),
        stringr::regex(paste(all_horizon_patterns_chr, collapse = "|"), ignore_case = TRUE)
      ))
    })
    estimate_before_hits <- estimate_before_hits[keep_idx_lgl, , drop = FALSE]
  }
  if (nrow(estimate_before_hits) > 1) {
    out_ls <- purrr::map(seq_len(nrow(estimate_before_hits)), function(i) {
      estimate_chr <- stringr::str_trim(estimate_before_hits[i, 1])
      horizon_chr  <- stringr::str_trim(estimate_before_hits[i, 2])
      estimate_chr <- get_without_horizon_suffix(estimate_chr, horizon_chr = horizon_chr)
      seg_chr      <- get_clean_temporal_segment(estimate_chr)
      tibble::tibble(
        Time_Horizon = horizon_chr,
        Temporal_Result_Text = add_horizon_prob(seg_chr, horizon_chr, prob_tail, prob_prefix)
      )
    })
    return(dplyr::bind_rows(out_ls))
  }

  horizon_regex_chr <- paste(
    stringr::str_replace_all(all_horizon_patterns_chr, "([\\-])", "\\\\\\1"),
    collapse = "|"
  )
  matches_mat <- stringr::str_locate_all(
    stringr::str_to_lower(body_chr),
    stringr::regex(horizon_regex_chr, ignore_case = TRUE)
  )[[1]]
  if (nrow(matches_mat) <= 1) {
    return(tibble::tibble(
      Time_Horizon = NA_character_,
      Temporal_Result_Text = get_clean_temporal_segment(text_chr)
    ))
  }

  out_ls <- vector("list", nrow(matches_mat))
  for (i in seq_len(nrow(matches_mat))) {
    start_pos <- matches_mat[i, "start"]
    end_pos   <- if (i < nrow(matches_mat)) matches_mat[i + 1, "start"] - 1 else nchar(body_chr)
    segment_chr <- substr(body_chr, start_pos, end_pos)
    horizon_chr <- stringr::str_extract(
      segment_chr, stringr::regex(horizon_regex_chr, ignore_case = TRUE)
    )
    segment_chr <- get_clean_temporal_segment(
      get_without_horizon_prefix(segment_chr, horizon_chr)
    )
    out_ls[[i]] <- tibble::tibble(
      Time_Horizon = horizon_chr,
      Temporal_Result_Text = add_horizon_prob(segment_chr, horizon_chr, prob_tail, prob_prefix)
    )
  }
  dplyr::bind_rows(out_ls)
}



#' Parse Lower and Upper Uncertainty Interval Bounds and Statuses From Text
#'
#' Extracts parenthetical or labeled `90%`/`95%`/`99%` `CI`/`UI`/`CrI` ranges,
#' handling numeric bounds with `k`/`m`/`b` scale suffixes as well as
#' qualitative endpoints (`"Dominant"`, `"Dominated"`, `"Similar"`).
#'
#' @param text_chr Scalar result string.
#'
#' @return One-row tibble with columns `CI_Lower`, `CI_Upper`,
#'   `CI_Lower_Status`, and `CI_Upper_Status`.
#' @export
get_uncertainty_bounds_from_text <- function(text_chr) {
  empty_res <- tibble::tibble(
    CI_Lower = NA_real_,
    CI_Upper = NA_real_,
    CI_Lower_Status = NA_character_,
    CI_Upper_Status = NA_character_
  )

  if (is.null(text_chr) || length(text_chr) == 0L || is.na(text_chr[1L])) {
    return(empty_res)
  }

  txt_1 <- stringr::str_squish(as.character(text_chr[1L]))
  if (txt_1 == "") {
    return(empty_res)
  }

  minus_class_chr <- "[-\u2013\u2014\u2212]"

  parse_single_num_dbl <- function(x_chr) {
    if (is.na(x_chr) || stringr::str_squish(x_chr) == "") return(NA_real_)

    m_chr <- stringr::str_extract(
      x_chr,
      paste0(
        "(?i)", minus_class_chr, "?\\s*(?:A?\\$)?\\s*\\d[\\d,]*(?:\\.\\d+)?",
        "\\s*(?:billion|million|b|m|k)?"
      )
    )
    if (is.na(m_chr)) return(NA_real_)

    mult_dbl <- dplyr::case_when(
      stringr::str_detect(stringr::str_to_lower(m_chr), "billion|\\bb\\b") ~ 1e9,
      stringr::str_detect(stringr::str_to_lower(m_chr), "million|\\bm\\b") ~ 1e6,
      stringr::str_detect(stringr::str_to_lower(m_chr), "\\bk\\b") ~ 1e3,
      TRUE ~ 1
    )

    clean_num_chr <- stringr::str_replace_all(
      m_chr,
      paste0("(?i)", minus_class_chr, "|A?\\$|,|\\s|billion|million|b|m|k"),
      ""
    )
    val_dbl <- suppressWarnings(as.numeric(clean_num_chr))
    if (is.na(val_dbl)) return(NA_real_)

    sign_dbl <- if (stringr::str_detect(m_chr, paste0("^\\s*", minus_class_chr))) -1 else 1
    sign_dbl * val_dbl * mult_dbl
  }

  parse_endpoint <- function(end_chr) {
    if (is.na(end_chr) || stringr::str_squish(end_chr) == "") {
      return(list(val = NA_real_, status = NA_character_))
    }
    low_chr <- stringr::str_to_lower(stringr::str_squish(end_chr))

    if (stringr::str_detect(low_chr, "^(nr|not reported|wtp|probability|ce plane)\\b")) {
      return(list(val = NA_real_, status = NA_character_))
    }
    if (stringr::str_detect(low_chr, "\\bdominant\\b|cost[- ]saving")) {
      return(list(val = NA_real_, status = "Dominant"))
    }
    if (stringr::str_detect(low_chr, "\\bdominated\\b")) {
      return(list(val = NA_real_, status = "Dominated"))
    }
    if (stringr::str_detect(low_chr, "\\bnon[- ]?inferior(?:ity)?\\b|no\\s+(?:statistically\\s+)?significant\\s+differences?|\\bcost[- ]?neutral\\b|\\bequivalen(?:t|ce)\\b")) {
      return(list(val = NA_real_, status = "Similar"))
    }

    num_val_dbl <- parse_single_num_dbl(end_chr)
    if (!is.na(num_val_dbl)) {
      return(list(val = num_val_dbl, status = "Numeric"))
    }

    list(val = NA_real_, status = NA_character_)
  }

  paren_mat <- stringr::str_match_all(txt_1, "\\(([^()]*)\\)")[[1L]]
  paren_matches_chr <- if (nrow(paren_mat) > 0L) paren_mat[, 2L] else character()

  interval_pool_chr <- character()
  if (length(paren_matches_chr) > 0L) {
    has_range_lgl <- stringr::str_detect(
      stringr::str_to_lower(paren_matches_chr),
      "\\s+to\\s+|[\u2013\u2014]|\\s+-\\s+"
    )
    interval_pool_chr <- c(interval_pool_chr, paren_matches_chr[has_range_lgl])
  }

  ci_clause_chr <- stringr::str_extract(
    txt_1,
    "(?i)(?:90%|95%|99%)?\\s*(?:cr?i|ui|uncertainty interval|confidence interval)[:\\s]*[^;\\r\\n]+"
  )
  if (!is.na(ci_clause_chr)) {
    interval_pool_chr <- c(interval_pool_chr, ci_clause_chr)
  }

  if (length(interval_pool_chr) == 0L) {
    return(empty_res)
  }

  sep_pattern_chr <- "(?i)\\s+to\\s+|[\u2013\u2014]|\\s+-\\s+"
  range_cand_chr <- interval_pool_chr[stringr::str_detect(interval_pool_chr, sep_pattern_chr)][1L]
  if (is.na(range_cand_chr)) {
    return(empty_res)
  }

  cleaned_range_chr <- stringr::str_replace(
    range_cand_chr,
    "(?i)^\\s*(?:90%|95%|99%)?\\s*(?:cr?i|ui|uncertainty interval|confidence interval)[:\\s]*",
    ""
  )

  parts_chr <- stringr::str_split(cleaned_range_chr, sep_pattern_chr, n = 2L)[[1L]]
  if (length(parts_chr) < 2L) {
    return(empty_res)
  }

  lo_ls <- parse_endpoint(parts_chr[1L])
  hi_ls <- parse_endpoint(parts_chr[2L])

  tibble::tibble(
    CI_Lower = lo_ls$val,
    CI_Upper = hi_ls$val,
    CI_Lower_Status = lo_ls$status,
    CI_Upper_Status = hi_ls$status
  )
}

#' Identify Study Features Associated With Heterogeneous Effectiveness Outcomes
#'
#' Checks which candidate columns in `feature_cols_chr` exhibit varying
#' proportions of `"Yes"` vs. `"No"` outcomes in `df_sub[[".eff_bucket"]]`
#' across feature levels.
#'
#' @param df_sub Stratum subset tibble containing `.eff_bucket` and candidate
#'   feature columns.
#' @param feature_cols_chr Named character vector mapping human-readable feature
#'   labels to column names in `df_sub`.
#'
#' @return Scalar string listing varying feature labels separated by `"; "`,
#'   `"Other / unspecified feature"` if outcomes vary without an observed
#'   feature difference, or `"\u2014"` when all outcomes fall in one bucket.
#' @export
get_varying_features <- function(df_sub, feature_cols_chr) {
  y_vec <- df_sub[[".eff_bucket"]]
  if (dplyr::n_distinct(y_vec) <= 1L) return("\u2014")

  varying_labels_chr <- character(0L)

  for (feat_label_1L in names(feature_cols_chr)) {
    col_1L <- feature_cols_chr[[feat_label_1L]]
    if (is.na(col_1L) || !col_1L %in% names(df_sub)) next

    f_vec <- stringr::str_squish(as.character(df_sub[[col_1L]]))
    f_vec <- dplyr::if_else(is.na(f_vec) | !nzchar(f_vec), "Unspecified", f_vec)

    levels_chr <- unique(f_vec)
    if (length(levels_chr) <= 1L) next

    counts_mat <- vapply(levels_chr, function(lvl_1L) {
      idx <- which(f_vec == lvl_1L)
      c(
        yes_n = sum(y_vec[idx] == "Yes"),
        no_n  = sum(y_vec[idx] == "No"),
        tot_n = length(idx)
      )
    }, integer(3L))

    ref_yes <- counts_mat["yes_n", 1L]
    ref_no  <- counts_mat["no_n",  1L]
    ref_tot <- counts_mat["tot_n", 1L]

    has_diff_lgl <- FALSE
    for (k in seq.int(2L, ncol(counts_mat))) {
      cur_yes <- counts_mat["yes_n", k]
      cur_no  <- counts_mat["no_n",  k]
      cur_tot <- counts_mat["tot_n", k]
      if ((ref_yes * cur_tot != cur_yes * ref_tot) ||
          (ref_no  * cur_tot != cur_no  * ref_tot)) {
        has_diff_lgl <- TRUE
        break
      }
    }

    if (isTRUE(has_diff_lgl)) {
      varying_labels_chr <- c(varying_labels_chr, feat_label_1L)
    }
  }

  if (length(varying_labels_chr) == 0L) {
    "Other / unspecified feature"
  } else {
    paste(varying_labels_chr, collapse = "; ")
  }
}

#' Decode Pipe/Comma/Semicolon-Delimited Classification Codes Using a Codebook
#'
#' Handles both `Domain`/`Code`/`Label` (`b_ls[["codebook_tb"]]`) and
#' `Code_Group`/`Code`/`Label` (`vc_ls[["filtered_cb_tb"]]` / `read_vc_codebook_tb()`).
#'
#' @param vals_chr Character vector of raw code cell values.
#' @param domain_1L Target domain name (e.g., `"Intervention Type"`, `"Disorder"`, `"Population"`).
#' @param codebook_tb Codebook tibble (`Domain` or `Code_Group`, `Code`, `Label`).
#' @param labels_only_1L_lgl If `TRUE`, returns labels only (e.g., `"Psychoeducation"`).
#'   If `FALSE`, returns `"CODE (Label)"`.
#' @param skip_tokens_chr Uppercase tokens to exclude (always skips `""`, `"NA"`, `"NO"`).
#' @return Single semicolon-separated string, or `"\u2014"` when empty.
#' @export
get_vc_text_from_codes <- function(
    vals_chr,
    domain_1L,
    codebook_tb        = NULL,
    labels_only_1L_lgl = FALSE,
    skip_tokens_chr    = c("NA", "NO", "MIXED")
) {
  norm_dashes <- function(x) {
    stringr::str_replace_all(x, "[\u2010\u2011\u2012\u2013\u2014\u2015\u2212]", "-")
  }

  raw_chr <- norm_dashes(stringr::str_squish(gsub("[\r\n]+", " ", dplyr::coalesce(as.character(vals_chr), ""))))
  raw_chr <- raw_chr[nzchar(raw_chr)]
  if (length(raw_chr) == 0L) return("\u2014")

  # Split compound values such as "NA | PE" or "PE | Mixed: Brief, PE"
  toks_chr <- unlist(stringr::str_split(raw_chr, "\\s*[,;|]\\s*"))
  toks_chr <- stringr::str_squish(stringr::str_replace(toks_chr, "(?i)^mixed\\s*:\\s*", ""))
  skip_up  <- unique(c("", stringr::str_to_upper(skip_tokens_chr)))
  toks_chr <- unique(toks_chr[!(stringr::str_to_upper(toks_chr) %in% skip_up)])
  if (length(toks_chr) == 0L) return("\u2014")

  if (is.null(codebook_tb) || !is.data.frame(codebook_tb) || nrow(codebook_tb) == 0L) {
    return(paste(toks_chr, collapse = "; "))
  }

  # Match either Domain ("Intervention Type") or Code_Group ("SPT codes")
  if ("Domain" %in% names(codebook_tb)) {
    cb_dom <- dplyr::filter(codebook_tb, .data[["Domain"]] == domain_1L)
  } else if ("Code_Group" %in% names(codebook_tb)) {
    grp_pat <- switch(
      domain_1L,
      "Intervention Type" = "^SPT codes",
      "Disorder"          = "^Disorder codes",
      "Population"        = "^Population age codes",
      "Population other"  = "^Population other codes",
      "Severity"          = "^Severity codes",
      "Format A"          = "^Format A",
      "Format B"          = "^Format B",
      paste0("^", stringr::str_replace_all(domain_1L, "([.^$|()*+?{}\\[\\]\\\\])", "\\\\\\1"))
    )
    cb_dom <- dplyr::filter(codebook_tb, grepl(grp_pat, .data[["Code_Group"]], ignore.case = TRUE))
  } else {
    return(paste(toks_chr, collapse = "; "))
  }

  cb_dom <- dplyr::filter(
    cb_dom,
    !is.na(.data[["Label"]]),
    nzchar(stringr::str_squish(.data[["Label"]])),
    !grepl("Definition not found", .data[["Label"]], ignore.case = TRUE)
  )

  # Guard against Format A's "MIXED" delivery-mode text leaking into SPT lookups
  if (identical(domain_1L, "Intervention Type")) {
    cb_dom <- dplyr::filter(
      cb_dom,
      !(stringr::str_to_upper(stringr::str_squish(.data[["Code"]])) == "MIXED" &
          grepl("delivery mode", .data[["Label"]], ignore.case = TRUE))
    )
  }

  if (nrow(cb_dom) == 0L) return(paste(toks_chr, collapse = "; "))

  cb_dom <- cb_dom %>%
    dplyr::mutate(
      .cb_key = norm_dashes(stringr::str_to_upper(stringr::str_squish(as.character(.data[["Code"]])))),
      .cb_lbl = stringr::str_squish(gsub("[\r\n]+", " ", as.character(.data[["Label"]])))
    ) %>%
    dplyr::distinct(.data[[".cb_key"]], .keep_all = TRUE)

  lk <- stats::setNames(cb_dom[[".cb_lbl"]], cb_dom[[".cb_key"]])

  out_chr <- vapply(toks_chr, function(tk) {
    uk      <- stringr::str_to_upper(tk)
    uk_base <- sub("\\+$", "", uk)
    lbl     <- if (uk %in% names(lk)) {
      lk[[uk]]
    } else if (uk_base %in% names(lk)) {
      lk[[uk_base]]
    } else {
      NA_character_
    }

    if (is.na(lbl) || !nzchar(lbl)) {
      tk
    } else if (isTRUE(labels_only_1L_lgl)) {
      lbl
    } else {
      sprintf("%s (%s)", tk, lbl)
    }
  }, character(1L))

  # Deduplicate case-insensitively while preserving order
  out_chr <- out_chr[!duplicated(stringr::str_to_lower(out_chr))]
  paste(out_chr, collapse = "; ")
}

#' Extract a Character or Numeric Column With Typed Missing Fallback
#'
#' @param data_tb Data frame or tibble.
#' @param col_name_1L_chr Scalar column name to extract.
#' @param type_1L_chr Target atomic type (`"character"` or `"numeric"`).
#'
#' @return Typed vector of length `nrow(data_tb)`.
#' @export
get_vec_or_na <- function(data_tb, col_name_1L_chr, type_1L_chr = c("character", "numeric")) {
  type_1L_chr <- match.arg(type_1L_chr)
  get_vec_typed(data_tb, col_name_1L_chr, type_1L_chr)
}

#' Extract and Coerce a Column From a Data Frame With Typed Missing Fallback
#'
#' @param data_tb Data frame or tibble.
#' @param col_name_1L_chr Scalar column name to extract.
#' @param type_1L_chr Target atomic type (`"character"`, `"numeric"`,
#'   `"integer"`, or `"logical"`).
#'
#' @return Vector of length `nrow(data_tb)` coerced to `type_1L_chr`, or a
#'   typed missing/default vector when `col_name_1L_chr` is absent.
#' @export
get_vec_typed <- function(data_tb, col_name_1L_chr, type_1L_chr = c("character", "numeric", "integer", "logical")) {
  type_1L_chr <- match.arg(type_1L_chr)
  if (col_name_1L_chr %in% names(data_tb)) {
    val <- data_tb[[col_name_1L_chr]]
    return(switch(
      type_1L_chr,
      character = as.character(val),
      numeric   = suppressWarnings(as.numeric(val)),
      integer   = suppressWarnings(as.integer(val)),
      logical   = as.logical(val)
    ))
  }
  switch(
    type_1L_chr,
    character = rep(NA_character_, nrow(data_tb)),
    numeric   = rep(NA_real_, nrow(data_tb)),
    integer   = rep(NA_integer_, nrow(data_tb)),
    logical   = rep(FALSE, nrow(data_tb))
  )
}

#' Remove a Leading Time Horizon Prefix From a Result Segment
#'
#' @param text_chr Scalar result string.
#' @param horizon_chr Scalar horizon string to strip from the start.
#'
#' @return Scalar character string with `"<horizon_chr>:"` removed.
#' @export
get_without_horizon_prefix <- function(
    text_chr,
    horizon_chr
) {
  sub(
    paste0("^", horizon_chr, "\\s*:\\s*"),
    "",
    text_chr,
    ignore.case = TRUE
  )
}

#' Remove a Trailing Parenthetical Time Horizon Suffix From a Result Segment
#'
#' @param text_chr Scalar result string.
#' @param horizon_chr Scalar horizon string inside trailing parentheses.
#'
#' @return Scalar character string with `"(<horizon_chr>)"` removed.
#' @export
get_without_horizon_suffix <- function(
    text_chr,
    horizon_chr
) {
  sub(
    paste0("\\s*\\(", horizon_chr, "\\)"),
    "",
    text_chr,
    ignore.case = TRUE
  )
}
