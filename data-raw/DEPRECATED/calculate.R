
#' Calculate comparable time horizon in years for hierarchy ranking
#' @param horizon_chr Character vector of time horizon labels.
#' @return Numeric vector in years (`Inf` for lifetime, `-Inf` for missing/unparseable).
calculate_horizon_yrs_dbl <- function(horizon_chr) {
  z <- tolower(stringr::str_squish(dplyr::coalesce(as.character(horizon_chr), "")))
  out_dbl <- rep(-Inf, length(z))

  is_life <- grepl("\\blife[- ]?time\\b|\\buntil\\s+death\\b|\\bwhole\\s+life\\b", z)
  out_dbl[is_life] <- Inf

  idx_num <- which(!is_life & nzchar(z) & !grepl("^(not\\s+stated|not\\s+reported|nr|na|unclear|unspecified|—)$", z))
  for (i in idx_num) {
    s <- z[i]
    # Extract all numbers (handles ranges like "1-5 years" by taking max horizon)
    nums <- suppressWarnings(as.numeric(unlist(regmatches(s, gregexpr("\\d+(?:\\.\\d+)?", s)))))
    nums <- nums[!is.na(nums)]
    if (length(nums) == 0L) next
    val <- max(nums)

    mult <- dplyr::case_when(
      grepl("\\byear|\\byrs?\\b", s)  ~ 1,
      grepl("\\bmonth|\\bmths?\\b|\\bmos?\\b", s) ~ 1 / 12,
      grepl("\\bweek|\\bwks?\\b", s)  ~ 1 / 52,
      grepl("\\bday|\\bdays\\b", s)   ~ 1 / 365.25,
      TRUE                            ~ NA_real_
    )
    if (!is.na(mult)) out_dbl[i] <- val * mult
  }
  out_dbl
}


