#' Make HTML 3-tier Record-Set filter bar with live row count and Reset button
#' @param wrap_id_1L_chr `elementId` of the target `DT` widget.
#' @param n_primary_1L_int Count of rows in 1-per-comparison view.
#' @param n_priority_1L_int Count of rows in Priority view.
#' @param n_all_1L_int Total row count.
#' @param default_tier_1L_chr One of `"primary"`, `"priority"`, or `"all"`.
#' @return `knitr::asis_output` HTML block.
make_record_filter_bar_html <- function(wrap_id_1L_chr,
                                        n_primary_1L_int,
                                        n_priority_1L_int,
                                        n_all_1L_int,
                                        default_tier_1L_chr = "primary") {
  cls <- function(k) if (identical(default_tier_1L_chr, k)) "qf-btn qf-tier qf-active" else "qf-btn qf-tier"
  html_1L <- sprintf(
    paste0(
      "<div class='qf-bar qf-tier-bar' data-dt='%s'>",
      "<span class='qf-lbl'>Record set:</span>",
      "<button type='button' class='%s' onclick=\"filterByClass('%s','tier-col','T1_PRIMARY',this);\" ",
      "title='1 record per comparison (longest horizon, Healthcare > Payer > Societal, CUA > CBA > ROI > CEA, QALYs > DALYs > other)'>",
      "1 per Comparison (%s) — Default</button>",
      "<button type='button' class='%s' onclick=\"filterByClass('%s','tier-col','T2_PRIORITY',this);\" ",
      "title='Drops INMB/CBA rows where an ICER exists for the same comparison, horizon, perspective, EE type &amp; outcome'>",
      "Priority: ICER over INMB/CBA (%s)</button>",
      "<button type='button' class='%s' onclick=\"filterByClass('%s','tier-col','',this);\" ",
      "title='Show every extracted comparison record'>",
      "All Records (%s)</button>",
      "<button type='button' class='qf-reset' onclick=\"resetTableFilters('%s','%s');\">Reset filters</button>",
      "</div>"
    ),
    wrap_id_1L_chr,
    cls("primary"),  wrap_id_1L_chr, format(n_primary_1L_int,  big.mark = ","),
    cls("priority"), wrap_id_1L_chr, format(n_priority_1L_int, big.mark = ","),
    cls("all"),      wrap_id_1L_chr, format(n_all_1L_int,      big.mark = ","),
    wrap_id_1L_chr,  default_tier_1L_chr
  )
  knitr::asis_output(html_1L)
}
