# Tag row-level EE types and mutually-exclusive keep flags per comparison

Tag row-level EE types and mutually-exclusive keep flags per comparison

## Usage

``` r
add_ee_type_cols(
  tb,
  ee_exclusive_chr = c("CUA", "CBA"),
  ee_priority_chr = c("CUA", "CBA", "CEA"),
  treat_nb_as_cba_1L_lgl = TRUE,
  inherit_dom_cua_1L_chr = c("paper", "summary_row", "none"),
  dedup_within_cba_1L_lgl = FALSE,
  cba_stat_priority_chr = c("INMB", "NMB", "BCR", "ROI"),
  utility_units_chr = c("qalys?", "dalys?", "halys?", "hlys?", "qale"),
  group_cols_chr = c("Paper_id", ".summary_row_id", "Final_Intervention",
    "Final_Comparator", "Time_Horizon", "Perspective")
)
```

## Arguments

- tb:

  Classified cohort tibble containing `Statistic_Type`,
  `Outcome_Measure`, and `Final_Result_Text`.

- ee_exclusive_chr:

  Character vector of EE types where at most one may remain per
  comparison.

- ee_priority_chr:

  Character vector ranking preferred EE types when a conflict occurs.

- treat_nb_as_cba_1L_lgl:

  Logical scalar; if `TRUE`, maps `INMB`/`NMB` (`"NB"`) to `"CBA"`.

- inherit_dom_cua_1L_chr:

  Scope for unlabeled `Dominant`/`Dominated` ICER inheritance
  (`"paper"`, `"summary_row"`, or `"none"`).

- dedup_within_cba_1L_lgl:

  Logical scalar; if `TRUE`, keeps only the top `cba_stat_priority_chr`
  metric among retained CBA/NB rows.

- cba_stat_priority_chr:

  Character vector ranking `INMB`/`NMB`/`BCR`/`ROI` when
  `dedup_within_cba_1L_lgl = TRUE`.

- utility_units_chr:

  Character vector of utility outcome unit regex tokens treated as
  `CUA`.

- group_cols_chr:

  Character vector of comparison-identity columns used to form grouping
  keys.

## Value

Tibble `tb` with `EE_Type_Detail`, `EE_Type`, `.inherited_cua`, and
`.keep_ee_lgl` added.
