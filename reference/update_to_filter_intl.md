# Normalize and Deduplicate International Cost-Effectiveness Results

Harmonizes PF taxonomy, optionally normalizes perspective labels,
applies configurable perspective- and outcome-measure priority ranking,
and optionally suppresses `"Unknown"` rows when substantive estimates
exist in the same comparison group. Intervention exclusions are handled
upstream in
[`make_cohort_ce_results_ls()`](https://ready4-dev.github.io/compendium/reference/make_cohort_ce_results_ls.md).

## Usage

``` r
update_to_filter_intl(
  tb,
  qa_overrides_tb = NULL,
  normalize_perspective_1L_lgl = TRUE,
  perspective_priority_chr = c("Healthcare", "Payer", "Societal", "Provider",
    "Unspecified_Multi_Perspective"),
  outcome_priority_chr = c("QALY", "DALY"),
  dedup_order_1L_chr = c("perspective_first", "outcome_first"),
  suppress_unknown_ce_1L_lgl = TRUE,
  dedup_group_cols_chr = c("Paper_id", "Final_Intervention", "Final_Comparator",
    "Time_Horizon"),
  unknown_group_cols_chr = c("Perspective", "Outcome_Measure")
)
```

## Arguments

- tb:

  Tibble of International cohort cost-effectiveness rows (typically
  `cohort_ce_ls[["intl"]][["classified_tb"]]`).

- qa_overrides_tb:

  Optional tibble of QA overrides passed to
  [`transform_with_he_qa_overrides()`](https://ready4-dev.github.io/compendium/reference/transform_with_he_qa_overrides.md).

- normalize_perspective_1L_lgl:

  Logical scalar; if `TRUE` (default), stores original labels in
  `Perspective_Raw` and collapses labels matching `^healthcare`,
  `^payer`, or `societal` (case-insensitive) to canonical names.

- perspective_priority_chr:

  Character vector defining perspective rank order (highest to lowest
  priority, case-insensitive). Unlisted perspectives tie behind all
  listed values. Set to `NULL` or `character(0)` to disable
  perspective-rank deduplication.

- outcome_priority_chr:

  Character vector defining `Outcome_Measure` rank order (highest to
  lowest priority, case-insensitive). Unlisted values tie behind all
  listed values. Set to `NULL` or `character(0)` to disable outcome-rank
  deduplication.

- dedup_order_1L_chr:

  Character scalar specifying tie-breaking order when both
  `perspective_priority_chr` and `outcome_priority_chr` are active:
  `"perspective_first"` (default) or `"outcome_first"`.

- suppress_unknown_ce_1L_lgl:

  Logical scalar; if `TRUE` (default), drops rows whose
  `Cost_Effectiveness_Status` is `"Unknown"` (or `NA`) when at least one
  substantive row exists in the same group.

- dedup_group_cols_chr:

  Character vector of columns defining a unique comparison for
  perspective/outcome deduplication. Defaults to
  `c("Paper_id", "Final_Intervention", "Final_Comparator", "Time_Horizon")`.

- unknown_group_cols_chr:

  Character vector of additional grouping columns appended to
  `dedup_group_cols_chr` for `"Unknown"` suppression. Pass
  `character(0)` or `NULL` to suppress `"Unknown"` rows across
  perspectives and outcomes within each comparison. Defaults to
  `c("Perspective", "Outcome_Measure")`.

## Value

Normalized and filtered tibble of International results.
