# Make standardised, standalone-safe reviewer DataTable with JSON tooltips, badges & modal previews

Make standardised, standalone-safe reviewer DataTable with JSON
tooltips, badges & modal previews

## Usage

``` r
make_reviewer_dt(
  df,
  element_id_1L_chr,
  tips_ls = NULL,
  hide_cols_chr = c("Record_Tier_Key", "N_Dropped_Tier0_int", "N_Dropped_Tier1_int",
    "N_Dropped_Tier2_int"),
  badge_cols_chr = c("Priority", "Index Flag", "Review Status", "Sheet Check",
    "Selection Action", "Change Type", "Flag Source"),
  truncate_cols_chr = c("Original Summary Cell",
    "Comparison (Intervention vs. Comparator)", "Intervention", "Comparator",
    "Dropped / Flagged Comparator", "Kept Comparison for This Intervention",
    "Why Flagged / Rule Basis", "What We Noticed", "Suggested Action",
    "Extracted Result", "Plain Explanation"),
  max_chars_1L_int = 130L,
  page_len_1L_int = 25L,
  export_prefix_1L_chr = "validation_table",
  default_tier_1L_chr = NULL,
  tier_col_1L_chr = "Record_Tier_Key",
  empty_msg_1L_chr = "No rows flagged in this view."
)
```

## Arguments

- df:

  Tibble or data frame to display.

- element_id_1L_chr:

  Unique DOM `elementId` for reliable JS/filter targeting.

- tips_ls:

  Named tooltip list from
  [`make_header_tips_ls()`](https://ready4-dev.github.io/compendium/reference/make_header_tips_ls.md).

- hide_cols_chr:

  Columns to keep searchable for JS filtering but hidden from display.

- badge_cols_chr:

  Columns rendered as colour-coded status pills.

- truncate_cols_chr:

  Columns truncated visually with a `'Full text'` modal button (full
  text preserved for search/export).

- max_chars_1L_int:

  Maximum characters shown inline for truncated columns.

- page_len_1L_int:

  Default rows per page.

- export_prefix_1L_chr:

  Base filename for Copy/CSV/Excel exports.

- default_tier_1L_chr:

  Optional initial tier filter (`"interv"`, `"primary"`, `"priority"`,
  `"all"`).

- tier_col_1L_chr:

  Hidden tier-key column name.

- empty_msg_1L_chr:

  Plain-English message shown when `df` has 0 rows.

## Value

[`htmltools::tagList`](https://rstudio.github.io/htmltools/reference/tagList.html)
containing embedded JSON tooltips and the
[`DT::datatable`](https://rdrr.io/pkg/DT/man/datatable.html) widget (or
empty notice).
