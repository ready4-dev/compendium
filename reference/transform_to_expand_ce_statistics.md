# Expand Multi-Statistic Cost-Effectiveness Text Blocks Into Long Rows

Splits result strings into labeled statistic blocks (`ICER`, `INMB`,
`ROI`, `BCR`, etc.) via
[`get_statistic_blocks()`](https://ready4-dev.github.io/compendium/reference/get_statistic_blocks.md)
and unnests them into rows.

## Usage

``` r
transform_to_expand_ce_statistics(
  .data,
  source_col,
  statistic_patterns_ls,
  statistic_col = "Statistic_Type",
  statistic_text_col = "Statistic_Text",
  original_text_col = NULL,
  keep_unmatched_rows_lgl = TRUE
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing result text.

- statistic_patterns_ls:

  Named list of statistic header patterns.

- statistic_col:

  Output column name for detected statistic type.

- statistic_text_col:

  Output column name for statistic-specific text.

- original_text_col:

  Optional output column name preserving pre-split text.

- keep_unmatched_rows_lgl:

  Logical scalar; if `TRUE`, retains rows with no matched statistic
  headers.

## Value

Expanded tibble with one row per statistic block.
