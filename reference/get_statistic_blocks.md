# Segment Result Text Into Typed Statistic Blocks

Locates statistic-type anchor phrases from `statistic_patterns_ls`,
resolves overlapping anchors by longest match, and slices subsequent
text up to the next anchor.

## Usage

``` r
get_statistic_blocks(
  text_chr,
  statistic_patterns_ls,
  keep_unmatched_rows_lgl = TRUE
)
```

## Arguments

- text_chr:

  Scalar result string.

- statistic_patterns_ls:

  Named list mapping statistic types to fixed substring patterns.

- keep_unmatched_rows_lgl:

  Logical scalar; if `TRUE`, returns the full squished text with missing
  `Statistic_Type` and `Statistic_Context` when no anchor matches.

## Value

Tibble with columns `Statistic_Type`, `Statistic_Context`, and
`Statistic_Text`.
