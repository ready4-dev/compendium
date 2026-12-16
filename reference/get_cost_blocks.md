# Segment Result Text Into Typed Cost Sub-Blocks

Locates cost-type anchor phrases from `cost_type_patterns_ls`, resolves
overlapping anchors by longest match, and slices subsequent text up to
the next anchor or terminator pattern via
[`get_clean_cost_text()`](https://ready4-dev.github.io/compendium/reference/get_clean_cost_text.md).

## Usage

``` r
get_cost_blocks(
  text_chr,
  cost_terminator_patterns_chr,
  cost_type_patterns_ls,
  keep_unmatched_rows_lgl = TRUE
)
```

## Arguments

- text_chr:

  Scalar result text string.

- cost_terminator_patterns_chr:

  Character vector of terminator strings.

- cost_type_patterns_ls:

  Named list mapping cost types to pattern vectors.

- keep_unmatched_rows_lgl:

  Logical scalar; if `TRUE`, returns the full squished text under
  `Cost_Type = NA_character_` when no anchor matches.

## Value

Tibble with columns `Cost_Type` and `Cost_Text`.
