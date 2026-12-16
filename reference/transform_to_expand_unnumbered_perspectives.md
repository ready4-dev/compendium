# Expand Unnumbered Rows Containing Inline Perspective Labels

Splits unnumbered rows (`is.na(.data[[item_nbr_col]])`) across inline
perspective headers via
[`get_perspective_blocks()`](https://ready4-dev.github.io/compendium/reference/get_perspective_blocks.md),
leaving already numbered rows untouched.

## Usage

``` r
transform_to_expand_unnumbered_perspectives(
  .data,
  source_col,
  variants_ls,
  perspective_col = "Perspective",
  perspective_text_col = NULL,
  item_nbr_col = "CE_Item_Nbr"
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing result text.

- variants_ls:

  Named list of perspective label patterns.

- perspective_col:

  Output column name for detected perspective.

- perspective_text_col:

  Optional output column name for perspective-sliced text; when `NULL`,
  overwrites `source_col`.

- item_nbr_col:

  Column name identifying numbered items (default `"CE_Item_Nbr"`).

## Value

Combined tibble of numbered rows and expanded unnumbered rows.
