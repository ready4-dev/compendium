# Expand Multi-Perspective Result Blocks Into Separate Rows

Splits `source_col` into perspective-delimited segments via
[`get_perspective_blocks()`](https://ready4-dev.github.io/compendium/reference/get_perspective_blocks.md)
and unnests them into long rows.

## Usage

``` r
transform_to_expand_perspectives(
  .data,
  source_col,
  perspective_patterns_ls,
  perspective_col = "Result_Perspective"
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing result text.

- perspective_patterns_ls:

  Named list of perspective marker patterns.

- perspective_col:

  Unquoted output column name for detected perspective.

## Value

Expanded tibble with one row per perspective block.
