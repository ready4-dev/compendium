# Split Trailing Secondary Statistic Blocks Off Primary Result Text

Split Trailing Secondary Statistic Blocks Off Primary Result Text

## Usage

``` r
transform_to_extract_trailing_text(
  .data,
  source_col,
  trailing_text_col = "CE_Trailing_Text",
  section_patterns_chr = c("Incremental NMB:", "ICER - ", "ICER:", "ROI:", "INMB")
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing result text.

- trailing_text_col:

  Output column name for detached trailing text.

- section_patterns_chr:

  Fixed header strings marking secondary blocks.

## Value

`.data` with trailing text moved to `trailing_text_col`.
