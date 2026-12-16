# Expand Multi-Horizon Temporal Result Segments Into Separate Rows

Extracts horizon-specific text segments via
[`transform_to_extract_temporal_results()`](https://ready4-dev.github.io/compendium/reference/transform_to_extract_temporal_results.md)
and cleans trailing delimiters with
[`get_clean_temporal_segment()`](https://ready4-dev.github.io/compendium/reference/get_clean_temporal_segment.md).

## Usage

``` r
transform_to_expand_temporal_results(
  .data,
  source_col,
  horizon_patterns_ls,
  horizon_col = "Time_Horizon",
  expanded_text_col = "Expanded_Dimension_Text"
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing temporal result text.

- horizon_patterns_ls:

  Named list of canonical time-horizon regex patterns.

- horizon_col:

  Output column name for normalized time horizon.

- expanded_text_col:

  Output column name for cleaned segment text.

## Value

Expanded tibble with one row per time horizon.
