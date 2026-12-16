# Extract Time-Horizon-Specific Result Substrings Into a List-Column

Extract Time-Horizon-Specific Result Substrings Into a List-Column

## Usage

``` r
transform_to_extract_temporal_results(
  .data,
  source_col,
  horizon_patterns_ls,
  output_col = "Temporal_Results"
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing result text.

- horizon_patterns_ls:

  Named list of canonical time-horizon regex patterns.

- output_col:

  Output list-column name (default `"Temporal_Results"`).

## Value

`.data` with list-column `output_col` populated via
[`get_temporal_results()`](https://ready4-dev.github.io/compendium/reference/get_temporal_results.md).
