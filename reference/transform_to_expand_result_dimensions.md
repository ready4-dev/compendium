# Expand Semicolon-Delimited Outcome Dimensions Into Separate Rows

Expand Semicolon-Delimited Outcome Dimensions Into Separate Rows

## Usage

``` r
transform_to_expand_result_dimensions(
  .data,
  source_col = Detected_Result_Dimensions,
  output_col = "Result_Dimension"
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing semicolon-separated dimension codes
  (default `Detected_Result_Dimensions`).

- output_col:

  Output column name for individual dimension codes.

## Value

Expanded tibble with one row per outcome dimension.
