# Parse Numeric Values, Statuses, and Scale Multipliers From CI Bound Strings

Parse Numeric Values, Statuses, and Scale Multipliers From CI Bound
Strings

## Usage

``` r
transform_to_extract_ci_values(
  .data,
  lower_text_col = "CI_Lower_Text",
  upper_text_col = "CI_Upper_Text"
)
```

## Arguments

- .data:

  Data frame or tibble.

- lower_text_col:

  Unquoted column name containing lower bound text.

- upper_text_col:

  Unquoted column name containing upper bound text.

## Value

`.data` with `CI_Lower_*` and `CI_Upper_*` status, value, and scale
columns added.
