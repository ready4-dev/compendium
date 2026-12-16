# Classify Result Text Into Qualitative or Numeric Status Categories

Classify Result Text Into Qualitative or Numeric Status Categories

## Usage

``` r
transform_to_extract_result_status(
  .data,
  source_col,
  output_col = "Result_Status",
  result_status_patterns_ls = list(Dominated = c("dominated"), Dominant = c("dominant"),
    Similar = c("no significant difference", "no significant differences",
    "non-inferior", "noninferior", "equivalent", "equivalence")),
  numeric_patterns_chr = c("\\$\\s*[0-9]", "[-−]?[0-9]+(?:\\.[0-9]+)?")
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing result text.

- output_col:

  Output column name (default `"Result_Status"`).

- result_status_patterns_ls:

  Named list of qualitative status patterns (`Dominated`, `Dominant`,
  `Similar`).

- numeric_patterns_chr:

  Regex patterns identifying numeric point estimates.

## Value

`.data` with `output_col` populated via
[`get_result_status()`](https://ready4-dev.github.io/compendium/reference/get_result_status.md).
