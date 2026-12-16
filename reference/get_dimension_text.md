# Extract Clause Text for a Specific Dimension From Multi-Dimension Results

Extract Clause Text for a Specific Dimension From Multi-Dimension
Results

## Usage

``` r
get_dimension_text(
  statistic_text_chr,
  dimension_chr,
  detected_dimensions_chr,
  dimension_separator_patterns_chr = c("\\s+and\\s+", "\\s*&\\s*",
    "\\s*;\\s*"),
  result_dimension_patterns_ls,
  result_status_patterns_ls = NULL
)
```

## Arguments

- statistic_text_chr:

  Scalar statistic text string.

- dimension_chr:

  Scalar dimension name to isolate.

- detected_dimensions_chr:

  Semicolon-separated string of detected dimensions.

- dimension_separator_patterns_chr:

  Character vector of clause-splitting regex patterns.

- result_dimension_patterns_ls:

  Named list of dimension patterns.

- result_status_patterns_ls:

  Optional named list of qualitative status regex patterns appended when
  shared across clauses.

## Value

Scalar character string containing the isolated dimension clause with
any leading colon prefix preserved via
[`add_prefix_text()`](https://ready4-dev.github.io/compendium/reference/add_prefix_text.md).
