# Extract Numeric Outcome Value for a Given Outcome Dimension

Extract Numeric Outcome Value for a Given Outcome Dimension

## Usage

``` r
get_outcome_value(
  outcome_text_chr,
  outcome_dimension_chr,
  outcome_value_patterns_ls
)
```

## Arguments

- outcome_text_chr:

  Scalar outcome text string.

- outcome_dimension_chr:

  Scalar outcome dimension key.

- outcome_value_patterns_ls:

  Named list mapping outcome dimensions to extraction regexes.

## Value

Numeric scalar outcome value (or `NA_real_`).
