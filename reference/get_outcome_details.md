# Extract Parsed Outcome Value Tibble for a Specific Outcome Dimension

Extract Parsed Outcome Value Tibble for a Specific Outcome Dimension

## Usage

``` r
get_outcome_details(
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

  Named list of dimension-specific value extraction regexes passed to
  [`get_outcome_value()`](https://ready4-dev.github.io/compendium/reference/get_outcome_value.md).

## Value

One-row tibble with numeric column `Outcome_Value`.
