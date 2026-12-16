# Extract Incremental Cost Blocks and Numeric Values From Free Text

Parses cost segments via
[`get_cost_blocks()`](https://ready4-dev.github.io/compendium/reference/get_cost_blocks.md)
and
[`get_cost_details()`](https://ready4-dev.github.io/compendium/reference/get_cost_details.md),
filtering out cost-per-outcome ratio strings via
[`validate_is_cost_ratio()`](https://ready4-dev.github.io/compendium/reference/validate_is_cost_ratio.md).

## Usage

``` r
transform_to_extract_costs(
  .data,
  source_col,
  cost_type_patterns_ls,
  cost_terminator_patterns_chr,
  cost_direction_patterns_ls,
  scale_multipliers_dbl
)
```

## Arguments

- .data:

  Data frame or tibble.

- source_col:

  Unquoted column name containing cost text.

- cost_type_patterns_ls:

  Named list of cost type regex patterns.

- cost_terminator_patterns_chr:

  Regex patterns terminating cost spans.

- cost_direction_patterns_ls:

  Named list of cost direction patterns.

- scale_multipliers_dbl:

  Named numeric vector of unit scale multipliers.

## Value

Expanded tibble of extracted cost blocks and parsed values.
