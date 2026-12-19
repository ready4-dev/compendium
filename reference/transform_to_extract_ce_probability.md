# Extract CE probability and WTP threshold columns from a text column

Applies
[`get_ce_probability()`](https://ready4-dev.github.io/compendium/reference/get_ce_probability.md)
across `source_col` and appends (or overwrites) numeric columns storing
the parsed probability of cost-effectiveness and its associated
willingness-to-pay threshold.

## Usage

``` r
transform_to_extract_ce_probability(
  .data,
  source_col,
  prob_col = "CE_Probability",
  wtp_col = "CE_Prob_WTP",
  as_proportion_lgl = TRUE
)
```

## Arguments

- .data:

  A data frame or tibble.

- source_col:

  Unquoted column name containing free-text cost-effectiveness strings
  to parse.

- prob_col:

  Single character string naming the output probability column. Defaults
  to `"CE_Probability"`.

- wtp_col:

  Single character string naming the output WTP threshold column.
  Defaults to `"CE_Prob_WTP"`.

- as_proportion_lgl:

  Logical scalar. If `TRUE` (default), stores probabilities as
  proportions in `[0, 1]`; if `FALSE`, multiplies by `100` to store
  percentages in `[0, 100]`.

## Value

`.data` with the numeric columns named by `prob_col` and `wtp_col` added
or updated.
