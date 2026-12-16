# Flag Rows Where Cost Text Indicates Savings but Numeric Cost Is Positive

Identifies potential sign inversions where source text describes cost
savings (`"cost saving"`, `"net saving"`, `"savings"`) yet
`Incremental_Cost` is strictly greater than zero, or where Stage 2 QA
flagged `"COST_MASTER_EXT_DISAGREE"`.

## Usage

``` r
validate_cost_direction_signs(master_ci_tb)
```

## Arguments

- master_ci_tb:

  Master evaluation tibble with `Incremental_Cost` and QA columns.

## Value

Filtered tibble of candidate sign-discrepancy rows.
