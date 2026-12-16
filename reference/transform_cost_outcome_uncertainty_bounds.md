# Parse Incremental Cost and Outcome Uncertainty Bounds From Text

Extracts lower and upper confidence bounds and boundary direction
statuses for incremental costs and outcomes from free-text result
columns, coalescing into any pre-existing bound columns on `master_tb`.

## Usage

``` r
transform_cost_outcome_uncertainty_bounds(
  master_tb,
  cost_text_col_chr = NULL,
  outcome_text_col_chr = NULL,
  cost_pattern_chr = "\\b(cost|costs|incremental\\s+cost|budget|expenditure)\\b",
  outcome_pattern_chr =
    "\\b(qaly|qalys|daly|dalys|outcome|outcomes|utility|effectiveness|relapse|remission|mde|k10|psp|point|points)\\b"
)
```

## Arguments

- master_tb:

  Master evaluation tibble.

- cost_text_col_chr:

  Optional column name containing cost-specific text; defaults to
  `"Final_Result_Text"` when `NULL`.

- outcome_text_col_chr:

  Optional column name containing outcome-specific text; defaults to
  `"Final_Result_Text"` when `NULL`.

- cost_pattern_chr:

  Regex pattern identifying cost-related phrases.

- outcome_pattern_chr:

  Regex pattern identifying outcome-related phrases.

## Value

`master_tb` with populated `Cost_CI_*` and `Outcome_CI_*` columns.
