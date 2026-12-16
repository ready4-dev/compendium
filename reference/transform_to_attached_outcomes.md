# Attach Unambiguous Incremental Outcomes to Evaluation Units

Attaches `Incremental_Outcome` from `outcome_final_tb` onto
`evaluation_unit_tb` when `(Paper_id, Outcome_Dimension)` maps to a
single distinct numeric value and shares a single comparison and time
horizon.

## Usage

``` r
transform_to_attached_outcomes(
  evaluation_unit_tb,
  outcome_final_tb,
  outcome_unit_cols_chr = c("Final_Intervention", "Final_Comparator", "Time_Horizon")
)
```

## Arguments

- evaluation_unit_tb:

  Evaluation unit tibble.

- outcome_final_tb:

  Parsed outcome tibble with `Paper_id`, `Outcome_Dimension`, and
  `Outcome_Value`.

- outcome_unit_cols_chr:

  Columns defining a distinct outcome unit within
  `(Paper_id, Outcome_Measure)`.

## Value

`evaluation_unit_tb` with attached `Incremental_Outcome`.
