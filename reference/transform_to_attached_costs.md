# Attach Sequence-Linked and Guarded Paper-Level Costs to Evaluation Units

Attaches `Incremental_Cost`, `Incremental_Cost_Type`, and
`Cost_Attachment_Method` onto `evaluation_unit_tb` using exact 1:1
`(Paper_id, Comparison_Intervention_Label, Comparison_Comparator_Label)`
matches first, followed by guarded paper-level defaults when a paper has
a single distinct evaluation unit across `cost_unit_cols_chr`.

## Usage

``` r
transform_to_attached_costs(
  evaluation_unit_tb,
  cost_sequence_attached_tb,
  cost_selection_default_tb,
  cost_unit_cols_chr = c("Final_Intervention", "Final_Comparator", "Perspective",
    "Time_Horizon")
)
```

## Arguments

- evaluation_unit_tb:

  Evaluation unit tibble.

- cost_sequence_attached_tb:

  Sequence-linked cost tibble.

- cost_selection_default_tb:

  Paper-level default cost tibble.

- cost_unit_cols_chr:

  Columns defining a distinct cost unit within a paper.

## Value

`evaluation_unit_tb` with attached incremental cost columns.
