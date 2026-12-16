# Select Summary vs. Extended Cost-Effectiveness Values Per Evaluation Slice

Applies `default_source_chr` and slice-specific `source_overrides_tb`
rules to choose between summary and extended cost-effectiveness point
estimates, statuses, confidence intervals, and result text.

## Usage

``` r
transform_to_chosen_ce_source(
  master_tb,
  ce_comparison_tb,
  default_source_chr = "summary",
  source_overrides_tb = NULL
)
```

## Arguments

- master_tb:

  Master evaluation tibble.

- ce_comparison_tb:

  Comparison tibble pairing summary and extended CE slices; if `NULL` or
  empty, retains summary values.

- default_source_chr:

  Default source (`"summary"` or `"extended"`).

- source_overrides_tb:

  Optional override tibble specifying `Paper_id`, optional slice keys
  (`Perspective`, `Time_Horizon`, `Final_Intervention`,
  `Final_Comparator`), and `Chosen_Source`.

## Value

`master_tb` updated with chosen CE values and provenance columns
(`Active_CE_Source`, `Source_Comparison_Status`, `CE_Source_Used`).
