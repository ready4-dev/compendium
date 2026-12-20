# Get original summary cell extracts and source Author_Year from a cohort list or visual_compare_tb

Get original summary cell extracts and source Author_Year from a cohort
list or visual_compare_tb

## Usage

``` r
get_source_context_tb(cohort_or_vc_obj, raw_sum_col_1L_chr = "Raw_Sum_CE_2024")
```

## Arguments

- cohort_or_vc_obj:

  Cohort results list containing `pipe_ls$visual_compare_tb`, or a bare
  `visual_compare_tb` data frame.

- raw_sum_col_1L_chr:

  Preferred raw summary text column name (auto-falls back to first
  `^Raw_Sum_CE` column if absent).

## Value

Tibble keyed by character `(Paper_id, .summary_row_id)`.
