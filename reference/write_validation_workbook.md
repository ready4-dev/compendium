# Export Reports 1-3 as a reviewer-ready Excel action log

Export Reports 1-3 as a reviewer-ready Excel action log

## Usage

``` r
write_validation_workbook(
  out_xlsx_1L_chr,
  lineage_tb = NULL,
  attrition_tb = NULL,
  qa_flags_tb = NULL,
  contradictions_tb = NULL,
  policy_grid_ls = NULL
)
```

## Arguments

- out_xlsx_1L_chr:

  Destination .xlsx path.

- lineage_tb:

  Output of make_input_lineage_diff_tb() (optional).

- attrition_tb:

  Combined make_stage_attrition_tb() output.

- qa_flags_tb:

  Combined make_data_qa_flags_tb() output.

- contradictions_tb:

  Combined make_algo_reviewer_diff_tb() output.

- policy_grid_ls:

  Output of make_policy_grid_ls().

## Value

Invisibly returns out_xlsx_1L_chr.
