# Extract Multi-Arm, Pipe-Delimited, or Ambiguous-Tie Rows for Manual Review

Extract Multi-Arm, Pipe-Delimited, or Ambiguous-Tie Rows for Manual
Review

## Usage

``` r
validate_multi_arm_and_pipe_rows(master_ci_tb)
```

## Arguments

- master_ci_tb:

  Master evaluation tibble.

## Value

Filtered tibble of rows containing `"|"`, `";"`, or `"AMBIGUOUS_TIE"`.
