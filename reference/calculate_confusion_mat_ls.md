# Calculate Reviewer Verdict vs. Auto Verdict confusion matrix counts

Calculate Reviewer Verdict vs. Auto Verdict confusion matrix counts

## Usage

``` r
calculate_confusion_mat_ls(sub_tb)
```

## Arguments

- sub_tb:

  Filtered subset of `base_tb`.

## Value

Named list with `mat` (integer matrix), `row_lvls`, `col_lvls`,
`n_total`, `n_diag`.
