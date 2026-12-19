# Run objective data & extraction QA checks for Report 2

Ignores CE_Needs_Escalation_lgl == TRUE as a contradiction.

## Usage

``` r
make_data_qa_flags_tb(cohort_ce_ls, cohort_1L_chr, aus_class_tb = NULL)
```

## Arguments

- cohort_ce_ls:

  Output from make_cohort_ce_results_ls().

- cohort_1L_chr:

  "Australia" or "International".

- aus_class_tb:

  Optional ingested_ls\$aus_classifications_tb (Australia only).

## Value

Tidy one-row-per-issue tibble.
