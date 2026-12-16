# Run International Cohort QA Audit

Reconciles raw international summary counts against cleaned and
classified pipeline outputs.

## Usage

``` r
make_intl_qa_audit_ls(
  intl_summary_tb,
  pipe_intl_ls,
  clean_intl_tb,
  classified_intl_tb
)
```

## Arguments

- intl_summary_tb:

  Tibble summarising international comparison counts by category.

- pipe_intl_ls:

  Named list of intermediate international pipeline objects.

- clean_intl_tb:

  Tibble of cleaned international comparison records prior to
  classification.

- classified_intl_tb:

  Tibble of classified international cost-effectiveness comparisons.

## Value

Named list of international QA audit tables and discrepancy checks.
