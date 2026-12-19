# Track row attrition from visual_compare_tb to classified_tb (Report 1)

Track row attrition from visual_compare_tb to classified_tb (Report 1)

## Usage

``` r
make_stage_attrition_tb(cohort_ce_ls, cohort_1L_chr)
```

## Arguments

- cohort_ce_ls:

  Output from make_cohort_ce_results_ls().

- cohort_1L_chr:

  Display label ("Australia" or "International").

## Value

Tibble of Paper_id row counts before/after collapse.
