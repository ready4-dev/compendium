# Apply Section B Threshold-Free Classification Rules

Classifies evaluations where directional cost and outcome evidence
determines cost-effectiveness without a WTP threshold.

## Usage

``` r
make_sec_b_ce_chr(work_tb)
```

## Arguments

- work_tb:

  Tibble of harmonised cost-effectiveness rows prepared for sequential
  rule classification.

## Value

Character vector of Section B classifications (`NA` where deferred).
