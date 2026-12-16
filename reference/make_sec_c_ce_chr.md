# Apply Section C Non-Inferiority and Cost-Minimisation Rules

Classifies evaluations demonstrating equivalent clinical effectiveness
alongside directional cost differences.

## Usage

``` r
make_sec_c_ce_chr(work_tb)
```

## Arguments

- work_tb:

  Tibble of harmonised cost-effectiveness rows prepared for sequential
  rule classification.

## Value

Character vector of Section C classifications (`NA` where deferred).
