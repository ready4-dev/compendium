# Apply Section A Dominant and Dominated Classification Rules

Classifies evaluations with explicit dominant or dominated status or
unambiguous quadrant dominance.

## Usage

``` r
make_sec_a_ce_chr(
  work_tb,
  t_low_aud_1L_dbl = 64000,
  t_high_aud_1L_dbl = 96000,
  prob_cut_1L_dbl = 0.6,
  intl_gt_high_not_ce_1L_lgl = intl_gt_high_not_ce_1L_lgl
)
```

## Arguments

- work_tb:

  Tibble of harmonised cost-effectiveness rows prepared for sequential
  rule classification.

- t_low_aud_1L_dbl:

  Numeric scalar lower willingness-to-pay threshold in AUD (e.g., 28,000
  AUD/QALY).

- t_high_aud_1L_dbl:

  Numeric scalar upper willingness-to-pay threshold in AUD (e.g., 50,000
  AUD/QALY).

- prob_cut_1L_dbl:

  Numeric scalar probability threshold used to classify probabilistic
  cost-effectiveness.

- intl_gt_high_not_ce_1L_lgl:

  Logical - classify all international results as not cost-effective
  when point estimate exceeds `t_high_aud_1L_dbl` (regardless of
  uncertainty bounds).

## Value

Character vector of Section A classifications (`NA` where deferred to
later sections).
