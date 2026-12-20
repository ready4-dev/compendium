# Apply Section D Willingness-to-Pay Threshold Classification Rules

Applies lower, upper, and reference AUD willingness-to-pay thresholds
and probabilistic cutoffs to remaining rows.

## Usage

``` r
make_sec_d_ce_chr(
  work_tb,
  base_class_chr,
  t_low_aud_1L_dbl = 64000,
  t_high_aud_1L_dbl = 96000,
  wtp_aud_1L_dbl = 96000,
  prob_cut_1L_dbl = 0.6,
  intl_gt_high_not_ce_1L_lgl = TRUE
)
```

## Arguments

- work_tb:

  Tibble of harmonised cost-effectiveness rows prepared for sequential
  rule classification.

- base_class_chr:

  Character vector of baseline cost-effectiveness classifications from
  Sections A-C.

- t_low_aud_1L_dbl:

  Numeric scalar lower willingness-to-pay threshold in AUD (e.g., 28,000
  AUD/QALY).

- t_high_aud_1L_dbl:

  Numeric scalar upper willingness-to-pay threshold in AUD (e.g., 50,000
  AUD/QALY).

- wtp_aud_1L_dbl:

  Numeric scalar reference willingness-to-pay threshold in AUD used for
  net monetary benefit evaluation.

- prob_cut_1L_dbl:

  Numeric scalar probability threshold used to classify probabilistic
  cost-effectiveness.

- intl_gt_high_not_ce_1L_lgl:

  Logical - classify all international results as not cost-effective
  when point estimate exceeds `t_high_aud_1L_dbl` (regardless of
  uncertainty bounds).

## Value

Character vector of completed cost-effectiveness classifications.
