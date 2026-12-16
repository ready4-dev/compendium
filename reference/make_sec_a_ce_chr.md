# Apply Section A Dominant and Dominated Classification Rules

Classifies evaluations with explicit dominant or dominated status or
unambiguous quadrant dominance.

## Usage

``` r
make_sec_a_ce_chr(
  work_tb,
  t_low_aud_1L_dbl = 64000,
  t_high_aud_1L_dbl = 96000,
  prob_cut_1L_dbl = 0.6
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

## Value

Character vector of Section A classifications (`NA` where deferred to
later sections).
