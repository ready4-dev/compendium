# Classify Cost-Effectiveness Evaluation Rows Using Multi-Section Decision Rules

Evaluates willingness-to-pay thresholds, dominance/inferiority statuses,
confidence intervals, probabilities of cost-effectiveness, and
natural-unit outcomes across decision sections A–D
([`make_sec_a_ce_chr()`](https://ready4-dev.github.io/compendium/reference/make_sec_a_ce_chr.md)
through
[`make_sec_d_ce_chr()`](https://ready4-dev.github.io/compendium/reference/make_sec_d_ce_chr.md))
and flags rows requiring manual escalation.

## Usage

``` r
add_ce_classifications(
  data_tb,
  t_low_aud_1L_dbl = 64000,
  t_high_aud_1L_dbl = 96000,
  wtp_aud_1L_dbl = 96000,
  prob_cut_1L_dbl = 0.6,
  intl_gt_high_not_ce_1L_lgl = TRUE
)
```

## Arguments

- data_tb:

  Data frame or tibble of economic evaluation slices.

- t_low_aud_1L_dbl:

  Lower willingness-to-pay threshold in AUD (default `64000`).

- t_high_aud_1L_dbl:

  Upper willingness-to-pay threshold in AUD (default `96000`).

- wtp_aud_1L_dbl:

  Primary willingness-to-pay threshold in AUD used for net monetary
  benefit and international checks (default `96000`).

- prob_cut_1L_dbl:

  Minimum probability threshold for cost-effectiveness classification
  (default `0.60`).

- intl_gt_high_not_ce_1L_lgl:

  Logical - classify all international results as not cost-effective
  when point estimate exceeds `t_high_aud_1L_dbl` (regardless of
  uncertainty bounds).

## Value

`data_tb` with `CE_Classification` and `CE_Needs_Escalation_lgl` columns
appended.
