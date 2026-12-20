# Add automated CE verdict QA and plain-English reviewer explanations (fully parameterised)

Add automated CE verdict QA and plain-English reviewer explanations
(fully parameterised)

## Usage

``` r
add_official_ce_qa_tb(
  tb,
  gt_high_not_ce_1L_lgl = FALSE,
  t_low_1L = 64000,
  t_high_1L = 96000,
  prob_cut_1L = 0.6,
  currency_sym_1L_chr = paste0("A", intToUtf8(36L)),
  roi_judgement_lbl_1L_chr = "ROI > 1 (Judgement call)"
)
```

## Arguments

- tb:

  Cohort tibble containing result text, parsed numeric, CI, and
  probability fields.

- gt_high_not_ce_1L_lgl:

  Logical; when `TRUE`, scores point estimates above `t_high_1L` as
  `Not CE` regardless of CI/probability (Table D Note 1).

- t_low_1L:

  Lower WTP threshold (default `64000`).

- t_high_1L:

  Upper WTP threshold (default `96000`).

- prob_cut_1L:

  Minimum CE probability threshold (default `0.60`).

- currency_sym_1L_chr:

  Currency prefix used in plain-English explanations (default `"A$"`).

- roi_judgement_lbl_1L_chr:

  Verdict string assigned to ROI/BCR \> 1 without CI/probability.

## Value

`tb` with `CE_Algo_Fixed`, `CE_Why_Flagged`, `CE_Review_Status`,
`Range_In_CI_lgl`, `Prob_Missed_lgl`.
