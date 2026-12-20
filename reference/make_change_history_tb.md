# Make unified change-history audit table by diffing current vs. prior locked classified_tb

Make unified change-history audit table by diffing current vs. prior
locked classified_tb

## Usage

``` r
make_change_history_tb(
  curr_tb,
  author_year_tb,
  prev_obj = NULL,
  extra_changes_tb = NULL,
  gt_high_not_ce_1L_lgl = FALSE,
  t_low_1L = 64000,
  t_high_1L = 96000,
  prob_cut_1L = 0.6,
  currency_sym_1L_chr = paste0("A", intToUtf8(36L)),
  roi_judgement_lbl_1L_chr = "ROI > 1 (Judgement call)",
  verdict_short_map_chr = c(`read paper and make judgement call` =
    "ROI > 1 (Judgement call)")
)
```

## Arguments

- curr_tb:

  Current locked `classified_tb`.

- author_year_tb:

  One-row-per-study Author / Year lookup.

- prev_obj:

  Optional prior baseline list (containing `classified_tb`) or tibble.

- extra_changes_tb:

  Optional project-supplied manual change log tibble.

- gt_high_not_ce_1L_lgl:

  Logical; passed to
  [`add_official_ce_qa_tb()`](https://ready4-dev.github.io/compendium/reference/add_official_ce_qa_tb.md).

- t_low_1L:

  Lower WTP threshold.

- t_high_1L:

  Upper WTP threshold.

- prob_cut_1L:

  Minimum CE probability cut-off.

- currency_sym_1L_chr:

  Currency display symbol.

- roi_judgement_lbl_1L_chr:

  Verdict string for ROI/BCR \> 1 without CI/probability.

- verdict_short_map_chr:

  Optional short verdict map.

## Value

Plain-English change log tibble covering both recovered rows and verdict
realignments.
