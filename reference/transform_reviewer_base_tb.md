# Transform tagged cohort tibble into a unified 1:1 reviewer base tibble

Transform tagged cohort tibble into a unified 1:1 reviewer base tibble

## Usage

``` r
transform_reviewer_base_tb(
  tagged_tb,
  src_ctx_tb,
  author_year_tb,
  conv_ls,
  gt_high_not_ce_1L_lgl = FALSE,
  t_low_1L = 64000,
  t_high_1L = 96000,
  prob_cut_1L = 0.6,
  currency_sym_1L_chr = paste0("A", intToUtf8(36L)),
  roi_judgement_lbl_1L_chr = "ROI > 1 (Judgement call)",
  verdict_short_map_chr = c(`read paper and make judgement call` =
    "ROI > 1 (Judgement call)"),
  persp_priority_chr = c("Societal", "Healthcare", "Payer"),
  exclude_arm_fn = calculate_med_only_arm_lgl,
  exclude_reason_1L_chr = "Excluded: medication-only intervention (out of scope)",
  prio_tb = NULL
)
```

## Arguments

- tagged_tb:

  Classified cohort tibble (strict 1:1 row mapping preserved).

- src_ctx_tb:

  Output from
  [`get_source_context_tb()`](https://ready4-dev.github.io/compendium/reference/get_source_context_tb.md).

- author_year_tb:

  Output from
  [`get_study_author_year_tb()`](https://ready4-dev.github.io/compendium/reference/get_study_author_year_tb.md).

- conv_ls:

  Output from
  [`make_currency_conv_ls()`](https://ready4-dev.github.io/compendium/reference/make_currency_conv_ls.md).

- gt_high_not_ce_1L_lgl:

  Logical; score point estimates above `t_high_1L` as `Not CE`.

- t_low_1L:

  Lower WTP threshold.

- t_high_1L:

  Upper WTP threshold.

- prob_cut_1L:

  Minimum CE probability cut-off.

- currency_sym_1L_chr:

  Currency prefix for plain-English explanations.

- roi_judgement_lbl_1L_chr:

  Verdict string for ROI/BCR \> 1 without uncertainty bounds.

- verdict_short_map_chr:

  Optional named regex-to-label map for short verdict badges.

- persp_priority_chr:

  Perspective priority sequence.

- exclude_arm_fn:

  Predicate function for out-of-scope interventions (`NULL` to disable).

- exclude_reason_1L_chr:

  Audit label for rows excluded by `exclude_arm_fn`.

- prio_tb:

  Optional priority-perspective subset tibble (e.g.,
  jurisdiction-specific subset).

## Value

Standardized reviewer base tibble with exact same row count as
`tagged_tb`.
