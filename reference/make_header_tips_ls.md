# Make dynamic column-header tooltip dictionary aligned with report parameters

Make dynamic column-header tooltip dictionary aligned with report
parameters

## Usage

``` r
make_header_tips_ls(
  t_low_1L = 64000,
  t_high_1L = 96000,
  prob_cut_1L = 0.6,
  currency_sym_1L_chr = paste0("A", intToUtf8(36L)),
  target_lbl_1L_chr = "2024 AUD",
  persp_order_lbl_1L_chr = "Societal > Healthcare > Payer",
  default_tier_1L_chr = "interv",
  gt_high_not_ce_1L_lgl = FALSE,
  prio_subset_lbl_1L_chr = NULL,
  exclude_lbl_1L_chr = "medication-only interventions",
  extra_tips_ls = NULL
)
```

## Arguments

- t_low_1L:

  Lower WTP threshold (default `64000`).

- t_high_1L:

  Upper WTP threshold (default `96000`).

- prob_cut_1L:

  Minimum CE probability cut-off (default `0.60`).

- currency_sym_1L_chr:

  Currency display symbol (default `"A$"`).

- target_lbl_1L_chr:

  Target price-year and currency label (default `"2024 AUD"`).

- persp_order_lbl_1L_chr:

  Active perspective priority order string.

- default_tier_1L_chr:

  Active opening tier (`"interv"`, `"primary"`, `"priority"`, `"all"`).

- gt_high_not_ce_1L_lgl:

  Logical; whether point estimates above `t_high_1L` force `Not CE`.

- prio_subset_lbl_1L_chr:

  Optional priority-perspective subset column label (`NULL` omits
  tooltip).

- exclude_lbl_1L_chr:

  Short noun phrase describing arms removed by `exclude_arm_fn`.

- extra_tips_ls:

  Optional named list of project-specific tooltip overrides or
  additions.

## Value

Named list mapping table column headers to plain-English hover tooltips.
