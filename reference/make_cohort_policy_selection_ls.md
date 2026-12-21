# Make cohort selection applying perspective priority, grain filter, and conflict policy

Make cohort selection applying perspective priority, grain filter, and
conflict policy

## Usage

``` r
make_cohort_policy_selection_ls(
  tb,
  cohort_label_1L_chr,
  gt_high_not_ce_1L_lgl,
  persp_priority_chr = c("Societal", "Healthcare", "Payer"),
  grain_1L_chr = c("paper_interv", "paper_comp", "priority", "all"),
  conflict_policy_1L_chr = c("keep", "exclude_active"),
  conflict_timing_1L_chr = c("after_collapse", "before_collapse"),
  algo_verdict_col_1L_chr = c("CE_Algo_Fixed", "CE_Classification_Algo"),
  marginal_ce_policy_1L_chr = c("strict", "compatible"),
  exclude_med_only_arm_1L_lgl = TRUE
)
```

## Arguments

- tb:

  Cohort `classified_tb` tibble.

- cohort_label_1L_chr:

  Cohort label (`"Australia"` or `"International"`).

- gt_high_not_ce_1L_lgl:

  Logical upper-threshold rule passed to
  [`add_official_ce_qa_tb()`](https://ready4-dev.github.io/compendium/reference/add_official_ce_qa_tb.md).

- persp_priority_chr:

  Permutation of `c("Societal", "Healthcare", "Payer")`, or `NULL` when
  `grain_1L_chr == "all"`.

- grain_1L_chr:

  One of `"paper_interv"`, `"paper_comp"`, `"priority"`, or `"all"`.

- conflict_policy_1L_chr:

  Either `"keep"` or `"exclude_active"`.

- conflict_timing_1L_chr:

  Either `"after_collapse"` (default) or `"before_collapse"`.

- algo_verdict_col_1L_chr:

  Either `"CE_Algo_Fixed"` or `"CE_Classification_Algo"`.

- marginal_ce_policy_1L_chr:

  Either `"strict"` or `"compatible"`.

- exclude_med_only_arm_1L_lgl:

  Logical; exclude medication-only arms via
  [`calculate_med_only_arm_lgl()`](https://ready4-dev.github.io/compendium/reference/calculate_med_only_arm_lgl.md).

## Value

Named list with `selected_tb`, `audit_tb`, `dropped_tb`, and
`counts_ls`.
