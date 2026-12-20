# Build and export one standalone HTML validation report (library-ready entry point)

Build and export one standalone HTML validation report (library-ready
entry point)

## Usage

``` r
write_validation_report_html(
  cohort_ls,
  out_html_1L_chr,
  cohort_label_1L_chr,
  cohort_tag_1L_chr = toupper(substr(cohort_label_1L_chr, 1L, 4L)),
  manual_notes_tb = NULL,
  prio_subset_ls = NULL,
  prio_subset_lbl_1L_chr = NULL,
  prev_obj = NULL,
  extra_changes_tb = NULL,
  default_tier_1L_chr = "interv",
  persp_priority_chr = c("Societal", "Healthcare", "Payer"),
  exclude_arm_fn = calculate_med_only_arm_lgl,
  exclude_reason_1L_chr = "Excluded: medication-only intervention (out of scope)",
  exclude_issue_type_1L_chr = "Medication-only intervention (excluded)",
  exclude_lbl_1L_chr = "medication-only interventions",
  gt_high_not_ce_1L_lgl = FALSE,
  t_low_1L = 64000,
  t_high_1L = 96000,
  prob_cut_1L = 0.6,
  currency_sym_1L_chr = paste0("A", intToUtf8(36L)),
  target_curr_1L_chr = "AUD",
  target_yr_1L_chr = "2024",
  roi_judgement_lbl_1L_chr = "ROI > 1 (Judgement call)",
  verdict_short_map_chr = c(`read paper and make judgement call` =
    "ROI > 1 (Judgement call)"),
  raw_sum_col_1L_chr = "Raw_Sum_CE_2024",
  flag_citation_diffs_1L_lgl = TRUE,
  extra_tips_ls = NULL,
  forbid_dir_1L_chr = getwd(),
  manuscript_summary_tb = NULL,
  manuscript_non_clinical_lbl_1L_chr = "Non-clinical",
  manuscript_interv_rename_chr = NULL,
  manuscript_interv_order_chr = NULL,
  manuscript_include_grand_total_1L_lgl = TRUE,
  manuscript_snapshot_tb = NULL,
  manuscript_snapshot_lbl_1L_chr = "Reviewer Word manuscript table",
  manuscript_reconcile_tiers_chr = c("interv", "primary"),
  manuscript_triage_tb = NULL,
  manuscript_footnotes_chr = NULL,
  manuscript_notes_cols_chr = NULL
)
```

## Arguments

- cohort_ls:

  Locked cohort results list (`classified_tb` + optional `pipe_ls`) or
  bare tibble.

- out_html_1L_chr:

  Destination `.html` file path.

- cohort_label_1L_chr:

  Display cohort title (e.g., `"International"`).

- cohort_tag_1L_chr:

  Short export tag for CSV/Excel buttons (e.g., `"INTL"`).

- manual_notes_tb:

  Optional project-specific review notes tibble for Tab 2.

- prio_subset_ls:

  Optional priority-perspective subset object.

- prio_subset_lbl_1L_chr:

  Optional column label for `prio_subset_ls`.

- prev_obj:

  Optional prior baseline object for Tab 6 diffing.

- extra_changes_tb:

  Optional manual change-history rows for Tab 6.

- default_tier_1L_chr:

  Opening record-set tier (`"interv"`, `"primary"`, `"priority"`,
  `"all"`).

- persp_priority_chr:

  Permutation of `c("Societal", "Healthcare", "Payer")`.

- exclude_arm_fn:

  Predicate function for out-of-scope arms (`NULL` to disable).

- exclude_reason_1L_chr:

  Audit label shown on Tab 5B for excluded rows.

- exclude_issue_type_1L_chr:

  Issue type shown on Tab 2 for excluded rows.

- exclude_lbl_1L_chr:

  Short noun phrase used in overview text and tooltips.

- gt_high_not_ce_1L_lgl:

  Logical; score point estimates above `t_high_1L` as `Not CE`.

- t_low_1L:

  Lower WTP threshold (default `64000`).

- t_high_1L:

  Upper WTP threshold (default `96000`).

- prob_cut_1L:

  Minimum CE probability cut-off (default `0.60`).

- currency_sym_1L_chr:

  Currency display symbol (default `"A$"`).

- target_curr_1L_chr:

  Target currency code (default `"AUD"`).

- target_yr_1L_chr:

  Target price year (default `"2024"`).

- roi_judgement_lbl_1L_chr:

  Verdict label for ROI/BCR \> 1 without CI/probability.

- verdict_short_map_chr:

  Optional short verdict regex-to-label map.

- raw_sum_col_1L_chr:

  Raw summary extract column name in `visual_compare_tb`.

- flag_citation_diffs_1L_lgl:

  Logical; auto-flag metadata vs. source citation mismatches.

- extra_tips_ls:

  Optional tooltip overrides/additions.

- forbid_dir_1L_chr:

  Optional protected directory path passed to
  [`assert_external_output_dir()`](https://ready4-dev.github.io/compendium/reference/assert_external_output_dir.md)
  (defaults to [`getwd()`](https://rdrr.io/r/base/getwd.html); pass
  `NULL` to allow writing anywhere).

- manuscript_summary_tb:

  Optional explicit reviewer `summary` tibble for Tab 9 (auto-detected
  from `cohort_ls[["pipe_ls"]][["updated_inputs_ls"]][["summary"]]` when
  `NULL`).

- manuscript_non_clinical_lbl_1L_chr:

  Display label for non-clinical settings on Tab 9 (e.g., `"Community"`
  for AUS or `"Non-clinical"` for INTL).

- manuscript_interv_rename_chr:

  Optional named character vector of intervention display renames.

- manuscript_interv_order_chr:

  Optional character vector specifying intervention row order.

- manuscript_include_grand_total_1L_lgl:

  Logical; append a grand-total row to the mirrored table.

- manuscript_snapshot_tb:

  Optional frozen reviewer Word-table snapshot tibble for Tab 9B drift
  checks.

- manuscript_snapshot_lbl_1L_chr:

  Display label for `manuscript_snapshot_tb` on Tab 9B.

- manuscript_reconcile_tiers_chr:

  Pipeline tiers reconciled against the summary mirror on Tab 9C (subset
  of `c("interv", "primary", "priority", "all")`).

- manuscript_triage_tb:

  Optional snapshot triage annotation tibble for Tab 9C (requires both
  `summary_row_idx` and `Study_ID`).

- manuscript_footnotes_chr:

  Optional character vector of footnotes rendered under Tab 9A.

- manuscript_notes_cols_chr:

  Optional explicit summary-sheet columns to scan on Tab 9D.

## Value

Named list with `path` and `report_ls`.
