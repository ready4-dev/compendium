# Make a cohort validation report bundle

Builds the structured list of tables, confusion matrices, audit flags,
tooltips, and optional Tab 9 manuscript-summary audit outputs consumed
by
[`make_reviewer_rmd_chr()`](https://ready4-dev.github.io/compendium/reference/make_reviewer_rmd_chr.md)
and
[`knit_cohort_review_html()`](https://ready4-dev.github.io/compendium/reference/knit_cohort_review_html.md).

## Usage

``` r
make_cohort_report_ls(
  cohort_label_1L_chr,
  cohort_ls,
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

- cohort_label_1L_chr:

  Length-1 character display title for the cohort (e.g., `"Australia"`
  or `"International"`).

- cohort_ls:

  Locked cohort results list containing `classified_tb` (and optional
  `pipe_ls` with `updated_inputs_ls[["summary"]]`), or a bare
  `classified_tb` tibble.

- cohort_tag_1L_chr:

  Length-1 character short tag used as a prefix for CSV/Excel export
  filenames (defaults to the first 4 upper-case letters of
  `cohort_label_1L_chr`).

- manual_notes_tb:

  Optional tibble of project-specific review notes to display on Tab 2.

- prio_subset_ls:

  Optional priority-perspective subset object (list containing
  `classified_tb`, or a bare tibble).

- prio_subset_lbl_1L_chr:

  Optional length-1 character column/subset label for `prio_subset_ls`
  (defaults to `"Priority Persp. Subset"` when supplied without a
  label).

- prev_obj:

  Optional prior baseline object used to compute Tab 6 change history.

- extra_changes_tb:

  Optional tibble of manual change-history rows appended on Tab 6.

- default_tier_1L_chr:

  Length-1 character name of the opening record-set tier; one of
  `"interv"` (default), `"primary"`, `"priority"`, or `"all"`.

- persp_priority_chr:

  Character vector specifying perspective tie-break priority (default
  `c("Societal", "Healthcare", "Payer")`).

- exclude_arm_fn:

  Predicate function identifying out-of-scope arms to exclude from
  primary tiers (default `calculate_med_only_arm_lgl`; pass `NULL` to
  disable).

- exclude_reason_1L_chr:

  Length-1 character audit reason displayed on Tab 5B for excluded rows.

- exclude_issue_type_1L_chr:

  Length-1 character issue type displayed on Tab 2 for excluded rows.

- exclude_lbl_1L_chr:

  Length-1 character short noun phrase used in overview prose and
  tooltips for excluded arms.

- gt_high_not_ce_1L_lgl:

  Length-1 logical; if `TRUE`, point estimates above `t_high_1L` are
  scored `"Not CE"` regardless of CI or probability evidence (default
  `FALSE`).

- t_low_1L:

  Length-1 numeric lower willingness-to-pay threshold (default `64000`).

- t_high_1L:

  Length-1 numeric upper willingness-to-pay threshold (default `96000`).

- prob_cut_1L:

  Length-1 numeric minimum cost-effectiveness probability cut-off
  (default `0.60`).

- currency_sym_1L_chr:

  Length-1 character currency display symbol (default
  `paste0("A", intToUtf8(36L))`).

- target_curr_1L_chr:

  Length-1 character target currency code (default `"AUD"`).

- target_yr_1L_chr:

  Length-1 character target price year (default `"2024"`).

- roi_judgement_lbl_1L_chr:

  Length-1 character verdict label assigned to ROI/BCR estimates greater
  than 1 without CI or probability evidence (default
  `"ROI > 1 (Judgement call)"`).

- verdict_short_map_chr:

  Optional named character vector mapping lowercase verdict patterns to
  short display labels.

- raw_sum_col_1L_chr:

  Length-1 character name of the raw summary extract column in
  `visual_compare_tb` (default `"Raw_Sum_CE_2024"`).

- flag_citation_diffs_1L_lgl:

  Length-1 logical; if `TRUE` (default), automatically flags mismatches
  between metadata and source citations on Tab 2.

- extra_tips_ls:

  Optional named list of header tooltip overrides or additions.

- manuscript_summary_tb:

  Optional explicit reviewer `summary` tibble for Tab 9. When `NULL`,
  auto-detected from
  `cohort_ls[["pipe_ls"]][["updated_inputs_ls"]][["summary"]]`.

- manuscript_non_clinical_lbl_1L_chr:

  Length-1 character display label for non-clinical settings on Tab 9
  (e.g., `"Community"` or `"Non-clinical"`).

- manuscript_interv_rename_chr:

  Optional named character vector renaming intervention labels in the
  Tab 9 manuscript mirror table.

- manuscript_interv_order_chr:

  Optional character vector specifying display row order for
  interventions on Tab 9.

- manuscript_include_grand_total_1L_lgl:

  Length-1 logical; if `TRUE` (default), appends a grand-total row to
  the mirrored manuscript table.

- manuscript_snapshot_tb:

  Optional frozen reviewer Word-table snapshot tibble for Tab 9B
  version-drift checks (`Intervention`, `Delivery_Setting`, `MS_*`
  columns).

- manuscript_snapshot_lbl_1L_chr:

  Length-1 character display label describing `manuscript_snapshot_tb`
  on Tab 9B.

- manuscript_reconcile_tiers_chr:

  Character vector of pipeline tiers to reconcile against the summary
  mirror on Tab 9C (subset of
  `c("interv", "primary", "priority", "all")`; `"comp"` is accepted as
  an alias for `"primary"`).

- manuscript_triage_tb:

  Optional snapshot triage annotation tibble joined onto the Tab 9C
  `1 per Intervention` diff ledger; requires both `summary_row_idx` and
  `Study_ID`.

- manuscript_footnotes_chr:

  Optional character vector of footnotes displayed beneath the Tab 9A
  manuscript mirror table.

- manuscript_notes_cols_chr:

  Optional character vector of explicit `summary` column names to scan
  on Tab 9D (auto-detected when `NULL`).

## Value

A named list containing cohort metadata and counts (`cohort_1L`,
`cohort_tag_1L`, `default_tier_1L`, `persp_priority_chr`,
`persp_order_lbl_1L`, `has_excl_fn_lgl`, `exclude_reason_1L`,
`exclude_lbl_1L`, `gt_high_not_ce_1L_lgl`, `t_low_1L`, `t_high_1L`,
`prob_cut_1L`, `currency_sym_1L`, `target_curr_1L`, `target_yr_1L`,
`target_lbl_1L`, `prio_subset_lbl_1L`, `n_studies`, `n_interv`,
`n_primary`, `n_priority`, `n_all`, `n_med_excl`, `n_med_studies`,
`tier_counts_ls`), summary/audit tables (`scope_tb`, `issues_tb`,
`conv_ls`, `ce_tb`, `overlap_tb`, `interv_dropped_tb`, `changes_tb`,
`glossary_tb`, `full_tb`, `tips_ls`), confusion-matrix objects
(`cm_panels_meta`, `cm_interv_ls`, `cm_primary_ls`, `cm_priority_ls`,
`cm_all_ls`, and their `cm_*_heading_1L` titles), and `manuscript_ls`
(returned by
[`make_cohort_manuscript_ls()`](https://ready4-dev.github.io/compendium/reference/make_cohort_manuscript_ls.md)).
