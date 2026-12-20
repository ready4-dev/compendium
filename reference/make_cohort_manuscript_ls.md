# Make the manuscript-summary audit bundle stored inside `report_ls[["manuscript_ls"]]`

Make the manuscript-summary audit bundle stored inside
`report_ls[["manuscript_ls"]]`

## Usage

``` r
make_cohort_manuscript_ls(
  cohort_ls,
  report_ls,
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

  Cohort input list containing
  `pipe_ls[["updated_inputs_ls"]][["summary"]]` when
  `manuscript_summary_tb` is `NULL`.

- manuscript_summary_tb:

  Optional explicit reviewer `summary` tibble.

- manuscript_non_clinical_lbl_1L_chr:

  Length-1 character label for non-clinical settings (e.g.,
  `"Community"` or `"Non-clinical"`).

- manuscript_interv_rename_chr:

  Optional named character vector of intervention display renames.

- manuscript_interv_order_chr:

  Optional character vector giving display row order for interventions.

- manuscript_include_grand_total_1L_lgl:

  Length-1 logical indicating whether to append a grand-total row.

- manuscript_snapshot_tb:

  Optional frozen Word-table snapshot tibble (`Intervention`,
  `Delivery_Setting`, `MS_*` counts).

- manuscript_snapshot_lbl_1L_chr:

  Length-1 character label for the frozen snapshot comparison.

- manuscript_reconcile_tiers_chr:

  Character vector of pipeline tiers to reconcile (`"interv"`,
  `"primary"`, `"priority"`, `"all"`).

- manuscript_triage_tb:

  Optional snapshot annotation tibble joined on `summary_row_idx` and
  `Study_ID`.

- manuscript_footnotes_chr:

  Optional character vector of footnotes displayed beneath the
  manuscript mirror table.

- manuscript_notes_cols_chr:

  Optional character vector of explicit summary columns to scan for
  notes.

- full_tb:

  Full reference tibble produced by
  [`make_full_reference_tb()`](https://ready4-dev.github.io/compendium/reference/make_full_reference_tb.md).

## Value

A named list with `has_manuscript_1L_lgl` and, when present, mirror,
snapshot, reconciliation, and notes objects.
