# Build an exact manuscript-style Interventions x Delivery Settings table from the summary sheet

Build an exact manuscript-style Interventions x Delivery Settings table
from the summary sheet

## Usage

``` r
make_manuscript_mirror_ls(
  cohort_ls,
  non_clinical_lbl_1L = "Community",
  interv_rename_chr = NULL,
  interv_order_chr = NULL,
  setting_order_chr = c("Clinical", "Community", "Non-clinical", "Online", "Telehealth",
    "Mixed", "Check multi-setting allocation"),
  blank_zero_1L_lgl = TRUE,
  repeat_interv_1L_lgl = FALSE,
  include_grand_total_1L_lgl = FALSE
)
```

## Arguments

- cohort_ls:

  Cohort list containing `pipe_ls[["updated_inputs_ls"]][["summary"]]`.

- non_clinical_lbl_1L:

  Display label for `"Non-clinical"` (e.g. `"Community"` or
  `"Non-clinical"`).

- interv_rename_chr:

  Optional named character vector mapping raw summary labels to
  manuscript labels.

- interv_order_chr:

  Optional character vector fixing intervention display order.

- setting_order_chr:

  Display order for delivery settings beneath `"All settings"`.

- blank_zero_1L_lgl:

  Logical; render zero counts as `""` in `display_tb`.

- repeat_interv_1L_lgl:

  Logical; repeat intervention name on setting sub-rows.

- include_grand_total_1L_lgl:

  Logical; append an `"All interventions"` summary row.

## Value

Named list with `numeric_tb`, `display_tb`, `item_tb`, `totals_tb`, and
`allocation_audit_tb`.
