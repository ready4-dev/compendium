# Attach Unambiguous Passthrough Metadata Columns to the Master Table

Propagates non-metric metadata columns from `updated_inputs_ls` onto
`master_tb` via exact row-ID matching, paper-level invariance, or
token-Jaccard intervention matching.

## Usage

``` r
update_master_with_passthrough_meta(
  master_tb,
  updated_inputs_ls,
  passthrough_meta_cols_ls = "auto",
  sheet_int_cols_ls = list(summary = c("Intervention", "Intervention description",
    "Final_Intervention"), extended = c("Intervention", "Intervention_Type")),
  sheet_row_id_cols_ls = list(summary = ".summary_row_id", extended = ".extended_row_id"),
  ambiguous_int_policy_chr = c("leave_na", "collapse_paper"),
  min_token_sim_dbl = 0.5
)
```

## Arguments

- master_tb:

  Master evaluation tibble.

- updated_inputs_ls:

  List containing `summary` and/or `extended` input tibbles.

- passthrough_meta_cols_ls:

  Either `"auto"`, a character vector of column names, or a named list
  of column vectors per sheet.

- sheet_int_cols_ls:

  Named list of candidate intervention columns per sheet.

- sheet_row_id_cols_ls:

  Named list of row-ID columns per sheet.

- ambiguous_int_policy_chr:

  Policy when arm-level variation cannot be uniquely resolved:
  `"leave_na"` or `"collapse_paper"`.

- min_token_sim_dbl:

  Minimum Jaccard similarity threshold (0 to 1) for fuzzy intervention
  matching.

## Value

`master_tb` enriched with passthrough metadata columns.
