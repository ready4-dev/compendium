# Make 4-tier record-set filter bar synced to a DataTables widget

Make 4-tier record-set filter bar synced to a DataTables widget

## Usage

``` r
make_tier_filter_bar_html(
  table_id_1L_chr,
  tier_counts_ls,
  default_tier_1L_chr = "interv",
  tier_col_name_1L_chr = "Record_Tier_Key",
  bar_label_1L_chr = "Record set:"
)
```

## Arguments

- table_id_1L_chr:

  `elementId` of the target
  [`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html).

- tier_counts_ls:

  Named list with integer counts `interv`, `primary`, `priority`, `all`.

- default_tier_1L_chr:

  Initially active tier (`"interv"`, `"primary"`, `"priority"`,
  `"all"`).

- tier_col_name_1L_chr:

  Hidden column containing space-separated tier tokens.

- bar_label_1L_chr:

  Short label displayed left of the buttons.

## Value

`htmltools::tags$div` tier switcher bar.
