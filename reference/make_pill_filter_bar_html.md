# Make quick-filter pill bar targeting any column by header name

Make quick-filter pill bar targeting any column by header name

## Usage

``` r
make_pill_filter_bar_html(
  table_id_1L_chr,
  col_name_1L_chr,
  pills_ls,
  bar_label_1L_chr = "Quick filter:",
  df_opt = NULL,
  show_all_pill_1L_lgl = TRUE
)
```

## Arguments

- table_id_1L_chr:

  `elementId` of the target
  [`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html).

- col_name_1L_chr:

  Exact header name of the column to filter.

- pills_ls:

  List of pill definitions, each with `label`, `pattern`, and optional
  `regex` (`TRUE`/`FALSE`). When `regex` is omitted, patterns starting
  with `^` or containing `|` are treated as regex; all others as literal
  text.

- bar_label_1L_chr:

  Short label displayed left of the buttons.

- df_opt:

  Optional tibble/data frame used to compute pill hit counts when
  supplied.

- show_all_pill_1L_lgl:

  Logical; prepend an `"All"` reset pill.

## Value

`htmltools::tags$div` quick-filter bar.
