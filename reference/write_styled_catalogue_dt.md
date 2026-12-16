# Build a Colour-Coded DT Datatable for Classified Value Catalogue Tables

Build a Colour-Coded DT Datatable for Classified Value Catalogue Tables

## Usage

``` r
write_styled_catalogue_dt(
  report_tb,
  hidden_cols_chr = c(".cost_shade", ".out_shade", ".ce_shade")
)
```

## Arguments

- report_tb:

  Styled tibble from
  [`make_styled_9col_tb()`](https://ready4-dev.github.io/compendium/reference/make_styled_9col_tb.md)
  or
  [`make_styled_html_tb()`](https://ready4-dev.github.io/compendium/reference/make_styled_html_tb.md).

- hidden_cols_chr:

  Character vector of helper shading column names to hide.

## Value

A configured
[`DT::datatable`](https://rdrr.io/pkg/DT/man/datatable.html) widget.
