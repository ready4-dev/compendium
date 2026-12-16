# Build Interactive Visual-Comparison DataTable Widget

Creates a colour-coded, filterable
[`DT::datatable`](https://rdrr.io/pkg/DT/man/datatable.html) comparing
pre- and post-harmonisation values with an optional reviewer guide.

## Usage

``` r
make_visual_compare_dt(
  visual_compare_tb,
  page_length_int = 25L,
  scroll_y_chr = "62vh",
  include_guide_lgl = TRUE,
  target_currency_chr = "AUD",
  target_price_year_int = 2024L
)
```

## Arguments

- visual_compare_tb:

  Tibble of row-level pre- and post-harmonisation values and QA flags
  built by
  [`make_visual_compare_tb()`](https://ready4-dev.github.io/compendium/reference/make_visual_compare_tb.md).

- page_length_int:

  Integer scalar number of rows per page in the visual-comparison
  DataTable.

- scroll_y_chr:

  Scalar CSS height string controlling vertical scrolling in the
  DataTable widget.

- include_guide_lgl:

  Logical scalar; whether to prepend the collapsible HTML reviewer guide
  above the interactive DataTable.

- target_currency_chr:

  Scalar three-letter ISO currency code for harmonised outputs (default
  `"AUD"`).

- target_price_year_int:

  Integer scalar target price year for inflation and PPP harmonisation
  (default `2024L`).

## Value

An `htmlwidgets` `datatables` object.
