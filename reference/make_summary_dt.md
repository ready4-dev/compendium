# Build Interactive Summary DataTable Widget

Renders a searchable, paginated
[`DT::datatable`](https://rdrr.io/pkg/DT/man/datatable.html) widget for
summary tables.

## Usage

``` r
make_summary_dt(summary_tb, page_len_int = 25L)
```

## Arguments

- summary_tb:

  Tibble representing the Summary extraction sheet or a cohort summary
  table.

- page_len_int:

  Integer scalar number of rows per page in the summary DataTable.

## Value

An `htmlwidgets` `datatables` object.
