# Write a 9-Column Classified Value Catalogue Interactive HTML Report

Builds the 9-column colour-coded
[`DT::datatable`](https://rdrr.io/pkg/DT/man/datatable.html) report from
`classified_tb` and writes a self-contained HTML file to
`out_dir_1L_chr`.

## Usage

``` r
write_ce_9col_html_report(
  classified_tb,
  out_dir_1L_chr,
  file_name_1L_chr = "value_catalogue_v0_5_9col_classified.html"
)
```

## Arguments

- classified_tb:

  Classified catalogue tibble.

- out_dir_1L_chr:

  Output directory path.

- file_name_1L_chr:

  Output HTML filename.

## Value

Invisibly returns the output HTML file path.
