# Save a Self-Contained HTML Widget Safely Across Nested Paths

Writes via a temporary `.html` file before copying to `file_path_1L` so
Pandoc self-contained bundling succeeds without changing the working
directory.

## Usage

``` r
write_selfcontained_html(dt_widget, file_path_1L, title_1L = "htmlwidget")
```

## Arguments

- dt_widget:

  An `htmlwidget` object (e.g., from
  [`DT::datatable()`](https://rdrr.io/pkg/DT/man/datatable.html)).

- file_path_1L:

  Destination `.html` file path.

- title_1L:

  Optional HTML `<title>` passed to
  [`htmlwidgets::saveWidget()`](https://rdrr.io/pkg/htmlwidgets/man/saveWidget.html).

## Value

Invisibly returns normalized `file_path_1L`.
