# Write Standalone Interactive Visual QA Comparison HTML Report

Write Standalone Interactive Visual QA Comparison HTML Report

## Usage

``` r
write_visual_compare_html(
  visual_compare_tb,
  file_path_chr = "visual_compare_interactive.html",
  target_currency_chr = "AUD",
  target_price_year_int = 2024L,
  open_browser_lgl = TRUE
)
```

## Arguments

- visual_compare_tb:

  Visual comparison tibble from
  [`make_visual_compare_tb()`](https://ready4-dev.github.io/compendium/reference/make_visual_compare_tb.md).

- file_path_chr:

  Destination `.html` file path.

- target_currency_chr:

  Target currency code shown in the banner and title.

- target_price_year_int:

  Target price year shown in the banner and title.

- open_browser_lgl:

  Logical scalar; if `TRUE`, opens the saved HTML file in a browser.

## Value

Invisibly returns the normalized output file path.
