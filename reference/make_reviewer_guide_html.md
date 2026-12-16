# Build Interactive HTML Reviewer Guide Header

Generates a self-contained HTML summary banner and collapsible reviewer
guide explaining QA statuses and flags.

## Usage

``` r
make_reviewer_guide_html(
  visual_compare_tb,
  target_currency_chr = "AUD",
  target_price_year_int = 2024L
)
```

## Arguments

- visual_compare_tb:

  Tibble of row-level pre- and post-harmonisation values and QA flags
  built by
  [`make_visual_compare_tb()`](https://ready4-dev.github.io/compendium/reference/make_visual_compare_tb.md).

- target_currency_chr:

  Scalar three-letter ISO currency code for harmonised outputs (default
  `"AUD"`).

- target_price_year_int:

  Integer scalar target price year for inflation and PPP harmonisation
  (default `2024L`).

## Value

Character scalar containing HTML markup for the reviewer guide header.
