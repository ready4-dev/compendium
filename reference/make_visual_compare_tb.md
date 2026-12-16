# Build Row-Level Visual Comparison Table

Assembles pre-conversion, post-conversion, source text, and QA status
columns for reviewer inspection.

## Usage

``` r
make_visual_compare_tb(harm_ls, study_meta_tb, updated_inputs_ls)
```

## Arguments

- harm_ls:

  Named list returned by
  [`make_ppp_cpi_harmonised_ls()`](https://ready4-dev.github.io/compendium/reference/make_ppp_cpi_harmonised_ls.md).

- study_meta_tb:

  Tibble of resolved study-level currency and price-year metadata built
  by
  [`make_study_meta_tb()`](https://ready4-dev.github.io/compendium/reference/make_study_meta_tb.md).

- updated_inputs_ls:

  Named list of validated and cleaned input sheets (`summary` and
  `extended`).

## Value

Tibble of row-level harmonisation comparisons and QA diagnostics.
