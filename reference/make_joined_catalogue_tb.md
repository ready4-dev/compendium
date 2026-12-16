# Build Joined Master and Study Metadata Catalogue

Joins harmonised Stage 3 evaluations with study-level currency,
price-year, and conversion metadata.

## Usage

``` r
make_joined_catalogue_tb(pipe_res_ls)
```

## Arguments

- pipe_res_ls:

  Named list returned by
  [`make_he_pipeline_results_ls()`](https://ready4-dev.github.io/compendium/reference/make_he_pipeline_results_ls.md).

## Value

Tibble combining harmonised results with study conversion metadata.
