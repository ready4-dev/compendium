# Get canonical one-row-per-study Author / Year lookup (preserving metadata vs. source strings)

Get canonical one-row-per-study Author / Year lookup (preserving
metadata vs. source strings)

## Usage

``` r
get_study_author_year_tb(cl_tb, src_ctx_tb)
```

## Arguments

- cl_tb:

  Cohort `classified_tb`.

- src_ctx_tb:

  Tibble from
  [`get_source_context_tb()`](https://ready4-dev.github.io/compendium/reference/get_source_context_tb.md).

## Value

Tibble with `Study_ID`, `Author_Year`, `Author_Year_Meta`,
`Author_Year_Src`.
