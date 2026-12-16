# Build Deduplicated Paper-Level Metadata Table

Consolidates study-level bibliographic, design, country, and quality
fields keyed by `Paper_id`.

## Usage

``` r
make_paper_metadata_tb(extended_tb, summary_tb)
```

## Arguments

- extended_tb:

  Tibble representing the raw or validated Extended extraction sheet.

- summary_tb:

  Tibble representing the Summary extraction sheet or a cohort summary
  table.

## Value

Tibble with one metadata row per `Paper_id`.
