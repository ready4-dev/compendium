# Prepare International Summary and Extended Tables for Stage 1 Extraction

Collapses extended result text per `Paper_id` and maps international
summary columns onto the canonical schema expected by the extraction
pipeline.

## Usage

``` r
update_intl_raw_ls(intl_summary_tb, intl_extended_tb)
```

## Arguments

- intl_summary_tb:

  Tibble of international summary records.

- intl_extended_tb:

  Tibble of international extended records containing `paper_id` and
  `Results`.

## Value

A list with `summary` (prepared tibble) and `extended = NULL`.
