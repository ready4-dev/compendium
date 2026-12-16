# Build All Prevention First Summary Tables

Generates multi-level summary tables across PF categories,
subcategories, SPT codes, and population dimensions.

## Usage

``` r
make_all_pf_summaries_ls(classified_tb)
```

## Arguments

- classified_tb:

  Tibble of cost-effectiveness evaluations containing
  `CE_Classification` and metadata columns.

## Value

Named list of summary tibbles across Prevention First grouping
hierarchies.
