# Build Export Catalogue Table

Formats classified cost-effectiveness evaluations with rich intervention
labels and clean metadata columns for export.

## Usage

``` r
make_export_catalogue_tb(classified_tb)
```

## Arguments

- classified_tb:

  Tibble of cost-effectiveness evaluations containing
  `CE_Classification` and metadata columns.

## Value

Tibble formatted for catalogue export and HTML rendering.
