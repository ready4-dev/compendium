# Build Styled 9-Column Summary Table

Formats classified comparisons into a compact 9-column table with cell
shading metadata.

## Usage

``` r
make_styled_9col_tb(classified_tb)
```

## Arguments

- classified_tb:

  Tibble of cost-effectiveness evaluations containing
  `CE_Classification` and metadata columns.

## Value

Tibble with 9 display columns and internal shading helper columns.
