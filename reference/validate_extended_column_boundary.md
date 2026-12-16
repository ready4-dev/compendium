# Check Column-Level Token Overlap Across Paired Summary and Extended Fields

Diagnoses potential column-header shifts in `extended_tb` by verifying
that paired descriptive columns (`Cost_Components` vs `Costs`, etc.)
achieve highest lexical overlap on their own `Paper_id`.

## Usage

``` r
validate_extended_column_boundary(summary_tb, extended_tb)
```

## Arguments

- summary_tb:

  Summary input tibble.

- extended_tb:

  Extended input tibble.

## Value

Tibble summarizing column index, paired column names, and self-match
rate.
