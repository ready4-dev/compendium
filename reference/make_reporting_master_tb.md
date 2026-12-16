# Assemble Clean Stage 1 Reporting Master Table

Joins deduplicated evaluation units with paper metadata and orders
columns into the canonical reporting schema.

## Usage

``` r
make_reporting_master_tb(
  master_candidate_tb,
  paper_metadata_tb,
  grain_cols_chr
)
```

## Arguments

- master_candidate_tb:

  Tibble of deduplicated candidate comparisons ready for metadata
  attachment.

- paper_metadata_tb:

  Tibble of deduplicated study-level metadata keyed by `Paper_id`.

- grain_cols_chr:

  Character vector of column names defining the primary analytic
  comparison grain.

## Value

Tibble structured according to the canonical Stage 1 reporting master
schema.
