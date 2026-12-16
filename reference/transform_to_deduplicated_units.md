# Deduplicate Evaluation Rows to Unique Analytical Grain Units

Deduplicate Evaluation Rows to Unique Analytical Grain Units

## Usage

``` r
transform_to_deduplicated_units(.data, grain_cols_chr)
```

## Arguments

- .data:

  Data frame or tibble.

- grain_cols_chr:

  Character vector of column names defining the grain.

## Value

Deduplicated tibble with `Comparison_Provenance = "Reported"`.
