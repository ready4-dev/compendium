# Extract a Typed Column or Return Typed Missing Defaults

Extract a Typed Column or Return Typed Missing Defaults

## Usage

``` r
get_col_or_na(
  data_tb,
  col_name_1L_chr,
  type_1L_chr = c("character", "numeric", "logical")
)
```

## Arguments

- data_tb:

  Data frame or tibble.

- col_name_1L_chr:

  Scalar column name to extract.

- type_1L_chr:

  Target atomic type (`"character"`, `"numeric"`, or `"logical"`).

## Value

Typed vector of length `nrow(data_tb)`.
