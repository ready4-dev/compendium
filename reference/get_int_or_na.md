# Extract an Integer Column or Return Typed Missing Values

Extract an Integer Column or Return Typed Missing Values

## Usage

``` r
get_int_or_na(df, col)
```

## Arguments

- df:

  Data frame or tibble.

- col:

  Scalar column name to extract.

## Value

Integer vector of column values, or `NA_integer_` of length `nrow(df)`
if `col` is absent.
