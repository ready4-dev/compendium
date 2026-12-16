# Extract a Character Column or Return Typed Missing Values

Extract a Character Column or Return Typed Missing Values

## Usage

``` r
get_chr_or_na(df, col)
```

## Arguments

- df:

  Data frame or tibble.

- col:

  Scalar column name to extract.

## Value

Character vector of column values, or `NA_character_` of length
`nrow(df)` if `col` is absent.
