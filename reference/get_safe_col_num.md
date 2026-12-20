# Get a numeric column safely from a tibble, returning NA if absent

Get a numeric column safely from a tibble, returning NA if absent

## Usage

``` r
get_safe_col_num(tb, col_1L_chr)
```

## Arguments

- tb:

  Tibble or data frame.

- col_1L_chr:

  Column name.

## Value

Numeric vector of length `nrow(tb)`.
